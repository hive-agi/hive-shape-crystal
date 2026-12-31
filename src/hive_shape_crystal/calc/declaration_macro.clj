;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.calc.declaration-macro
  "Distinguish stock declaration macros from ordinary and shadowed calls."
  (:require [hive-shape-crystal.calc.scope :as scope]))

(def ^:private property-names
  #{"getter" "getter!" "getter?" "property" "property!" "property?" "setter"
    "class_getter" "class_getter!" "class_getter?" "class_property" "class_property!"
    "class_property?" "class_setter"})

(defn declaration-name-node
  "Return the node spelling the first generated declaration's name, or nil.
   `visible-macro?` is a predicate on the candidate name in the calling scope;
   it must return true when a user macro shadows the corresponding stock macro."
  [{:keys [t obj name args] :as call} visible-macro?]
  (when (and (= :call t) (not obj) (not (:global call)))
    (let [arg (first args)
          candidate (cond
                      (= "record" name) (scope/path-node arg)
                      (property-names name)
                      (case (:t arg)
                        :assign (:target arg)
                        :type-declaration (:var arg)
                        (:var :call) arg
                        nil))]
      (when (and candidate (not (visible-macro? name))) candidate))))

(defn declaration-call?
  "Whether a call has stock declaration syntax and no visible user shadow.
   The caller supplies a name predicate for its own scope and source catalog."
  [call visible-macro?]
  (boolean (declaration-name-node call visible-macro?)))
