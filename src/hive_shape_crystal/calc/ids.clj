;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.calc.ids
  "Pure file module names and source-ordered Crystal declaration IDs."
  (:require [clojure.string :as str]))

(defn module-name
  "Spell a root-relative Crystal file as a dotted module name."
  [file]
  (-> file (str/replace #"\.cr$" "") (str/replace "/" ".")))

(defn- escaped-module
  "Encode literal dots separately from file separators."
  [file]
  (-> file (str/replace #"\.cr$" "") (str/replace "%" "%25")
      (str/replace "." "%2E") (str/replace "/" ".")))

(defn- unused-name
  "Return the first available spelling, trying numeric suffixes in order."
  [taken base start]
  (loop [n start]
    (let [name (if (= n 1) base (str base "~" n))]
      (if (taken name) (recur (inc n)) [name n]))))

(defn file-modules
  "Map relative files to distinct names. Escape literal dots in colliding
   paths, preferring the ordinary spelling for a path without literal dots."
  [files]
  (let [groups (sort-by key (group-by module-name (distinct files)))
        preference (juxt #(count (filter #{\.} %)) identity)
        primary (into {} (map (fn [[base paths]]
                                [(first (sort-by preference paths)) base])) groups)
        taken (set (vals primary))]
    (first
     (reduce (fn [[result used] path]
               (let [[name] (unused-name used (escaped-module path) 1)]
                 [(assoc result path name) (conj used name)]))
             [primary taken]
             (sort (remove primary (mapcat val groups)))))))

(defn qualified-name
  "Spell a declaration name under `owner`; `kind` is :instance, :class, or
   :constant (also the separator for types and variables)."
  [owner kind name]
  (if (seq owner)
    (str (str/join "::" owner) ({:instance "#" :class "." :constant "::"} kind) name)
    name))

(defn assign
  "Assign unique IDs to source-ordered rows with :module and :qualified-name.
   The first use gets the base ID; later uses get ~2, ~3, and so on."
  [rows]
  (let [base-id (fn [{:keys [module qualified-name]}] (str module "/" qualified-name))
        reserved (into #{} (map base-id) rows)]
    (first
     (reduce (fn [[out counts used] row]
               (let [base (base-id row)
                     start (inc (get counts base 0))
                     [id n] (if (= start 1) [base 1]
                                (unused-name #(or (reserved %) (used %)) base start))]
                 [(conj out (assoc row :id id)) (assoc counts base n) (conj used id)]))
             [[] {} #{}] rows))))
