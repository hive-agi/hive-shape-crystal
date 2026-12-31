;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.schema
  "Malli value objects for the reflected Crystal AST and its declaration view."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [malli.core :as m]))

(def vocabulary
  "The generated vocabulary for the supported Crystal compiler release."
  (edn/read-string (slurp (io/resource "crystalast/vocab.edn") :encoding "UTF-8")))

(def Span
  "A parser start or start-and-exclusive-end, in 1-based UTF-16 positions."
  [:or [:tuple pos-int? pos-int?]
   [:tuple pos-int? pos-int? pos-int? pos-int?]])

(def NameSpan
  "One line and its start and exclusive end in 1-based UTF-16 columns."
  [:and [:tuple pos-int? pos-int? pos-int?]
   [:fn (fn [[_ start end]] (< start end))]])

(def ^:private node-fields
  "Map node tags to their reflected field sets and common structural fields."
  (into {} (map (fn [[kind fields]] [kind (into #{:t :span :name-span :src} fields)])) (:nodes vocabulary)))

(defn- reflected-keys?
  "Check that a node has a known tag and only fields emitted by its compiler class."
  [node]
  (when-let [allowed (get node-fields (:t node))]
    (and (not (and (contains? node :bytes) (contains? node :value)))
         (every? allowed (keys node)))))

(defn- hex-bytes?
  "Accept nonempty lowercase hexadecimal byte pairs."
  [s]
  (boolean (and (string? s) (re-matches #"(?:[0-9a-f]{2})+" s))))

(defn- structured-field?
  "Check supported shapes for common name, operand, body and parameter fields."
  [[k v]]
  (let [bytes? (and (map? v) (= #{:bytes} (set (keys v))) (hex-bytes? (:bytes v)))]
    (case k
      (:span :name-span :t :src) true
      :bytes (hex-bytes? v)
      :name (or bytes? (keyword? v) (string? v) (and (map? v) (contains? v :t)))
      (:doc :external-name :real-name) (or (string? v) bytes?)
      (:args :named-args :members :expressions :names) (vector? v)
      (:body :exp :obj :receiver :left :right :restriction :return-type)
      (and (map? v) (contains? v :t))
      true)))

(def ^:private registry
  "Recursive wire values and tagged compiler nodes."
  {::value [:or :nil :boolean :int :keyword :string
            [:vector [:ref ::value]]
            [:ref ::node]
            [:and [:map-of [:or :int :string :keyword] [:ref ::value]]
             [:fn #(not (contains? % :t))]]]
   ::node [:and
           [:map [:t :keyword]
            [:span {:optional true} Span]
            [:name-span {:optional true} NameSpan]
            [:src {:optional true} :string]]
           [:fn reflected-keys?]
           [:fn #(every? structured-field? %)]
           [:map-of :keyword [:ref ::value]]]})

(def Node
  "A Crystal compiler syntax node, with fields from the generated vocabulary."
  [:schema {:registry registry} [:ref ::node]])

(def Declaration
  "A source-addressable or unlocated syntax entry, optionally named."
  [:map {:closed true}
   [:node Node]
   [:name {:optional true} :string]
   [:line {:optional true} pos-int?]
   [:end-line {:optional true} pos-int?]
   [:container [:maybe :string]]
   [:src {:optional true} :string]
   [:annotations {:optional true} [:vector Node]]])

(def ^:private valid-node? (m/validator Node))
(def ^:private valid-declaration? (m/validator Declaration))

(defn node?
  "True for a reflected Crystal node or a declaration carrying one."
  [x]
  (boolean (and (map? x) (if (contains? x :t) (valid-node? x) (valid-declaration? x)))))
