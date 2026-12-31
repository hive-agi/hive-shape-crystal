;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.calc.signature
  "Project a compiler AST signature into a single Malli function schema."
  (:require [clojure.string :as str]))

(defn def-node
  "Return the def under a declaration entry or visibility wrapper, otherwise nil."
  [decl]
  (loop [node (or (:node decl) decl)]
    (case (:t node)
      :visibility-modifier (recur (:exp node))
      :def node
      nil)))

(defn path-name
  "Spell a Crystal path, including its global qualifier, or return nil."
  [node]
  (when (= :path (:t node))
    (str (when (:global node) "::") (str/join "::" (:names node)))))

(defn builtin-name
  "Return the unqualified spelling of a single-segment type path, or nil."
  [node]
  (when (and (= :path (:t node)) (= 1 (count (:names node))))
    (first (:names node))))

(def integer-types
  "Primitive integer types keyed by Crystal spelling."
  (into {}
        (for [[prefix signed? kind] [["Int" true "i"] ["UInt" false "u"]]
              bits [8 16 32 64 128]
              :let [power (fn [n] (.shiftLeft java.math.BigInteger/ONE n))
                    lo (if signed? (- (power (dec bits))) 0)
                    hi (dec (power (if signed? (dec bits) bits)))]]
          [(str prefix bits) {:kind (keyword (str kind bits)) :min lo :max hi
                              :signed? signed? :bits bits}])))

(def ^:private scalar-schemas
  {"Float32" 'float? "Float64" :double "Bool" :boolean "String" :string
   "Char" 'char? "Symbol" :keyword "Nil" :nil})

(defn- integer-schema
  "Keep Crystal's bounds, using arbitrary precision where a JVM long is too small."
  [{:keys [bits signed? min max]}]
  (if (or (< bits 64) (and (= bits 64) signed?))
    [:int {:min (long min) :max (long max)}]
    [:and 'integer? [:>= min] [:<= max]]))

(defn- offset
  "Convert an AST coordinate to a character offset within the declaration slice."
  [lines base-line base-col line col]
  (when (and line col (<= base-line line))
    (let [i (- line base-line)
          n (- col (if (zero? i) base-col 1))]
      (when (and (< i (count lines)) (<= 0 n (count (nth lines i))))
        (+ n (reduce + (map (comp inc count) (take i lines))))))))

(defn- spelling-reader
  "Read an exact source spelling when its complete span lies in the declaration."
  [{:keys [node annotations src]}]
  (let [[base-line base-col] (:span (or (first annotations) node))
        lines (when (string? src) (str/split src #"\n" -1))]
    (fn [{[line col end-line end-col] :span :as ast}]
      (or (when (and lines base-line base-col)
            (let [start (offset lines base-line base-col line col)
                  end (offset lines base-line base-col end-line end-col)]
              (when (and start end (< start end)) (subs src start end))))
          (path-name ast)
          (some-> (path-name (:name ast)) (str "(…)"))
          (some-> (:t ast) name (str " restriction"))))))

(declare restriction)

(defn- combined
  "Combine child schema projections without losing their unmapped spellings."
  [schema parts]
  {:schema schema :unmapped (into [] (mapcat :unmapped) parts)})

(defn- generic-schema
  "Project a built-in collection type, or return nil for unknown generic syntax."
  [{:keys [name type-vars named-args suffix]} spell]
  (let [head (builtin-name name)
        parts (mapv #(restriction % spell "<missing type argument>") type-vars)
        schemas (mapv :schema parts)]
    (when (contains? #{:none nil} suffix)
      (case head
        "Array" (when (and (empty? named-args) (= 1 (count schemas)))
                  (combined (into [:vector] schemas) parts))
        "Hash" (when (and (empty? named-args) (= 2 (count schemas)))
                 (combined (into [:map-of] schemas) parts))
        "Set" (when (and (empty? named-args) (= 1 (count schemas)))
                (combined (into [:set] schemas) parts))
        "Tuple" (when (and (empty? named-args) (seq schemas))
                  (combined (into [:tuple] schemas) parts))
        "NamedTuple" (when (and (empty? type-vars) (seq named-args)
                               (every? #(and (= :named-argument (:t %))
                                             (string? (:name %)) (seq (:name %))) named-args)
                               (apply distinct? (map :name named-args)))
                       (let [fields (mapv #(restriction (:value %) spell "<missing field type>") named-args)]
                         (combined (into [:map {:closed true}]
                                         (map (fn [arg field] [(keyword (:name arg)) (:schema field)])
                                              named-args fields))
                                   fields)))
        nil))))

(defn- union-schema
  "Project a type union, using :maybe for a single type paired with Nil."
  [types spell]
  (when (seq types)
    (let [parts (mapv #(restriction % spell "<missing union member>") types)
          schemas (vec (distinct (map :schema parts)))
          not-nil (vec (remove #{:nil} schemas))]
      (combined (cond
                  (= 1 (count schemas)) (first schemas)
                  (and (= 2 (count schemas)) (= 1 (count not-nil))) [:maybe (first not-nil)]
                  :else (into [:or] schemas))
                parts))))

(defn- restriction
  "Map one restriction, leaving an explicit :any for each unsupported spelling."
  [node spell missing]
  (or (case (:t node)
        :path (let [name (builtin-name node)]
                (when-let [schema (or (some-> (integer-types name) integer-schema)
                                      (scalar-schemas name))]
                  {:schema schema :unmapped []}))
        :union (union-schema (:types node) spell)
        :generic (generic-schema node spell)
        nil)
      {:schema :any :unmapped [(or (spell node) missing)]}))

(defn- unsupported-slot
  "Represent an unsupported call-shape slot with :any and its written restriction."
  [kind {:keys [name restriction]} spell]
  {:schema :any
   :unmapped [(str kind (when (seq name) (str " " name)) ": "
                   (or (spell restriction) "<no restriction>"))]})

(defn contract
  "Return a def's fully supplied call schema, or nil for non-defs.

   Defaults keep their declared slot; omitted arguments are not modeled.
   Named-only arguments keep their restrictions in declaration order; a bare
   `*` has no slot. Variadic positional, variadic keyword, and explicit or
   implicit block arguments each occupy one unmapped :any slot."
  [decl]
  (when-let [{:keys [args splat-index double-splat block-arg block-arity return-type]} (def-node decl)]
    (let [spell (spelling-reader decl)
          params (into []
                       (keep-indexed
                        (fn [i {:keys [name] :as arg}]
                          (if (= i splat-index)
                            (when (seq name) (unsupported-slot "*" arg spell))
                            (restriction (:restriction arg) spell (str "<no restriction: " name ">")))))
                       args)
          params (cond-> params
                   double-splat (conj (unsupported-slot "**" double-splat spell))
                   (or block-arg block-arity) (conj (unsupported-slot "&block" block-arg spell)))
          ret (restriction return-type spell "<no return restriction>")]
      {:schema [:=> (into [:cat] (map :schema) params) (:schema ret)]
       :unmapped (into [] (mapcat :unmapped) (conj params ret))
       :arity (count params)})))
