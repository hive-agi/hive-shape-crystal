;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.calc.scope
  "Crystal syntax and lexical resolution over literal AST and symbol data."
  (:refer-clojure :exclude [ancestors])
  (:require [clojure.string :as str]))

(defn declaration
  "Remove the visibility wrapper without mutating the declaration."
  [node]
  (if (= :visibility-modifier (:t node)) (:exp node) node))

(defn path-node
  "The named path of a literal or generic type expression, otherwise nil."
  [node]
  (case (:t node)
    :path node
    :generic (path-node (:name node))
    nil))

(defn declared-path
  "Qualify a declared path relative to the immediately written container."
  [scopes {:keys [names global]}]
  (into (if global [] (or (peek scopes) [])) names))

(defn child-nodes
  "AST children under one field, preserving the order of vector entries."
  [value]
  (cond
    (and (map? value) (:t value)) [value]
    (map? value) (mapcat child-nodes (vals value))
    (vector? value) (mapcat child-nodes value)
    :else nil))

(defn ancestors
  "Return ordered, distinct ancestor dispatch pairs [type mode]; cut cycles."
  [parents start]
  (loop [pending (seq (get parents start)) seen #{start} out []]
    (if-let [head (first pending)]
      (if (seen head)
        (recur (next pending) seen out)
        (recur (concat (get parents head) (next pending)) (conj seen head) (conj out head)))
      out)))

(defn- visible-constant
  "Keep constants accessible from the current file and actual namespace."
  [rows owner {:keys [file scopes]} unqualified?]
  (let [visible (filter (fn [{exported :exported f :file}]
                          (or exported
                              (and unqualified? (if (seq owner)
                                                  (some #{owner} scopes)
                                                  (= file f))))) rows)
        private-file (when (and unqualified? (empty? owner))
                       (filter #(and (not (:exported %)) (= file (:file %))) visible))]
    (vec (or (seq private-file) visible))))

(defn namespace-chain
  "The given type and its actual namespace prefixes, from innermost outward."
  [owner]
  (take-while seq (iterate pop (vec owner))))

(defn with-namespaces
  "Add the modules Crystal creates for undeclared prefixes of a declared path.
   `module A::B::C` alone also defines A and A::B. They have no declaration, so
   they stay outside :constants and their rows are marked :implicit?."
  [{:keys [constants] :as catalog}]
  (assoc catalog :namespaces
         (into {}
               (comp (mapcat (fn [path] (map #(subvec path 0 %) (range 1 (count path)))))
                     (remove #(contains? constants %))
                     (distinct)
                     (map (fn [path] [path {:path path :label "Module" :type? true :exported true :implicit? true}])))
               (keys constants))))

(declare resolve-type-row resolved-path)

(defn resolve-path
  "Look up each segment, returning {:rows [...] :rule kw} for resolved steps.
   Search the type, then its ancestors, then repeat in each actual enclosing
   namespace. After the first segment, do not search enclosing namespaces.
   A type's undeclared modules come after its declared and inherited names:
   the compiler creates a module only when the name does not resolve."
  [{:keys [constants namespaces parents] :as catalog} {:keys [owner scopes type-vars alias-trail opening?] :as context} {:keys [names global]}]
  (let [owner (or (not-empty owner) (peek scopes))
        chain (namespace-chain owner)
        context (assoc context :scopes chain)]
    (letfn [(in [ns-path name rule private?]
              (let [rows (visible-constant (get constants (conj ns-path name)) ns-path context (or opening? private?))]
                (when (seq rows) {:rows rows :rule rule})))
            (undeclared [ns-path name rule]
              (when-let [row (get namespaces (conj ns-path name))] {:rows [row] :rule rule}))
            (inherited [ns-path name private?]
              (some (fn [[parent _]] (or (in parent name :ancestor-constant private?)
                                         (undeclared parent name :ancestor-constant)))
                    (ancestors parents [ns-path :instance])))
            (relative-head [name]
              (or (some (fn [ns-path]
                          (or (in ns-path name :lexical-constant true)
                              (when (and (= ns-path owner) (= name (peek ns-path)))
                                (in (pop ns-path) name :lexical-constant true))
                              (inherited ns-path name true)
                              (undeclared ns-path name :lexical-constant))) chain)
                  (in [] name :lexical-constant true)
                  (undeclared [] name :lexical-constant)))]
      (when-let [head (first names)]
        (when-not (and (not global) (contains? type-vars head))
          (when-let [start (if global
                             (or (in [] head :qualified-constant false) (undeclared [] head :qualified-constant))
                             (relative-head head))]
            (loop [result [start] remaining (next names)]
              (if-let [name (first remaining)]
                (let [row (first (:rows (peek result)))
                      path (:path (resolve-type-row catalog alias-trail row))
                      found (when path (or (in path name :qualified-constant false)
                                           (inherited path name false)
                                           (undeclared path name :qualified-constant)))]
                  (if found (recur (conj result found) (next remaining)) result))
                result))))))))

(defn resolved-path
  "Return the terminal lookup result only when the whole path resolved."
  [catalog context path]
  (let [steps (resolve-path catalog context path)]
    (when (= (count steps) (count (:names path))) (peek steps))))

(defn- resolve-type-row
  "Dereference aliases in declaration scope, preserving the cycle trail across path prefixes."
  [catalog seen row]
  (loop [row row seen (or seen #{})]
    (when (:type? row)
      (if (= :alias (get-in row [:node :t]))
        (let [key [(:file row) (:path row) (get-in row [:node :span])]]
          (when-not (contains? seen key)
            (when-let [value (path-node (get-in row [:node :value]))]
              (let [seen (conj seen key)
                    ctx (assoc row :owner (or (:lexical-owner row) (pop (:path row))) :alias-trail seen)]
                (recur (first (:rows (resolved-path catalog ctx value))) seen)))))
        row))))

(defn resolve-type
  "Resolve a named type or generic head, including aliases. Unknown, cyclic
   and non-named aliases do not confer a dispatch target."
  [catalog context node]
  (when-let [path (path-node node)]
    (resolve-type-row catalog (:alias-trail context) (first (:rows (resolved-path catalog context path))))))

(defn reopened-path
  "Canonical path of a declaration opening through an alias in its written scope."
  [catalog context written]
  (let [owner (vec (:owner context))
        full (declared-path [owner] written)
        prefix? (fn [p] (some #(= :alias (get-in % [:node :t])) (get-in catalog [:constants p])))
        names-after-owner (inc (count (if (:global written) [] owner)))]
    (when (some #(prefix? (subvec full 0 %)) (range names-after-owner (inc (count full))))
      (letfn [(absolute [names] {:t :path :global true :names names})]
        (or (:path (resolve-type catalog (assoc context :opening? true) (absolute full)))
            (when (> (count (:names written)) 1)
              (when-let [parent (resolve-type catalog (assoc context :opening? true) (absolute (pop full)))]
                (conj (:path parent) (peek full)))))))))

(defn parameter-names
  "Local names introduced by a method or block's parameter list."
  [{:keys [args block-arg double-splat]}]
  (into #{} (keep #(some-> (:name %) (str/replace #"^@+" "")))
        (concat args [block-arg double-splat])))

(defn method-shape
  "Parameter constraints for matching and for deciding whether a tier closes dispatch."
  [node]
  (let [{:keys [args splat-index double-splat varargs]} node
        params (mapv (fn [a] {:name (or (:external-name a) (:name a))
                             :required? (not (contains? a :default-value))
                             :restricted? (contains? a :restriction)}) args)
        splat (when splat-index (get params splat-index))]
    {:positional (if splat-index (subvec params 0 splat-index) params)
     :named-only (if splat-index (subvec params (min (count params) (inc splat-index))) [])
     :rest? (or (not (str/blank? (:name splat))) varargs)
     :rest-restricted? (:restricted? splat)
     :keyword-rest? (boolean double-splat)
     :keyword-rest-restricted? (contains? double-splat :restriction)
     :runtime-block? (= :def (:t node))
     :block-required? (and (not= :macro (:t node))
                           (boolean (or (:block-arg node) (:yields node) (:block-arity node))))
     :block-restricted? (contains? (:block-arg node) :restriction)}))

(defn compatible-arity?
  "Whether a call can fill a method's required parameters and accept a block."
  [{:keys [positional named-only rest? keyword-rest? runtime-block? block-required?]}
   {:keys [args named-args block block-arg]}]
  (and (or (not block-required?) block block-arg)
       (or (not runtime-block?) block-required? (not (or block block-arg)))
       (or (some (comp #{:splat :double-splat} :t) args)
           (some (comp #{:splat :double-splat} :t) named-args)
           (let [n (count args)
                 names (set (keep :name named-args))
                 filled (take n positional)
                 unfilled (concat (drop n positional) named-only)]
             (and (or rest? (<= n (count positional)))
                  (not-any? names (map :name filled))
                  (or keyword-rest? (every? (set (map :name unfilled)) names))
                  (every? #(or (not (:required? %)) (names (:name %))) unfilled))))))

(defn unconditional-shape?
  "True if a compatible call supplies only arguments with unrestricted parameters."
  [{:keys [positional named-only rest-restricted? keyword-rest-restricted? block-restricted?]}
   {:keys [args named-args block block-arg]}]
  (and (not-any? #(#{:splat :double-splat} (:t %)) (concat args named-args))
       (not-any? :restricted? (take (count args) positional))
       (not (and rest-restricted? (> (count args) (count positional))))
       (not (and block-restricted? (or block block-arg)))
       (or (empty? named-args)
           (let [named (into {} (map (juxt :name :restricted?)) (concat positional named-only))]
             (not-any? #(get named (:name %) keyword-rest-restricted?) named-args)))))

(defn- visible-method?
  "Whether an indexed method is accessible from the modeled caller."
  [parents {:keys [file explicit? caller owner constructor?]} type {f :file :keys [visibility exported]}]
  (or exported
      (if (empty? type)
        (= f file)
        (or constructor? (not explicit?)
            (let [caller (or caller owner)
                  linked? (fn [left right]
                            (some #(= right (first %)) (ancestors parents [left :instance])))]
              (and (= :protected visibility) (seq caller)
                   (or (= caller type) (= (first caller) (first type))
                       (linked? caller type) (linked? type caller))))))))

(defn dispatch-tiers
  "Return method-lookup tiers in precedence order, optionally ending at the program."
  [parents owner mode program?]
  (let [start [owner mode]]
    (cond-> (into [start] (ancestors parents start))
      (and program? (seq owner)) (conj [[] :instance]))))

(defn latest-per-file
  "Keep the latest row per file and signature while preserving first slot order."
  [signature rows]
  (let [slot (juxt :file signature)]
    (if (next rows)
      (let [latest (into {} (map (juxt slot identity)) rows)]
        (mapv latest (distinct (map slot rows))))
      rows)))

(defn method-targets
  "Accumulate shape-compatible methods until a tier covers the call unconditionally."
  [{:keys [methods parents]} {:keys [owner program? tiers generated-at generated] :as context} mode name call]
  (let [start [owner mode]
        tiers (or tiers (dispatch-tiers parents owner mode program?))]
    (loop [[dispatch & remaining] tiers, out [], covered? false]
      (if (and dispatch (not covered?))
        (let [[type mode] dispatch
              written (latest-per-file #(or (:dispatch-signature %) (:id %)) (get methods [type mode name]))
              local (when (empty? type)
                      (seq (filter #(and (not (:exported %)) (= (:file context) (:file %))) written)))
              rows (into [] (filter #(and (visible-method? parents context type %)
                                          (compatible-arity? (:shape %) call))) (or local written))
              constructors (when (= dispatch generated-at)
                             (filter #(compatible-arity? (:shape %) call)
                                     (latest-per-file #(or (:dispatch-signature %) (:id %)) generated)))
              rule (cond (empty? type) :top-level-call
                         (= dispatch start) :direct-call
                         :else :ancestor-call)
              targets (into (mapv #(assoc % :call-rule rule) rows)
                            (map #(assoc % :call-rule :constructor)) constructors)]
          (recur remaining (into out targets)
                 (boolean (some #(unconditional-shape? (:shape %) call) targets))))
        (when (seq out) {:rows (vec (distinct out)) :covered? covered?})))))

(defn- macro-signature
  "The compiler's macro redefinition key, independent of positional names."
  [{:keys [node]}]
  (let [{:keys [args splat-index double-splat]} node]
    [(count args) splat-index (boolean double-splat)
     (when (and splat-index (< (inc splat-index) (count args)))
       (->> (drop (inc splat-index) args)
            (remove #(contains? % :default-value)) (map :external-name) sort vec))]))

(defn macro-target
  "Find the winning macro family, or :blocked/:builtin/nil. Same-file
   redefinitions replace their slot; separate files have unknown load order."
  [{:keys [methods parents constants implicit-property?]} {:keys [owner mode file program? explicit? declaration-position]} {:keys [name] :as call}]
  (let [root-mode (if (= mode :class) :class :instance)
        providers (into [[owner root-mode]]
                        (map #(if (= :class root-mode) [(first %) :class] %))
                        (ancestors parents [owner :instance]))
        object? (and program? (some #(= "Module" (:label %)) (get constants owner)))
        tiers (cond-> providers (or object? implicit-property?) (conj [["Object"] :instance])
                       (and program? (seq owner)) (conj [[] :instance]))
        accessible? #(or (:exported %) (= file (:file %)))
        earlier? #(or (nil? declaration-position) (not= file (:file %))
                      (neg? (compare (vec (take 2 (get-in % [:node :span])))
                                      (vec (take 2 declaration-position)))))]
    (some
     (fn [[type mode]]
       (let [rows (latest-per-file macro-signature
                                   (filter #(and (earlier? %) (or (seq type) (accessible? %)))
                                           (get methods [type :macro name])))
             matches (filter #(compatible-arity? (:shape %) call) rows)
             matches (or (seq (filter #(or (seq type) (:exported %)) matches)) matches)
             chosen (first matches)
             alternatives (when chosen
                            (let [signature (macro-signature chosen)]
                              (filterv #(and (= signature (macro-signature %))
                                             (not (and explicit? (= :private (:visibility %))))) matches)))]
         (cond
           (seq alternatives) {:rows alternatives}
           chosen :blocked
           (some #(and (earlier? %) (or (seq type) (accessible? %))) (get methods [type mode name])) :blocked
           (and implicit-property? (= ["Object"] type)) :builtin)))
     (distinct tiers))))
