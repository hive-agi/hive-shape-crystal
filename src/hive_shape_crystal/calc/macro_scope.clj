;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.calc.macro-scope
  "Same-file visibility for calls in declaration-bearing Crystal scopes."
  (:require [hive-shape-crystal.calc.scope :as scope]))

(defn- sequence-nodes
  "Unwrap a plain Crystal statement sequence, not an explicit group."
  [node]
  (cond
    (and (= :expressions (:t node)) (= :none (:keyword node))) (:expressions node)
    (= :nop (:t node)) []
    :else [node]))

(defn- ordered-rows
  "Visit declaration-bearing scopes, canonicalizing an opening when possible."
  [owner nodes catalog]
  (mapcat (fn [wrapped]
            (let [{:keys [t name body superclass span] :as node} (scope/declaration wrapped)
                  visibility (or (:modifier wrapped) (:visibility node))
                  row {:owner owner :node node :position (vec (take 2 span))
                       :lexical-owner owner :visibility visibility
                       :exported (not (#{:private :protected} visibility))}]
              (case t
                (:class-def :module-def :enum-def :lib-def :c-struct-or-union-def :annotation-def :alias)
                (when-let [path (scope/path-node name)]
                  (let [child (or (when (not= :alias t) (scope/reopened-path catalog row path))
                                  (scope/declared-path [owner] path))]
                    (cons (assoc row :type child :path child :type? true :parent superclass)
                          (ordered-rows child (sequence-nodes body) catalog))))
                (:macro :include :extend :def) [row]
                nil))) nodes))

(defn- opaque-macro-names
  "Find possible generated definitions in unexpanded macro literal text."
  [root]
  (into #{}
        (comp (filter #(= :macro-literal (:t %)))
              (mapcat #(re-seq #"\bmacro[ \t]+([A-Za-z_][A-Za-z_0-9]*[?!]?)" (or (:value %) "")))
              (map second))
        (tree-seq coll? #(if (map? %) (vals %) (seq %)) root)))

(defn- type-catalog [rows]
  (scope/with-namespaces {:constants (group-by :path (filter :type? rows))}))

(defn catalog
  "Index same-file types, ancestors and macros for declaration lookup."
  [root]
  (let [nodes (sequence-nodes root)
        written (type-catalog (ordered-rows [] nodes nil))
        rows (vec (ordered-rows [] nodes written))
        types (type-catalog rows)
        path-at (fn [owner node] (:path (scope/resolve-type types {:owner owner} node)))]
    (reduce (fn [out {:keys [owner node position type parent] :as row}]
              (case (:t node)
                :macro (update-in out [:macros owner (:name node)] (fnil conj []) row)
                :def (let [receiver (:receiver node)
                           target (cond
                                    (and (nil? receiver) (empty? owner)) []
                                    (= "self" (:name receiver)) owner
                                    :else (path-at owner receiver))]
                       (if target (update-in out [:defs target (:name node)] (fnil conj []) row) out))
                :include (if-let [target (path-at owner (:name node))]
                           (update-in out [:includes owner] (fnil conj []) [target position]) out)
                :class-def (if-let [target (path-at owner parent)]
                             (assoc-in out [:bases type] [target position]) out)
                out))
            (assoc types :opaque (opaque-macro-names root)) rows)))

(defn container-path
  "Use the real owner of a syntactic container opening."
  [catalog owner node]
  (when-let [path (scope/path-node (:name node))]
    (or (scope/reopened-path catalog {:owner owner} path)
        (scope/declared-path [owner] path))))

(defn- before?
  "Compare two parser coordinates in source order."
  [position at]
  (and (= 2 (count position)) (= 2 (count at)) (neg? (compare position at))))

(defn- dispatch-owners
  "Search the owner, its earlier includes (last first), its superclass, then Object."
  [{:keys [includes bases]} owner at]
  (let [parents (fn [type]
                  (into [] (comp (filter #(before? (second %) at)) (map first))
                        (concat (reverse (get includes type)) (when-let [base (get bases type)] [base]))))]
    (loop [pending (when (seq owner) [owner]) seen #{} out []]
      (if-let [type (first pending)]
        (if (seen type)
          (recur (next pending) seen out)
          (recur (concat (parents type) (next pending)) (conj seen type) (conj out type)))
        (cond-> out (and (seq owner) (not (seen ["Object"]))) (conj ["Object"]))))))

(defn- record-prelude-shape?
  "The program-level prelude overload is displaced only by the same macro signature."
  [{:keys [args splat-index double-splat]}]
  (and (= 1 splat-index) (= 2 (count args)) double-splat
       (= "__name" (:external-name (first args)))
       (not (:default-value (first args)))))

(defn shadows?
  "Whether a same-file definition displaces or could displace a stock macro.
   Considers call shape, ordering, reopened owners, includes and superclasses.
   Refuses to classify a possible generated shadow without expanding macros.
   Definitions from other files are not visible."
  [{:keys [macros defs opaque] :as catalog} owner call name]
  (let [owner (vec owner)
        at (vec (take 2 (:span call)))
        visible? (fn [{:keys [node position visibility owner]}]
                   (and (before? position at)
                        (or (seq owner)
                            (and (not= :private visibility)
                                 (or (not= "record" name) (record-prelude-shape? node))))
                        (scope/compatible-arity? (scope/method-shape node) call)))
        owners (cond-> (dispatch-owners catalog owner at)
                 (or (empty? owner) (= "record" name)) (conj []))]
    (boolean (or (opaque name)
                 (some (fn [type]
                         (or (some visible? (get-in macros [type name]))
                             (some #(before? (:position %) at) (get-in defs [type name]))))
                       owners)))))
