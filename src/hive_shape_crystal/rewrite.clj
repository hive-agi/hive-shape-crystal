;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.rewrite
  "Read Crystal patterns and apply them to parsed syntax data.

   `__name` is a hole in expression and identifier position; `Hole__name`
   is its lexer-safe spelling in a type or constant path. A bare `_` is
   anonymous. `*__rest_name` captures a vector tail as `?&name`.

   Pattern reading and matching remove :span, :name-span and :doc recursively.
   Use match-pattern or rewrite-node on original ASTs: generic unification of
   raw AST alone neither normalizes repeated captures nor checks heredoc spans."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [hive-shape-crystal.parse :as parse]
            [hive-shape.lang.unify :as unify]))

(defn- refuse
  "Return a named pattern or rewrite refusal."
  [error reason]
  {:error error :reason reason})

(defn normalize-node
  "Drop location and documentation fields throughout a syntax tree."
  [node]
  (walk/postwalk (fn [x] (if (map? x) (dissoc x :span :name-span :doc) x)) node))

(defn- children
  "Visit the values of AST maps and the members of collections."
  [x]
  (if (map? x) (vals x) (seq x)))

(defn- heredoc?
  "True for a compiler string-interpolation node parsed from a heredoc."
  [node]
  (and (= :string-interpolation (:t node)) (contains? node :heredoc-indent)))

(defn- heredoc-refusal
  "Refuse subtree rewrites that cannot guarantee safe heredoc placement."
  [node]
  (when (some heredoc? (tree-seq coll? children node))
    (let [[_ _ line col] (:span node)
          own (when (and line col) [line col])
          latest (parse/node-end node)]
      (if (and own latest (pos? (compare latest own)))
        (refuse :pattern/discontiguous-heredoc "heredoc body extends beyond the candidate's own source span")
        (refuse :pattern/heredoc "subtree substitution cannot preserve heredoc placement")))))

(defn- hole-name
  "Read a regular or constant-position placeholder identifier."
  [s]
  (when (string? s)
    (second (re-matches #"(?:__|Hole__)([a-z][a-z0-9_]*)" s))))

(defn- hole
  "Turn a placeholder identifier into the matching unifier symbol."
  [s]
  (when-let [name (hole-name s)] (symbol (str "?" name))))

(defn- bare-name
  "Extract an identifier used as a whole expression, not a call with arguments."
  [{:keys [t name obj args named-args block block-arg global has-parentheses]}]
  (case t
    :var name
    :call (when-not (or obj (seq args) named-args block block-arg global has-parentheses) name)
    nil))

(defn- rest-symbol
  "Read a splatted placeholder as a vector-tail hole."
  [{:keys [t exp]}]
  (when (= :splat t)
    (when-let [[_ name] (some->> (bare-name exp) (re-matches #"__rest_([a-z][a-z0-9_]*)"))]
      (symbol (str "?&" name)))))

(def ^:private identifier-fields
  {:arg [:name :external-name]
   :call [:name]
   :def [:name]
   :macro [:name]
   :named-argument [:name]
   :fun-def [:name]
   :var [:name]})

(declare holeify)

(defn- holeify-map
  "Replace syntax placeholders without treating string literal contents as holes."
  [{:keys [t names global] :as node}]
  (or (when (= :underscore t) '_)
      (rest-symbol node)
      (hole (bare-name node))
      (when (and (= :path t) (not global) (= 1 (count names))) (hole (first names)))
      (let [m (reduce-kv (fn [acc k v] (assoc acc k (holeify v))) {} node)]
        (cond
          (= :path t) (assoc m :names (mapv #(or (hole %) %) names))
          :else (reduce (fn [acc k]
                          (if-let [h (hole (k node))] (assoc acc k h) acc))
                        m (identifier-fields t))))))

(defn- holeify
  "Replace written placeholders throughout normalized pattern data."
  [x]
  (cond
    (map? x) (holeify-map x)
    (vector? x) (mapv holeify x)
    :else x))

(defn- valid-rests?
  "True if every vector-tail symbol occupies the last slot of a vector."
  [x]
  (cond
    (vector? x) (and (every? valid-rests? (butlast x))
                     (or (unify/rest-hole? (peek x)) (valid-rests? (peek x))))
    (map? x) (every? valid-rests? (vals x))
    :else (not (unify/rest-hole? x))))

(def ^:private declarations
  #{:def :macro :module-def :class-def :annotation-def :alias :enum-def :lib-def
    :fun-def :c-struct-or-union-def :type-def :external-var})

(def ^:private statements
  #{:require :annotation :assign :multi-assign :type-declaration :op-assign :return
    :break :next :yield :if :unless :case :select :while :until :include :extend
    :exception-handler :expressions})

(defn- role-of
  "Classify a single parsed form as declaration, statement or expression."
  [{:keys [t target var ternary exp] :as node}]
  (cond
    (= :visibility-modifier t) (role-of exp)
    (or (declarations t)
        (and (= :assign t) (= :path (:t target)))
        (and (= :type-declaration t) (= :instance-var (:t var)))) :decl
    (or ternary (and (= :expressions t) (= :paren (:keyword node)))) :expr
    (statements t) :stmt
    :else :expr))

(defn pattern
  "Parse a Crystal snippet into {:node :role :holes}, or return a named refusal.

   Pass :port for a different AST provider. Multiple expressions can form one
   statement sequence. Syntax-only annotations are retained as AST when present."
  [snippet opts]
  (cond
    (not (string? snippet)) (refuse :pattern/not-source "expected a Crystal source string")
    (str/blank? snippet) (refuse :pattern/blank "expected nonempty Crystal syntax")
    :else
    (let [{:keys [ast] :as parsed} (parse/parse snippet opts)]
      (or (when (:error parsed) parsed)
          (when (or (nil? ast) (= :nop (:t ast))) (refuse :pattern/blank "snippet contains no Crystal syntax"))
          (heredoc-refusal ast)
          (let [node (holeify (normalize-node ast))]
            (if (valid-rests? node)
              {:node node :role (role-of ast) :holes (unify/holes node)}
              (refuse :pattern/rest-position "a rest hole must end a vector of syntax nodes")))))))

(defn- tail-only?
  "True when a pattern slot is a vector that can match an omitted empty vector."
  [p]
  (and (vector? p) (= 1 (count p)) (unify/rest-hole? (peek p))))

(defn- align
  "Expose omitted empty-vector slots for a rest hole and enforce closed AST shapes.

   Return [aligned-data] on shape agreement (including nil data), otherwise nil."
  [p d]
  (cond
    (map? p)
    (when (map? d)
      (let [d (reduce-kv (fn [data k v]
                           (if (and (not (contains? data k)) (tail-only? v))
                             (assoc data k []) data)) d p)]
        (when (= (set (keys p)) (set (keys d)))
          (reduce-kv (fn [[data] k v]
                       (if-let [[child] (align v (data k))]
                         [(assoc data k child)] (reduced nil))) [d] p))))

    (vector? p)
    (when (vector? d)
      (let [rest? (unify/rest-hole? (peek p))
            n (if rest? (dec (count p)) (count p))]
        (when (if rest? (<= n (count d)) (= n (count d)))
          (reduce (fn [[data] i]
                    (if-let [[child] (align (p i) (data i))]
                      [(assoc data i child)] (reduced nil))) [d] (range n)))))

    :else [d]))

(defn match-pattern
  "Match a PatternAnswer against a raw parsed syntax node or declaration entry.

   Return the unifier's normalized bindings, nil on a non-match, or a named
   refusal when the raw candidate contains a heredoc."
  [{:keys [node] :as pattern-answer} candidate]
  (let [raw (or (:node candidate) candidate)]
    (or (when (:error pattern-answer) pattern-answer)
        (heredoc-refusal raw)
        (when-let [[data] (align node (normalize-node raw))]
          (unify/unify node data)))))

(defn rewrite-node
  "Substitute one compiled template into a matched raw AST or declaration.

   Return {:node ast :bindings map}, nil on a non-match, or a refusal. The
   returned AST is directly renderable and does not carry the old :src."
  [pattern-answer template-answer candidate]
  (let [raw (or (:node candidate) candidate)]
    (or (when (:error template-answer) template-answer)
        (when (:error pattern-answer) pattern-answer)
        (heredoc-refusal raw)
        (when-let [bindings (match-pattern pattern-answer candidate)]
          (try
            (let [node (unify/substitute (:node template-answer) bindings)]
              (if (some unify/blank? (tree-seq coll? children node))
                (refuse :pattern/anonymous-template "an anonymous hole has no substitution value")
                {:node (walk/postwalk
                        (fn [x] (if (map? x)
                                  (into {} (remove (fn [[_ v]] (and (vector? v) (empty? v)))) x)
                                  x))
                        node)
                 :bindings bindings}))
            (catch clojure.lang.ExceptionInfo ex
              (if (= ::unify/unbound (:type (ex-data ex)))
                (refuse :pattern/unbound-template (ex-message ex))
                (throw ex))))))))
