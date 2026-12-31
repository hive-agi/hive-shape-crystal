;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.calc.body
  "Lower the bounded Crystal fragment representable by the kernel."
  (:require [hive-shape-crystal.calc.signature :as sig]
            [hive-shape.lang.evidence.kernel :as kernel]))

(def ^:private kinds
  (into {} (map (juxt :kind identity)) (vals sig/integer-types)))

(defn- refuse
  "Describe a construct that cannot be represented without changing its meaning."
  [error reason]
  {:error error :reason reason})

(defn- value-type
  "Read the kind and declared interval of a representable type."
  [node]
  (let [name (sig/builtin-name node)]
    (case name
      "Bool" {:kind :bool}
      "String" {:kind :string}
      (when-let [{:keys [kind min max]} (sig/integer-types name)]
        (when (<= max Long/MAX_VALUE) {:kind kind :lo min :hi max})))))

(defn- natural?
  "True for values with a known nonnegative integer interval."
  [{:keys [lo]}]
  (and (some? lo) (not (neg? lo))))

(defn- literal
  "Read a compiler-normalized integer literal within the kernel's literal range."
  [{:keys [kind value]}]
  (if-let [{:keys [min max]} (kinds kind)]
    (let [n (when (and (string? value) (re-matches #"[+-]?[0-9]+" value)) (bigint value))]
      (if (and n (<= 0 n Long/MAX_VALUE) (<= min n max))
        {:form (long n) :kind kind :lo n :hi n}
        (refuse :non-nat-literal "integer literal is negative or outside the kernel literal range")))
    (refuse :floating-literal "floating-point literal is outside the kernel body fragment")))

(def ^:private comparisons
  {"<" ['< false] "<=" ['<= false] ">" ['< true] ">=" ['<= true] "==" ['== false]})

(def ^:private crystal-comparisons
  (into #{"!=" "==="} (keys comparisons)))

(def ^:private integer-ops
  {"+" '+ "-" '- "*" '* "//" 'quot "%" 'rem})

(defn- arithmetic-range
  "Return the result interval of an operation on two natural intervals."
  [op {a :lo b :hi} {c :lo d :hi}]
  (case op
    "+" [(+' a c) (+' b d)]
    "-" [(-' a d) (-' b c)]
    "*" [(*' a c) (*' b d)]
    "//" (when (pos? c) [(quot a d) (quot b c)])
    "%" (when (pos? c) [0 (min b (dec d))])))

(defn- arithmetic
  "Lower arithmetic only when sign, width and nonzero-divisor bounds are safe."
  [op {kind :kind left :form :as a} {right :form :as b}]
  (cond
    (not (and (natural? a) (natural? b)))
    (refuse :non-nat-arithmetic "integer operations require nonnegative operands")
    (and (#{"//" "%"} op) (not= (:signed? (kinds kind)) (:signed? (kinds (:kind b)))))
    (refuse :mixed-sign-division "floor operations with mixed signedness are not modeled")
    :else
    (if-let [[lo hi] (arithmetic-range op a b)]
      (if (<= 0 lo hi (min Long/MAX_VALUE (:max (kinds kind))))
        {:form (list (integer-ops op) left right) :kind kind :lo lo :hi hi}
        (refuse :integer-overflow "result may leave the receiver's nonnegative fixed-width range"))
      (refuse :zero-divisor "division by zero has no matching kernel behavior"))))

(defn- compare-values
  "Compare two natural values in the kernel's canonical operand order."
  [op a b]
  (if (and (natural? a) (natural? b))
    (let [[head swap?] (comparisons op)
          [left right] (if swap? [b a] [a b])]
      {:form (list head (:form left) (:form right)) :kind :bool})
    (refuse :non-nat-comparison "kernel comparisons require natural operands")))

(defn- simple-call?
  "True if a call has no global qualifier, named or expanded arguments, or block."
  [{:keys [global named-args block block-arg args]}]
  (not (or global named-args block block-arg
           (some #(#{:splat :double-splat :out} (:t %)) args))))

(defn- chain-parts
  "Read Crystal's left-nested comparison chain as operands and operators."
  [node]
  (loop [{:keys [t obj name args] :as n} node, ops (), rhs ()]
    (if (and (= :call t) obj (crystal-comparisons name)
             (= 1 (count args)) (simple-call? n))
      (recur obj (conj ops name) (conj rhs (first args)))
      {:operands (cons n rhs) :ops ops})))

(declare expression)

(defn- first-error
  "Return the first named refusal in a sequence of terms."
  [terms]
  (some #(when (:error %) %) terms))

(defn- chain
  "Lower Crystal comparisons to short-circuiting ifs with atomic middle operands."
  [node env]
  (let [{:keys [operands ops]} (chain-parts node)]
    (cond
      (not (every? comparisons ops))
      (refuse :unsupported-comparison "comparison chain contains != or ===")
      (not (every? #(#{:var :number-literal} (:t %)) (butlast (rest operands))))
      (refuse :chain-middle "a shared comparison operand would have to be evaluated once")
      :else
      (let [values (mapv #(expression % env false) operands)
            pairs (mapv compare-values ops values (rest values))
            forms (mapv :form pairs)]
        (or (first-error values) (first-error pairs)
            {:kind :bool
             :form (reduce (fn [right left] (list 'if left right false))
                           (peek forms) (rseq (pop forms)))})))))

(defn- self-call
  "Lower exact-arity recursion with unchanged argument kinds."
  [args {:keys [self params param-types result] :as env}]
  (if (not= (count params) (count args))
    (refuse :self-call-arity "recursive call does not supply all parameters")
    (let [values (mapv #(expression % env false) args)]
      (or (first-error values)
          (when-not (= (mapv :kind param-types) (mapv :kind values))
            (refuse :self-call-type "recursive call could select an overload"))
          (when (or (nil? result) (and (some? (:lo result)) (not (natural? result))))
            (refuse :self-call-result "recursive result is not a representable kernel type"))
          (assoc result :form (list* self (map :form values)))))))

(defn- call
  "Lower primitive operators and bare calls of the declared function, or refuse by name."
  [{:keys [obj name args] :as node} env]
  (cond
    (not (simple-call? node)) (refuse :call-shape "call uses a block, named, global or expanded arguments")
    (and obj (= "/" name)) (refuse :float-division "Crystal / produces floating point, not integer quotient")
    (and obj (#{"&+" "&-" "&*" "&**"} name))
    (refuse :wrapping-operator (str "kernel naturals do not wrap: " name))
    (and obj (= "-" name) (empty? args)) (refuse :unary-minus "unary minus has no kernel natural meaning")
    (and obj (crystal-comparisons name) (= 1 (count args))) (chain node env)
    (and obj (integer-ops name) (= 1 (count args)))
    (let [a (expression obj env false) b (expression (first args) env false)]
      (or (first-error [a b]) (arithmetic name a b)))
    (and (nil? obj) (= name (str (:self env)))) (self-call args env)
    :else (refuse :other-call (str "cannot resolve call to " name " as a kernel operation or self call"))))

(defn- condition-bounds
  "Return the interval refinement for a variable compared with a natural literal."
  [[head lhs rhs] truth?]
  (when (#{'< '<= '==} head)
    (cond
      (and (symbol? lhs) (integer? rhs))
      (case head
        < (if truth? [lhs nil (dec rhs)] [lhs rhs nil])
        <= (if truth? [lhs nil rhs] [lhs (inc' rhs) nil])
        == (if truth? [lhs rhs rhs] (when (zero? rhs) [lhs 1 nil])))
      (and (integer? lhs) (symbol? rhs))
      (case head
        < (if truth? [rhs (inc' lhs) nil] [rhs nil lhs])
        <= (if truth? [rhs lhs nil] [rhs nil (dec lhs)])
        == (if truth? [rhs lhs lhs] (when (zero? lhs) [rhs 1 nil]))))))

(defn- refine
  "Tighten a branch's variable interval using an established primitive test."
  [{:keys [locals] :as env} form truth?]
  (if-let [[v lo hi] (and (seq? form) (condition-bounds form truth?))]
    (let [{a :lo b :hi} (locals v)
          lo (if lo (max a lo) a)
          hi (if hi (min b hi) b)]
      (if (<= lo hi) (update-in env [:locals v] assoc :lo lo :hi hi) env))
    env))

(defn- conditional
  "Lower if, unless, ternary and elsif with Bool conditions and explicit results."
  [{:keys [t then else] condition :cond} env tail?]
  (let [test (expression condition env false)]
    (cond
      (:error test) test
      (not= :bool (:kind test)) (refuse :truthiness "only Bool conditions are modeled")
      (or (nil? else) (= :nop (:t else))) (refuse :implicit-nil "an implicit nil branch has no kernel body term")
      :else
      (let [[a b] (if (= :unless t) [else then] [then else])
            yes (expression a (refine env (:form test) true) tail?)
            no (expression b (refine env (:form test) false) tail?)]
        (or (first-error [yes no])
            (if (not= (:kind yes) (:kind no))
              (refuse :branch-type "branches do not have the same Crystal kind")
              (cond-> {:form (list 'if (:form test) (:form yes) (:form no)) :kind (:kind yes)}
                (and (some? (:lo yes)) (some? (:lo no)))
                (assoc :lo (min (:lo yes) (:lo no)) :hi (max (:hi yes) (:hi no))))))))))

(defn- sequence-body
  "Lower a single expression; distinguish early returns from unsupported sequencing."
  [nodes env tail?]
  (if (= 1 (count nodes))
    (expression (first nodes) env tail?)
    (if (some #(= :return (:t %)) (mapcat #(tree-seq coll? seq %) (butlast nodes)))
      (refuse :non-tail-return "return before the last body expression is not a kernel term")
      (refuse :body-sequence "sequencing multiple expressions is outside the kernel"))))

(defn- expression
  "Lower an expression to a form, kind and any integer bounds, or refuse it."
  [{:keys [t name exp expressions value] :as node} env tail?]
  (case t
    :var (let [v (symbol name) local (get-in env [:locals v])]
           (if local (assoc local :form v) (refuse :free-variable (str "unbound or untyped variable: " name))))
    :number-literal (literal node)
    :bool-literal {:kind :bool :form (boolean value)}
    :call (call node env)
    (:if :unless) (conditional node env tail?)
    :expressions (sequence-body expressions env tail?)
    :return (if tail?
              (if exp (expression exp env false) (refuse :bare-return "return without a value returns nil"))
              (refuse :non-tail-return "return is not in tail position"))
    (refuse :unsupported-ast (str "unsupported body construct: " t))))

(def ^:private kernel-names
  (into '#{if} (concat kernel/arithmetic-heads kernel/comparison-heads
                       (keys kernel/swapped-heads) (keys kernel/refused-heads))))

(defn lower
  "Lower a concrete fixed-arity def's body, or return a named refusal."
  [decl]
  (if-let [{:keys [name args return-type body abstract macro-def block-arg block-arity
                    splat-index double-splat free-vars]} (sig/def-node decl)]
    (cond
      (or abstract macro-def) (refuse :not-concrete "cannot lower an abstract or macro def")
      (or block-arg block-arity splat-index double-splat free-vars
          (some #(or (:default-value %) (not= (:name %) (:external-name %))) args))
      (refuse :signature-shape "block, variadic, generic, named-only or default arguments are not modeled")
      (not (and (string? name) (re-matches #"[A-Za-z_][A-Za-z0-9_]*[!?]?" name)))
      (refuse :function-name "def name is not an ordinary kernel identifier")
      :else
      (let [param-types (mapv (comp value-type :restriction) args)
            result (value-type return-type)
            params (mapv (comp symbol :name) args)
            self (symbol name)
            reserved (some #(when (or (kernel-names %) (special-symbol? %)) %) (cons self params))
            env {:self self :params params :param-types param-types :result result
                 :locals (zipmap params param-types)}]
        (cond
          reserved (refuse :reserved-kernel-name (str "kernel reserves the identifier " reserved))
          (not= (count params) (count (distinct params)))
          (refuse :duplicate-parameter "kernel binders must have distinct names")
          :else
          (let [term (expression body env true)]
            (cond
              (:error term) term
              (or (some nil? param-types) (nil? result))
              (refuse :signature-type "kernel lowering requires explicit primitive argument and return restrictions")
              (some #(and (some? (:lo %)) (not (natural? %))) param-types)
              (refuse :signed-domain "a signed parameter may be negative but the kernel uses naturals")
              (not= (:kind term) (:kind result))
              (refuse :return-type "body kind differs from the declared return type")
              :else
              (let [answer {:name self :params params :body (:form term)}]
                (if (empty? (kernel/body-problems (:body answer) answer))
                  answer
                  (refuse :kernel-body "lowered term is outside the kernel fragment"))))))))
    (refuse :not-a-def "evidence is only defined for def declarations")))
