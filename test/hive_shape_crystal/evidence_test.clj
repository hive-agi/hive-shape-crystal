;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.evidence-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-crystal.calc.body :as body]
            [hive-shape-crystal.calc.signature :as sig]
            [hive-shape-crystal.descriptor :refer [descriptor]]
            [hive-shape-crystal.evidence :as evidence]
            [hive-shape-crystal.parse :as parse]
            [hive-shape.lang.schema :as ls]
            [hive-shape.lang.tck :as tck]
            [malli.core :as m]))

(defn- decl [source]
  (let [parsed (parse/parse source)]
    (or (first (:decls parsed))
        (throw (ex-info "Crystal must parse the test declaration" parsed)))))

(deftest literal-ast-projection
  (let [ast {:t :def :name "identity" :args [{:t :arg :name "n" :external-name "n"
                                            :restriction {:t :path :names ["UInt8"]}}]
             :return-type {:t :path :names ["UInt8"]}
             :body {:t :var :name "n"}}
        slot [:int {:min 0 :max 255}]]
    (is (= {:schema [:=> [:cat slot] slot] :unmapped [] :arity 1}
           (sig/contract {:node {:t :visibility-modifier :exp ast}})))
    (is (= '{:name identity :params [n] :body n} (body/lower ast)))
    (is (nil? (sig/contract {:node {:t :class-def}})))))

(deftest mapped-type-forms
  (let [{:keys [schema unmapped] :as contract}
        (evidence/contract
         (decl (str "private def value(a : Int128, b : UInt128, c : Float32, d : Float64, "
                    "e : Tuple(Bool, Int8, Char), f : Set(Symbol), g : Array(String?), "
                    "h : Hash(String, NamedTuple(west: UInt16, east: Int64)), "
                    "i : Nil, j : Int16 | String) : UInt32; 0_u32; end")))
        [_ [_ a b c d e f g h i j] ret] schema]
    (is (ls/valid-contract? contract))
    (is (m/schema schema))
    (is (empty? unmapped))
    (is (m/validate a -170141183460469231731687303715884105728N))
    (is (not (m/validate a -170141183460469231731687303715884105729N)))
    (is (m/validate b 340282366920938463463374607431768211455N))
    (is (not (m/validate b -1)))
    (is (m/validate c (float 2.5)))
    (is (m/validate d 2.5))
    (is (m/validate e [true -128 \a]))
    (is (m/validate f #{:x}))
    (is (m/validate g [nil "x"]))
    (is (m/validate h {"point" {:west 65535 :east Long/MIN_VALUE}}))
    (is (not (m/validate h {"point" {:west 0 :east 0 :extra 0}})))
    (is (m/validate i nil))
    (is (m/validate j "x"))
    (is (m/validate j 32767))
    (is (not (m/validate j 32768)))
    (is (m/validate ret 4294967295))))

(deftest unmapped-types-and-call-shapes
  (is (= {:schema [:=> [:cat [:vector :any] :any] :any]
          :unmapped ["A::B(Foo)" "<no restriction: b>" "<no return restriction>"]
          :arity 2}
         (evidence/contract (decl "  @[Flag]\n  private def f(a : Array(A::B(Foo)), b); b; end"))))
  (is (= {:schema [:=> [:cat [:int {:min 0 :max 255}] :any :string :any :any] :nil]
          :unmapped ["* args: Int32" "** other: String" "&block b: Int32 -> Nil"] :arity 5}
         (evidence/contract (decl (str "def f(a : UInt8 = 0_u8, *args : Int32, name : String, "
                                      "**other : String, &b : Int32 -> Nil) : Nil; nil; end")))))
  (is (= {:schema [:=> [:cat :boolean] :boolean] :unmapped [] :arity 1}
         (evidence/contract (decl "def f(*, named : Bool) : Bool; named; end"))))
  (is (= ["&block: <no restriction>"]
         (:unmapped (evidence/contract (decl "def f : Bool; yield; true; end"))))))

(deftest faithful-lowering
  (doseq [[source expected]
          [["def f(n : UInt8) : UInt8; return ((n // 2_u8) % 3_u8); end" '(rem (quot n 2) 3)]
           ["def f(n : UInt8) : UInt8; n * 0_u8 + 3_u8; end" '(+ (* n 0) 3)]
           ["def f(n : UInt8) : UInt8; n == 0 ? n : f(n - 1_u8); end" '(if (== n 0) n (f (- n 1)))]
           ["def f(n : UInt8) : UInt8; if n < 255; return n + 1_u8; elsif n > 0; n - 1_u8; else; n; end; end"
            '(if (< n 255) (+ n 1) (if (< 0 n) (- n 1) n))]
           ["def f(b : Bool) : Bool; unless b; true; else; false; end; end" '(if b false true)]
           ["def f(n : UInt8) : Bool; 0 < n <= 3 < 4; end" '(if (< 0 n) (if (<= n 3) (< 3 4) false) false)]
           ["def f(n : UInt8) : UInt8; n < 1 ? n : 10_u8 // n; end" '(if (< n 1) n (quot 10 n))]
           ["def f : Int32; 1 + 2; end" '(+ 1 2)]]]
    (testing source
      (let [actual (evidence/lower (decl source))]
        (is (ls/valid-lowering? actual) (pr-str actual))
        (is (= expected (:body actual)))))))

(deftest nonrepresentable-bodies
  (doseq [[source error]
          [["def f(x : UInt8) : UInt8; return x; x; end" :non-tail-return]
           ["def f(x : UInt8) : UInt8; x / 2; end" :float-division]
           ["def f(x : UInt8) : UInt8; x &+ 1_u8; end" :wrapping-operator]
           ["def f(x : UInt8) : UInt8; -x; end" :unary-minus]
           ["def f(x : UInt8) : UInt8; other(x); end" :other-call]
           ["def f(x : UInt8) : UInt8; x + 1_u8; end" :integer-overflow]
           ["def f(x : UInt8) : UInt8; x - 1_u8; end" :integer-overflow]
           ["def f(x : UInt8, y : UInt8) : UInt8; x // y; end" :zero-divisor]
           ["def f(x : UInt8) : UInt8; x % 2_i32; end" :mixed-sign-division]
           ["def f(x : Int32) : Int32; x; end" :signed-domain]
           ["def f(x : UInt8) : UInt8; x ? x : 1_u8; end" :truthiness]
           ["def f(x : UInt8) : UInt8; x if x < 1; end" :implicit-nil]
           ["def f(x : UInt8) : Bool; 0 < (x // 1_u8) < 3; end" :chain-middle]
           ["def f(x : UInt8) : UInt8; f(1); end" :self-call-type]]]
    (testing source
      (let [actual (evidence/lower (decl source))]
        (is (= error (:error actual)) (pr-str actual))
        (is (string? (:reason actual)))))))

(deftest kernel-names-do-not-shadow-recursion-or-bindings
  (doseq [name ["quot" "rem"]]
    (let [recursion (str "def " name "(a : UInt8, b : UInt8) : UInt8; "
                         "b < 1 ? a : " name "(a, 0_u8); end")
          parameter (str "def identity(" name " : UInt8) : UInt8; " name "; end")]
      (doseq [source [recursion parameter]]
        (let [actual (evidence/lower (decl source))]
          (is (= :reserved-kernel-name (:error actual)))
          (is (= (str "kernel reserves the identifier " name) (:reason actual))))))))

(deftest evidence-kit-laws
  (let [parsed (parse/parse (slurp "test/golden/crmod/src/crmod.cr"))
        by-name (into {} (map (juxt :name identity)) (:decls parsed))
        examples {:provable-decl (by-name "evidence_identity")
                  :unprovable-decl (by-name "evidence_untyped")}
        context {:tier descriptor :fixture examples :resolve requiring-resolve}]
    (is (every? some? (vals examples)) (pr-str (:error parsed)))
    (doseq [{:law/keys [id check]} tck/evidence-laws]
      (testing (str id)
        (let [answer (check context)]
          (is (true? answer) (pr-str answer)))))))
