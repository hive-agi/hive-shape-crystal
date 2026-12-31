;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.rewrite-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.render :as render]
            [hive-shape-crystal.rewrite :as rewrite]
            [hive-shape.lang.schema :as schema]
            [hive-shape.lang.unify :as unify]))

(defn- ast [source]
  (let [{:keys [ast] :as parsed} (parse/parse source)]
    (or ast (throw (ex-info "Crystal must parse the rewrite fixture" parsed)))))

(deftest patterns-are-renderable-after-substitution
  (doseq [[pattern template input expected role bindings]
          [["outer(__x)" "other(__x)" "outer(Pkg::Item)" "other(Pkg::Item)" :expr #{:x}]
           ["__obj.run(__arg) do |x|\n  x\nend" "__obj.map(__arg) do |x|\n  x\nend"
            "thing.run(9) do |x|\n  x\nend" "thing.map(9) do |x|\n  x\nend" :expr #{:obj :arg}]
           ["def test; __body; end" "def test; wrap(__body); end"
            "# a doc comment\ndef test; 1 + 2; end" "def test; wrap(1 + 2); end" :decl #{:body}]
           ["Pkg::Hole__part" "Other::Hole__part" "Pkg::Number" "Other::Number" :expr #{:part}]
           ["def typed(v : Hole__type); v; end" "def typed(v : Array(Hole__type)); v; end"
            "def typed(v : Int32?); v; end" "def typed(v : Array(Int32?)); v; end" :decl #{:type}]
           ["__action if __guard" "__action unless __guard"
            "show(42) if enabled" "unless enabled; show(42); end" :stmt #{:action :guard}]
           ["private def __method; __body; end" "protected def __method; __body; end"
            "private def pick; 1; end" "protected def pick; 1; end" :decl #{:method :body}]
           ["module Hole__module; __body; end" "module Hole__module; __body; end"
            "module Thing; def first; 1; end; end" "module Thing; def first; 1; end; end" :decl #{:module :body}]
           ["[__x, __x]" "[__x]" "[foo(1),\n foo(1)]" "[foo(1)]" :expr #{:x}]
           ["pair(_, __last)" "one(__last)" "pair(96, 3)" "one(3)" :expr #{:last}]
           ["prefix(__first, *__rest_more)" "gather(*__rest_more, __first)" "prefix(1, 2, 3)" nil :expr #{:first :more}]
           ["prefix(__first, *__rest_more)" "gather(__first, *__rest_more)" "prefix(1, 2, 3)" "gather(1, 2, 3)" :expr #{:first :more}]
           ["prefix(*__rest_more)" "gather(*__rest_more)" "prefix()" "gather()" :expr #{:more}]
           ["value = __e" "value = wrap(__e)" "value = 3" "value = wrap(3)" :stmt #{:e}]]]
    (testing (str pattern " against " input)
      (let [p (rewrite/pattern pattern {})
            t (rewrite/pattern template {})
            data (ast input)
            bound (rewrite/match-pattern p data)
            result (rewrite/rewrite-node p t data)]
        (is (schema/valid-pattern-answer? p) (pr-str p))
        (is (= role (:role p)))
        (is (= bindings (:holes p) (set (keys bound))))
        (if expected
          (let [printed (render/render (:node result))]
            (is (= bound (:bindings result)))
            (is (string? printed) (pr-str printed))
            (when (string? printed)
              (is (= (rewrite/normalize-node (ast expected))
                     (rewrite/normalize-node (ast printed))))))
          (is (= :pattern/rest-position (:error result))))))))

(deftest matching-normalizes-only-layout-and-documentation
  (let [p (rewrite/pattern "[__x, __x]" {})
        t (rewrite/pattern "[__x]" {})
        code (ast "[run(1),\n\n run(1)]")]
    (is (nil? (unify/unify (:node p) code)))
    (is (= (unify/unify (:node p) (rewrite/normalize-node code)) (rewrite/match-pattern p code)))
    (is (nil? (rewrite/rewrite-node p t (ast "[run(1), run(2)]")))))
  (let [p (rewrite/pattern "f(__x)" {})]
    (is (nil? (rewrite/match-pattern p (ast "obj.f(1)"))))
    (is (nil? (rewrite/match-pattern p (ast "f(1) { 2 }")))))
  (let [p (rewrite/pattern "def f; __body; end" {})
        t (rewrite/pattern "def f; mark(__body); end" {})
        decl (first (:decls (parse/parse "# a comment\ndef f; 23; end")))
        rewritten (rewrite/rewrite-node p t decl)]
    (is (= "def f\n  mark(23)\nend" (render/render rewritten)))))

(deftest unsafe-or-invalid-patterns-refuse-by-name
  (doseq [[snippet error] [[nil :pattern/not-source]
                           ["   " :pattern/blank]
                           ["# just a comment" :pattern/blank]
                           ["def broken(" :crystal/syntax]
                           ["call(*__rest_args, 2)" :pattern/rest-position]]]
    (is (= error (:error (rewrite/pattern snippet {})))))
  (let [target (ast "f(1)")
        pattern (rewrite/pattern "f(__x)" {})]
    (is (= :pattern/unbound-template (:error (rewrite/rewrite-node pattern (rewrite/pattern "g(__y)" {}) target))))
    (is (= :pattern/anonymous-template (:error (rewrite/rewrite-node pattern (rewrite/pattern "g(_)" {}) target)))))
  (is (= #{} (:holes (rewrite/pattern "say(\"__not_a_hole\") # __ignored" {}))))
  (let [fake (reify port/AstSource
               (ast-of [_ _] {:error :synthetic :reason "stub"}))]
    (is (= {:error :synthetic :reason "stub"} (rewrite/pattern "f(1)" {:port fake})))))

(deftest discontiguous-heredoc-is-not-safe-to-substitute
  (let [source "emit(<<-DOC)\nhello #{name}\nDOC"
        node (ast source)
        p (rewrite/pattern "emit(__message)" {})
        t (rewrite/pattern "echo(__message)" {})
        [[_ _ line col] latest] [(:span node) (parse/node-end node)]]
    (is (pos? (compare latest [line col])))
    (is (= :pattern/discontiguous-heredoc (:error (rewrite/pattern source {}))))
    (is (= :pattern/discontiguous-heredoc (:error (rewrite/match-pattern p node))))
    (is (= :pattern/discontiguous-heredoc (:error (rewrite/rewrite-node p t node))))
    (is (= :pattern/heredoc
           (:error (rewrite/rewrite-node (rewrite/pattern "__message" {}) t (first (:args node))))))))
