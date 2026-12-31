;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.edit-test
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [hive-shape-crystal.edit :as edit]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]))

(defn- format-source [source]
  (let [ans (port/format-of crystalast/default-port source)]
    (or (:ok ans) (throw (ex-info "Crystal formatter required for edit tests" ans)))))

(deftest addressed-extents
  (let [source (str "module Outer\n  class Inner\n    # doc\n    @[Marker]\n"
                    "    private def work\n      42\n    end\n  end\nend\n")]
    (is (= {:start-line 4 :end-line 7} (edit/decl-extent source 4)))
    (is (= {:start-line 2 :end-line 8} (edit/decl-extent source 2)))
    (doseq [[line error] [[0 :invalid-address] [10 :invalid-address] ["4" :invalid-address]
                          [3 :comment-line] [5 :inside-declaration] [6 :inside-declaration]]]
      (is (= error (:error (edit/decl-extent source line))))))
  (is (= {:start-line 1 :end-line 1} (edit/decl-extent "def short; end\n" 1)))
  (is (= :ambiguous-declaration (:error (edit/decl-extent "X = 1; Y = 2\n" 1))))
  (is (= :shared-declaration-line (:error (edit/decl-extent "X = 1; puts 2\n" 1))))
  (is (= :no-declaration (:error (edit/decl-extent "puts 42\n" 1))))
  (is (= {:start-line 2 :end-line 2} (edit/decl-extent "enum Shade\n  Amber\nend\n" 2))))

(deftest gates-and-refusals
  (let [clean "def ping; end\n" dirty "def ping ;end" malformed "def ping\n"]
    (is (= {:ok clean} (edit/verify clean)))
    (is (= {:error :not-formatted :formatted clean}
           (select-keys (edit/verify dirty) [:error :formatted])))
    (is (= :crystal/syntax (:error (edit/verify malformed))))
    (is (= :crystal/source (:error (edit/verify nil))))
    (doseq [r [(edit/replace-decl dirty 1 malformed) (edit/delete-decl dirty 1)
               (edit/replace-decl-with dirty 1 nil) (edit/insert-decl-after dirty 1 malformed)]]
      (is (= :input-not-formatted (:error r))))
    (is (= :invalid-declaration-text (:error (edit/replace-decl clean 1 42))))
    (is (= :crystal/syntax (:error (edit/replace-decl clean 1 malformed))))
    (doseq [text ["" "puts 1" "def a; end\ndef b; end" "def b; end\nputs 1" "puts 1\ndef b; end"]]
      (is (= :not-one-declaration (:error (edit/replace-decl clean 1 text))) text))
    (is (= :not-one-declaration (:error (edit/insert-decl-after clean 1 "a = 1"))))
    (is (= :invalid-address (:error (edit/delete-decl clean 2))))
    (is (= {:ok true :source "def pong; end\n" :deleted-text "def ping; end"}
           (edit/replace-decl-with clean 1 (first (:decls (parse/parse "def pong; end\n")))))))
  (testing "a changed assignment does not silently realign neighbors"
    (let [source (format-source "A = 1\nLONG = 2\n")]
      (is (= :non-local-format (:error (edit/replace-decl source 1 "VERY_LONG_CONSTANT = 9")))))))

(deftest refusals-before-the-edit
  (let [calls (atom [])
        refusal {:error :crystal/no-toolchain :reason "Crystal executable not found"}
        denied (reify port/AstSource
                 (available? [_] false)
                 (ast-of [_ _] (swap! calls conj :parse) refusal)
                 (asts-of-files [_ _] (throw (AssertionError. "Unexpected batch")))
                 (format-of [_ _] (throw (AssertionError. "Formatted despite parse refusal"))))]
    (is (= refusal (edit/replace-decl "def ping; end\n" 1 "def pong; end" {:port denied})))
    (is (= [:parse] @calls)))
  (let [calls (atom [])
        injected (reify port/AstSource
                   (available? [_] true)
                   (ast-of [_ s] (swap! calls conj [:parse s]) {:ok {:t :nop}})
                   (asts-of-files [_ _] (throw (AssertionError. "Unexpected batch")))
                   (format-of [_ s] (swap! calls conj [:format s]) {:ok "Canonical\n"}))]
    (is (= :input-not-formatted (:error (edit/delete-decl "dirty" -1 {:port injected}))))
    (is (= [[:parse "dirty"] [:format "dirty"]] @calls))))

(deftest delete-only-attached-comments
  (let [source (format-source (str "class Box\n  # independent\n\n  # old docs\n  # second line\n"
                                  "  def one; end\n\n  def two; end\nend\n"))
        first-edit (edit/delete-decl source 6)
        last-edit (edit/delete-decl source 8)]
    (is (= "  # old docs\n  # second line\n  def one; end" (:deleted-text first-edit)))
    (is (= "class Box\n  # independent\n\n  def two; end\nend\n" (:source first-edit)))
    (is (= "class Box\n  # independent\n\n  # old docs\n  # second line\n  def one; end\nend\n"
           (:source last-edit)))
    (is (= "class Box\nend\n" (:source (edit/delete-decl "class Box\n  def only; end\nend\n" 2))))
    (is (= "" (:source (edit/delete-decl "def only; end\n" 1))))
    (is (= "#!/usr/bin/env crystal\n" (:source (edit/delete-decl "#!/usr/bin/env crystal\ndef only; end\n" 2))))))

(deftest delayed-heredoc-arguments
  (let [text "A = f(<<-DOC, 1)\n  first\n    second\n  DOC\n"
        new-text "B = f(<<-DOC, 2)\n  changed\n    kept\n  DOC\n"]
    (doseq [[wrap line] [[identity 1] [#(str "class Box\n" % "end\n") 2]]
            :let [source (format-source (wrap text))
                  result (edit/replace-decl source line new-text)
                  insert (edit/insert-decl-after source line new-text)
                  delete (edit/delete-decl source line)]]
      (is (= {:start-line line :end-line (+ 3 line)} (edit/decl-extent source line)))
      (is (= (format-source (wrap new-text)) (:source result)))
      (is (= (format-source (wrap (str text new-text))) (:source insert)))
      (is (= (format-source (wrap "")) (:source delete)))
      (is (str/includes? (:source result) "\n  changed\n    kept\n  DOC")))))

(deftest heredoc-header-with-a-second-statement-is-not-addressable
  (doseq [[header bodies] [["A = <<-X" "  x\n  X\n"]
                          ["A = f(<<-X)" "  x\n  X\n"]
                          ["A = f(<<-X, <<-Y)" "  x\n  X\n  y\n  Y\n"]
                          ["A = {<<-X, <<-Y}" "  x\n  X\n  y\n  Y\n"]]
          arrange [#(str "puts 2; " %) #(str % "; puts 2")]
          [wrap line] [[identity 1] [#(str "class A\n" % "end\n") 2]]
          :let [source (format-source (wrap (str (arrange header) "\n" bodies)))]]
    (is (= {:ok source} (edit/verify source)))
    (doseq [answer [(edit/decl-extent source line)
                    (edit/replace-decl source line "B = 3")
                    (edit/insert-decl-after source line "B = 3")
                    (edit/delete-decl source line)]]
      (is (= :shared-declaration-line (:error answer)) (pr-str [source answer])))))

(deftest visible-user-macros-are-not-stock-declarations
  (doseq [name ["getter" "getter!" "getter?" "setter" "property" "property!" "property?"
                "class_getter" "class_getter!" "class_getter?" "class_setter"
                "class_property" "class_property!" "class_property?" "record"]
          :let [arg (if (= name "record") "Pair" "value")
                source (format-source (str "class Example\n  macro " name "(name)\n    puts 99\n  end\n\n  " name " " arg "\nend\n"))]]
    (is (= :inside-declaration (:error (edit/decl-extent source 6))) name)
    (is (= :inside-declaration (:error (edit/delete-decl source 6))) name)
    (is (= :inside-declaration (:error (edit/replace-decl source 6 "X = 1"))) name)
    (is (= :inside-declaration (:error (edit/insert-decl-after source 6 "X = 1"))) name))
  (doseq [[source line] [["class Base\n  macro getter(name)\n    puts 99\n  end\nend\n\nclass Derived < Base\n  getter value\nend\n" 8]
                        ["module Mix\n  macro getter(name)\n    puts 99\n  end\nend\n\nclass Example\n  include Mix\n  getter value\nend\n" 9]
                        ["class Example\n  macro getter(name)\n    puts 99\n  end\nend\n\nclass Example\n  getter value\nend\n" 8]]]
    (is (= :inside-declaration (:error (edit/decl-extent source line)))))
  (doseq [[source line] [["class Example\n  macro getter(a, b)\n  end\n\n  getter value : Int32 = 1\nend\n" 5]
                        ["class Example\n  getter value : Int32 = 1\n\n  macro getter(name)\n  end\nend\n" 2]
                        ["class Unrelated\n  macro getter(name)\n  end\nend\n\nclass Example\n  getter value : Int32 = 1\nend\n" 7]
                        ["macro getter(name)\nend\n\nclass Example\n  getter value : Int32 = 1\nend\n" 5]]]
    (is (= {:start-line line :end-line line} (edit/decl-extent source line)))))

(deftest macro-lookup-respects-stock-precedence-and-opaque-expansions
  (doseq [[text err] [["macro record(__name name, *properties, **kwargs)\n  puts 99\nend\nrecord Pair\n" :no-declaration]
                      ["macro record(name)\n  puts 99\nend\nrecord Pair\n" nil]
                      ["private macro getter(name)\n  puts 99\nend\ngetter foo\n" nil]
                      ["class A\n  {% if true %}\n    macro getter(name)\n      puts 99\n    end\n  {% end %}\n  getter foo\nend\n" :inside-declaration]
                      ["class A\n  def self.getter(value)\n    puts 99\n  end\n\n  getter foo\nend\n" :inside-declaration]]
          :let [source (format-source text)
                line (inc (first (keep-indexed #(when (re-matches #"\s*(?:getter foo|record Pair)" %2) %1)
                                               (str/split-lines source))))]]
    (is (= err (:error (edit/decl-extent source line))) source)))

(deftest column-one-multiline-string
  (let [s "module Box\n  def old; end\nend\n"
        text "def payload\n  \"α first\n\t  second 😀\nthird\"\nend"
        result (edit/replace-decl s 2 text)]
    (is (:ok result) (pr-str result))
    (is (str/includes? (:source result) "\"α first\n\t  second 😀\nthird\""))))

(deftest refuse-formatter-literal-loss-and-heredoc-neighbors
  (is (= :literal-content-changed
         (:error (edit/replace-decl "def old; end\n" 1 "X = \"a \nb\""))))
  (let [text "A = f(<<-E); puts 42\n  hi\n  E\n"]
    (is (= :shared-declaration-line (:error (edit/delete-decl text 1))))
    (is (= :not-one-declaration
           (:error (edit/replace-decl "def old; end\n" 1 text))))))

(deftest preserve-binary-string-payload
  (let [old "X = 1\n"
        new "X = \"\\xFF\nother\"\n"]
    (is (= new (:source (edit/replace-decl old 1 new)))))
  (is (= :literal-content-changed
         (:error (edit/replace-decl "X = 1\n" 1 "X = \"\\xFF \nother\"\n")))))

(deftest fail-closed-with-incomplete-spans
  (let [source "def a; end\n"
        injected (reify port/AstSource
                   (available? [_] true)
                   (ast-of [_ _] {:ok {:t :def :name "a" :span [1 1]}})
                   (asts-of-files [_ _] (throw (AssertionError. "Unexpected batch")))
                   (format-of [_ s] {:ok s}))]
    (is (= :incomplete-span (:error (edit/decl-extent source 1 {:port injected}))))
    (is (= :incomplete-span (:error (edit/delete-decl source 1 {:port injected})))))
  (is (= :crystal/render (:error (edit/replace-decl-with "def a; end\n" 1 nil)))))

(defn- unchanged-flanks?
  [prefix suffix out]
  (and (string? out) (<= (+ (count prefix) (count suffix)) (count out))
       (str/starts-with? out prefix) (str/ends-with? out suffix)))

(defspec edit-preserves-both-flanks 36
  (prop/for-all [n (gen/choose -900 900)
                 depth (gen/choose 0 3)
                 msg (gen/elements ["café" "漢字" "glyph 😀"])]
    (let [open (apply str (for [i (range depth)] (str (apply str (repeat (* 2 i) " ")) "module M" i "\n")))
          close (apply str (for [i (reverse (range depth))] (str (apply str (repeat (* 2 i) " ")) "end\n")))
          ind (apply str (repeat (* 2 depth) " "))
          prefix (str open ind "def before; end # " msg "\n\n")
          old (str ind "def anchor\n" ind "  " n "\n" ind "end\n")
          tail (str ind "def after; end # " msg "\n" close)
          source (str prefix old "\n" tail)
          line (+ 3 depth)
          new-text (str "def updated\n  \"" msg "\"\nend")
          changed (edit/replace-decl source line new-text)
          inserted (edit/insert-decl-after source line new-text)
          deleted (edit/delete-decl source line)]
      (and (= {:ok source} (edit/verify source))
           (:ok changed) (:ok inserted) (:ok deleted)
           (unchanged-flanks? prefix (str "\n" tail) (:source changed))
           (unchanged-flanks? (str prefix old) (str "\n" tail) (:source inserted))
           (unchanged-flanks? prefix tail (:source deleted))
           (= source (:source (edit/replace-decl source line old)))))))
