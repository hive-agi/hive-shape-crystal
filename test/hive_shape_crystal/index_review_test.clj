;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.index-review-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-crystal.calc.occurrences :as occurrences]
            [hive-shape-crystal.crystalcmd :as crystal]
            [hive-shape-crystal.index :as index]
            [hive-shape-crystal.refs :as refs])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- with-source [files f]
  (let [root (Files/createTempDirectory "crystal-index-review-" (make-array FileAttribute 0))]
    (try
      (doseq [[path source] files]
        (let [file (io/file (.toFile root) path)]
          (io/make-parents file)
          (spit file source :encoding "UTF-8")))
      (f (str root))
      (finally
        (doseq [file (reverse (file-seq (.toFile root)))] (Files/deleteIfExists (.toPath file)))))))

(defn- oracle [source expected f]
  (with-source {"main.cr" source}
    (fn [root]
      (let [result (crystal/run (crystal/resolution) ["run" "main.cr"] {:dir root :timeout-ms 90000})]
        (is (= expected (:ok result)) (pr-str (dissoc result :ok)))
        (f root (index/index-module root {}))))))

(defn- calls [answer from]
  (into {} (comp (filter #(and (= :calls (:rel %)) (= from (:from %))))
                 (map (juxt :to :confidence))) (:edges answer)))

(defn- uses [root id]
  (filter #(= :use (:kind %)) (:sites (refs/refs root id {}))))

(deftest user-macros-do-not-mint-built-in-declarations
  (oracle (str "class A\n  macro getter(name); end\n  getter foo\n  def run; foo; end\nend\n"
               "class B < A\n  getter foo\n  def run; foo; end\nend\n"
               "class Other\n  macro class_property(name); end\n  class_property phantom\nend\n"
               "macro record(__name name, *properties, **kwargs); end\nrecord Phantom, value : Int32\n"
               "class C\n  macro getter(x, y); end\n  getter real : Int32 = 7\nend\n"
               "def foo; 42; end\nputs A.new.run, B.new.run, C.new.real\n")
          "42\n42\n7\n"
          (fn [root a]
            (let [ids (set (map :id (:nodes a)))]
              (is (not-any? ids ["main/A#foo" "main/B#foo" "main/Other.phantom" "main/Phantom"]))
              (is (ids "main/C#real")))
            (is (= #{"main/foo"} (set (keys (calls a "main/A#run")))))
            (is (= 2 (count (uses root "main/foo")))))))

(deftest dispatch-keeps-compatible-fallbacks
  (oracle (str "def f(x : String); 7; end\n"
               "class A\n  def f(x : Symbol); 1; end\n  def self.cf(x : String); 3; end\n"
               "  def covered(x); 99; end\nend\n"
               "class B < A\n  def f(x : Int32); 2; end\n  def self.cf(x : Int32); 4; end\n"
               "  def test_f; f(:symbol) + f(\"\"); end\n  def test_cf; B.cf(\"\"); end\n"
               "  def covered(x); 10; end\n  def test_covered; covered(1); end\nend\n"
               "module M\n  def m(x : String); 5; end\nend\n"
               "module N\n  extend self\n  include M\n  def m(x : Int32); 6; end\nend\n"
               "def test_mix; N.m(\"\"); end\n"
               "puts B.new.test_f, B.new.test_cf, B.new.test_covered, test_mix\n")
          "8\n3\n10\n5\n"
          (fn [root a]
            (doseq [[from ids] [["main/B#test_f" ["main/B#f" "main/A#f" "main/f"]]
                                ["main/B#test_cf" ["main/B.cf" "main/A.cf"]]
                                ["main/test_mix" ["main/N#m" "main/M#m"]]]]
              (is (= (zipmap ids (repeat (index/confidence :overload))) (calls a from))))
            (is (= #{"main/B#covered"} (set (keys (calls a "main/B#test_covered")))))
            (is (= #{(index/confidence :overload)} (set (map :confidence (uses root "main/A#f"))))))))

(deftest constructors-use-the-generated-family-on-the-nearest-owner
  (oracle (str "class A\n  getter value : Int32\n  def initialize(x : String); @value = 1; end\nend\n"
               "class B < A\n  def initialize(x : Int32); @value = x; end\n"
               "  def initialize(x : Float64); @value = x.to_i; end\n"
               "  def self.new(x : Symbol); 4; end\nend\n"
               "class C < A; end\n"
               "def inherited; C.new(\"\"); end\n"
               "def generated; B.new(6); end\n"
               "def explicit; B.new(:symbol); end\n"
               "puts inherited.value, generated.value, explicit\n")
          "1\n6\n4\n"
          (fn [_ a]
            (is (= #{"main/A#initialize"} (set (keys (calls a "main/inherited")))))
            (is (= {"main/B#initialize" 0.55 "main/B#initialize~2" 0.55 "main/B.new" 0.55}
                   (calls a "main/generated"))))))

(deftest macro-dispatch-matches-compiler-precedence
  (oracle (str "def f; 1; end\nmacro f; 2; end\n"
               "macro prog(x); 3; end\n"
               "class A\n  macro choose(x); 4; end\n  def choose(x); 5; end\n"
               "  def bare; choose(0); end\n  def explicit; self.choose(0); end\n"
               "  def prog(x); 6; end\n  def block_program; prog(0); end\nend\n"
               "class Parent\n  macro only(x); 7; end\nend\n"
               "class Child < Parent\n  macro only(x,y); 8; end\n  def inherit; only(0); end\nend\n"
               "module Outer\n  macro loose; 9; end\n  class Inner\n    def loose; 10; end\n    def run; loose; end\n  end\nend\n"
               "def global_macro; f; end\ndef constant_macro; Parent.only(0); end\n"
               "puts global_macro, A.new.bare, A.new.explicit, A.new.block_program, Child.new.inherit, Outer::Inner.new.run, constant_macro\n")
          "2\n4\n5\n6\n7\n10\n7\n"
          (fn [root a]
            (doseq [[caller target] [["global_macro" "main/f~2"] ["A#bare" "main/A.choose"]
                                     ["A#explicit" "main/A#choose"] ["A#block_program" "main/A#prog"]
                                     ["Child#inherit" "main/Parent.only"] ["Outer::Inner#run" "main/Outer::Inner#loose"]
                                     ["constant_macro" "main/Parent.only"]]]
              (is (= #{target} (set (keys (calls a (str "main/" caller))))) caller))
            (is (empty? (uses root "main/f")))
            (is (= 1 (count (uses root "main/f~2")))))))

(defn- golden-files []
  (let [root (io/file "test/golden/crmod")]
    (into {} (map (fn [f] [(str (.relativize (.toPath root) (.toPath f))) (slurp f :encoding "UTF-8")]))
          (filter #(.isFile %) (file-seq root)))))

(defn- apply-rename! [root sites replacement]
  (doseq [[file sites] (group-by :file sites)]
    (let [path (io/file root file)
          lines (vec (str/split (slurp path :encoding "UTF-8") #"\n" -1))
          changed (reduce (fn [lines {:keys [line col end-col]}]
                            (update lines (dec line) #(str (subs % 0 (dec col)) replacement (subs % (dec end-col)))))
                          lines (sort-by (juxt :line :col) #(compare %2 %1) sites))]
      (spit path (str/join "\n" changed) :encoding "UTF-8"))))

(deftest every-type-opening-is-renameable
  (doseq [[id other-id name replacement openings]
          [["src.crmod.base/Crmod::Counter" "src.crmod.extensions.counter/Crmod::Counter" "Counter" "Tally" 2]
           ["src.crmod/Crmod" "src.crmod.base/Crmod" "Crmod" "Renamed" 3]]]
    (testing name
      (with-source (golden-files)
        (fn [root]
          (let [answer (refs/refs root id {})
                other (refs/refs root other-id {})
                sites (:sites answer)
                loc #(select-keys % [:file :line :col :end-col :text])]
            (is (= name (:name answer)))
            (is (= 1 (count (filter #(= :def (:kind %)) sites))))
            (is (= openings (count (filter #(= 1.0 (:confidence %)) sites))))
            (is (= (set (map loc sites)) (set (map loc (:sites other)))))
            (is (not-any? #(= (index/confidence :overload) (:confidence %)) sites))
            (apply-rename! root sites replacement)
            (let [result (crystal/run (crystal/resolution) ["spec"] {:dir root :timeout-ms 90000})]
              (is (not (:error result)) (pr-str result)))))))))

(deftest compact-type-openings-are-also-sites
  (oracle (str "module A; class B; end; end\nclass A::B; def f; 1; end; end\nputs A::B.new.f\n")
          "1\n" (fn [root _]
                   (let [sites (:sites (refs/refs root "main/A::B~2" {}))]
                     (is (= #{1 2 3} (set (map :line sites))))
                     (is (= 2 (count (filter #(= 1.0 (:confidence %)) sites))))))))

(deftest method-rename-warns-about-the-override-family
  (oracle (str "class A\n  def f; 1; end\n  def run; f; end\nend\n"
               "class B < A\n  def f; 2; end\nend\nputs B.new.run\n")
          "2\n" (fn [root _]
                   (doseq [[id related] [["main/A#f" "main/B#f"] ["main/B#f" "main/A#f"]]]
                     (is (some #(str/includes? % related) (:errors (refs/refs root id {}))))))))

(deftest implicit-method-uses-have-targets-and-rename-diagnostics
  (oracle (str "class A\n  getter n : Int32\n  def initialize(@n : Int32); end\n"
               "  def f(x : String); 1; end\n  def self.cf(x); 1; end\nend\n"
               "class B < A\n  def initialize(x : Int32); super(x + 1); end\n"
               "  def f(x : Int32); super(\"\"); end\n  def self.cf(x); super + 1; end\n"
               "  def g(x : Int32); 1; end\n  def g(x : String); 3; end\n"
               "  def g(y : Int32); previous_def + 1; end\nend\n"
               "puts B.new(1).n, B.new(1).f(0), B.cf(3), B.new(1).g(3)\n")
          "2\n1\n2\n2\n"
          (fn [root a]
            (doseq [[caller target token] [["main/B#initialize" "main/A#initialize" "super"]
                                           ["main/B#f" "main/A#f" "super"]
                                           ["main/B.cf" "main/A.cf" "super"]
                                           ["main/B#g~3" "main/B#g" "previous_def"]]]
              (is (contains? (calls a caller) target))
              (let [{:keys [indirect-sites errors]} (refs/refs root target {})]
                (is (= [token] (mapv :text indirect-sites)))
                (is (some #(str/includes? % "1 indirect reference") errors)))))))

(deftest unrelated-files-are-not-certain-targets
  (let [source {"caller.cr" "def run; Math.sqrt(4); end\nputs run\n"
                "replacement.cr" "module Math; def self.sqrt(n : Int32); 17; end; end\n"
                "src/link.cr" "require \"../replacement\"\n"}]
    (with-source source
      (fn [root]
        (let [result (crystal/run (crystal/resolution) ["run" "caller.cr"] {:dir root :timeout-ms 90000})
              a (index/index-module root {})
              id "replacement/Math.sqrt"]
          (is (= "2.0\n" (:ok result)))
          (is (= {id 0.5} (calls a "caller/run")))
          (is (= [0.5] (mapv :confidence (uses root id)))))))
    (with-source (assoc source "loader.cr" "require \"./caller\"\nrequire \"./src/link\"\nputs run\n")
      (fn [root]
        (let [a (index/index-module root {})
              id "replacement/Math.sqrt"]
          (is (= {id (index/confidence :constant-call)} (calls a "caller/run")))
          (is (= [(index/confidence :constant-call)] (mapv :confidence (uses root id)))))))))

(deftest shared-accessor-storage-is-ambiguous
  (oracle (str "class A\n  getter x = 0\n  setter x : Int32\n  def read; @x; end\nend\n"
               "a = A.new\na.x = 3\nputs a.read\n")
          "3\n"
          (fn [root a]
            (let [getter "main/A#x" setter "main/A#x="
                  field-edges (filter #(and (= :usage (:rel %)) (= "main/A#read" (:from %))) (:edges a))]
              (is (= {getter 0.55 setter 0.55} (into {} (map (juxt :to :confidence)) field-edges)))
              (doseq [[id other] [[getter setter] [setter getter]]]
                (let [{:keys [sites errors]} (refs/refs root id {})]
                  (is (= #{0.55} (into #{} (comp (filter #(= 4 (:line %))) (map :confidence)) sites)))
                  (is (some #(str/includes? % other) errors))))))))

(deftest macro-text-is-reported-but-never-spliced
  (oracle (str "def f; 1; end\nmacro m\n  f\nend\n"
               "macro no_match\n  # f\n  \"f\"\n  first_f\nend\n"
               "{% if true %}\n  puts f\n{% end %}\n"
               "{% for x in [1] %}\n  puts f\n{% end %}\nputs m\n")
          "1\n1\n1\n"
          (fn [root a]
            (let [{:keys [sites indirect-sites errors]} (refs/refs root "main/f" {})]
              (is (= [:def] (mapv :kind sites)))
              (is (= [3 6 7 11 14] (mapv :line indirect-sites)))
              (is (every? #(and (= "f" (:text %)) (= :macro-text (:rule %)) (< (:confidence %) 0.5)) indirect-sites))
              (is (some #(str/includes? % "5 indirect reference") errors))
              (is (not-any? #(and (= :calls (:rel %)) (= "main/f" (:to %))) (:edges a)))))))

(deftest pointers-and-parenthesized-calls-are-not-shadowed
  (oracle (str "def f; 1; end\nclass A\n  def self.f; 2; end\n  def f; 3; end\nend\n"
               "def global_pointer\n  f = 10\n  {f, f(), (->f).call}\nend\n"
               "def constant_pointer; (->A.f).call; end\n"
               "def unknown_pointer(obj); (->obj.f).call; end\n"
               "puts global_pointer, constant_pointer, unknown_pointer(A.new)\n")
          "{10, 1, 1}\n2\n3\n"
          (fn [root a]
            (is (= #{"main/f"} (set (keys (calls a "main/global_pointer")))))
            (is (= #{"main/A.f"} (set (keys (calls a "main/constant_pointer")))))
            (is (empty? (calls a "main/unknown_pointer")))
            (is (= 2 (count (uses root "main/f"))))
            (is (= [0.25] (mapv :confidence (uses root "main/A#f")))))))

(deftest string-describe-is-a-label-not-a-splice
  (let [files {"a.cr" "class A; end\n"
               "spec/a_spec.cr" (str "require \"spec\"\nrequire \"../a\"\n"
                                      "describe \"A\" do\n  it(\"label\") { 1.should eq(1) }\nend\n"
                                      "describe A do\n  it(\"type\") { A.new.should be_a(A) }\nend\n")}]
    (with-source files
      (fn [root]
        (let [probe (crystal/run (crystal/resolution) ["spec"] {:dir root :timeout-ms 90000})
              a (index/index-module root {})
              {:keys [sites indirect-sites]} (refs/refs root "a/A" {})]
          (is (not (:error probe)) (pr-str probe))
          (is (= [6] (mapv :line (filter #(= :tests (:rel %)) (:edges a)))))
          (is (not-any? #(= 3 (:line %)) sites))
          (is (some #(and (= 3 (:line %)) (= :unattributed (:rule %))) indirect-sites)))))))

(deftest template-generated-defs-lower-call-confidence
  (oracle (str "def f(x : Int32); 1; end\n"
               "{% if true %}\n  def f(x : String); 2; end\n{% end %}\n"
               "def caller; f(\"\"); end\nputs caller\n")
          "2\n" (fn [root a]
                   (is (= {"main/f" (index/confidence :overload)} (calls a "main/caller")))
                   (is (= [0.55] (mapv :confidence (uses root "main/f")))))))

(deftest reflected-name-bearing-fields-produce-disclosure-candidates
  (let [vocab (:nodes (edn/read-string (slurp (io/resource "crystalast/vocab.edn"))))
        fields #{:name :names :real-name :external-name :free-vars :type-vars :op}
        targets (for [[t ks] vocab, k ks :when (fields k)]
                  (let [s (if (= :op k) "+" "token")
                        scalar (if (#{:names :free-vars :type-vars} k) [s] s)]
                    [t k s scalar]))]
    (is (< 20 (count targets)))
    (doseq [[t k spelling field] targets]
      (testing (str t "/" k)
        (is (= [{:site [1 1 (inc (count spelling))] :syntax t :rule :unattributed}]
               (occurrences/written-occurrences spelling [spelling]
                 {:t t k field :span [1 1 1 (inc (count spelling))]})))))
    (is (= [{:site [1 1 6] :syntax :new-name-bearing-kind :rule :unattributed}]
           (occurrences/written-occurrences "token" ["token"]
             {:t :new-name-bearing-kind :foreign-name "token" :span [1 1 1 6]})))))

(deftest unattributed-written-tokens-and-count-limits
  (with-source {"main.cr" (str "def f; 1; end\n"
                               "def accepts(*, f); f; end\n"
                               "accepts(f: 3)\n1.responds_to?(:f)\n:f\n"
                               (apply str (repeat 205 ":f\n")))}
    (fn [root]
      (let [{:keys [sites indirect-sites errors]} (refs/refs root "main/f" {})]
        (is (= [:def] (mapv :kind sites)))
        (is (= 200 (count indirect-sites)))
        (is (= #{2 3 4 5 6} (set (take 5 (distinct (map :line indirect-sites))))))
        (is (every? #(= "f" (:text %)) indirect-sites))
        (is (some #(str/includes? % "210 indirect reference") errors))))))
