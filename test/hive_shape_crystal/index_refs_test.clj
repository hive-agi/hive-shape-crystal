;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.index-refs-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.lang.schema :as schema]
            [hive-shape.lang.tck :as tck]
            [hive-shape-crystal.crystalcmd :as crystal]
            [hive-shape-crystal.descriptor :as descriptor]
            [hive-shape-crystal.index :as index]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.refs :as refs])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private golden "test/golden/crmod")

(defn- scratch
  "Run f with disposable Crystal sources, cleaning up even on failure."
  [sources f]
  (let [root (Files/createTempDirectory "crystal-index-" (make-array FileAttribute 0))]
    (try
      (doseq [[path s] sources]
        (let [file (io/file (.toFile root) path)] (io/make-parents file) (spit file s)))
      (f (str root))
      (finally
        (doseq [file (reverse (file-seq (.toFile root)))] (Files/deleteIfExists (.toPath file)))))))

(defn- edges-to [answer source relation]
  (into #{} (comp (filter #(and (= source (:from %)) (= relation (:rel %)))) (map :to)) (:edges answer)))

(deftest index-and-refs-kit-laws
  (let [report (tck/conform descriptor/descriptor {:root golden :ref-id "src.crmod/Crmod::Math.twice"})
        relevant? #(#{"index" "refs"} (namespace (:law %)))
        runs (filter relevant? (:runs report))]
    (is (= 11 (count runs)))
    (is (empty? (filter relevant? (:skips report))))
    (doseq [{:keys [law ok detail]} runs] (is ok (str law ": " detail)))))

(deftest probe-does-not-walk-or-parse
  (let [provider (reify port/AstSource
                   (available? [_] true)
                   (ast-of [_ _] (throw (AssertionError. "parse during probe")))
                   (asts-of-files [_ _] (throw (AssertionError. "batch during probe")))
                   (format-of [_ _] (throw (AssertionError. "format during probe"))))]
    (is (= {:available? true} (index/index-module ::not-a-root {:probe? true :port provider})))))

(deftest paths-and-per-file-errors
  (scratch {"main.cr" "require \"./a/**\"\nrequire \"./direct\"\nrequire \"./other/*\"\nrequire \"../external\"\nclass Main; end\n"
            "a/crate.cr" "class Crate; end\n"
            "a/b.cr" "class Nested; end\n"
            "a.b.cr" "class Flat; end\n"
            "a/deep/test.cr" "class Deep; end\n"
            "other/okay.cr" "class Okay; end\n"
            "other/deep/no.cr" "class No; end\n"
            "direct/direct.cr" "class Direct; end\n"
            "bad.cr" "class\n"
            "spec/pass.cr" "def helper; end\n"
            "bin/b.cr" "class Bin; end\n" "lib/a.cr" "class Library; end\n"
            "tmp/c.cr" "class Tmp; end\n" "node_modules/d.cr" "class Pkg; end\n"
            ".hidden/e.cr" "class Hidden; end\n"}
           (fn [root]
             (let [answer (index/index-module root {})
                   modules (into {} (map (juxt :file :module)) (:nodes answer))]
               (is (schema/valid-index-answer? answer))
               (is (= 10 (count (:packages answer))))
               (is (= 1 (count (:errors answer))))
               (is (str/starts-with? (first (:errors answer)) "bad.cr:"))
               (is (not= (modules "a/b.cr") (modules "a.b.cr")))
               (is (= (set (map modules ["a/b.cr" "a/crate.cr" "a/deep/test.cr"]))
                      (edges-to answer "main/require ./a/**" :imports)))
               (is (= #{(modules "other/okay.cr")} (edges-to answer "main/require ./other/*" :imports)))
               (is (= #{(modules "direct/direct.cr")} (edges-to answer "main/require ./direct" :imports)))
               (is (empty? (edges-to answer "main/require ../external" :imports)))
               (is (= ["helper"] (mapv :name (filter :test (:nodes answer)))))))))

(deftest file-discovery-does-not-escape-through-symlinks
  (scratch {"outside/private.cr" "class Outside; end\n"
            "root/main.cr" "require \"./outside\"\nrequire \"./tree/**\"\nclass Main; end\n"
            "root/tree/code.cr" "class Inside; end\n"
            "root/.hidden/other.cr" "class Hidden; end\n"}
           (fn [outer]
             (let [path #(.toPath (io/file outer %))
                   attrs (make-array FileAttribute 0)
                   links {"root/outside.cr" "outside/private.cr"
                          "root/escape" "outside"
                          "root/hidden.cr" "root/.hidden/other.cr"
                          "root/tree/cycle" "root"
                          "root/inside.cr" "root/tree/code.cr"}]
               (try
                 (doseq [[from to] links] (Files/createSymbolicLink (path from) (path to) attrs))
                 (let [a (index/index-module (str (path "root")) {})]
                   (is (= #{"main.cr" "tree/code.cr" "inside.cr"} (set (map :file (:nodes a)))))
                   (is (empty? (edges-to a "main/require ./outside" :imports)))
                   (is (= #{"tree.code"} (edges-to a "main/require ./tree/**" :imports))))
                 (finally (doseq [link (keys links)] (Files/deleteIfExists (path link)))))))))

(deftest scope-false-friends
  (scratch {"base.cr" (str "class Base\n  class Token; end\n  def act(v); end\nend\n"
                            "module A\n  class Token; end\n  class B < Base\n"
                            "    def nested(x : Token); act(x); end\n  end\nend\n"
                            "class A::B\n  def act; end\n  def act(v, w); end\n"
                            "  def compact(x : Token)\n    act\n    act(x)\n    act(x, x)\n  end\n"
                            "  def local(act : Int32); act; end\n"
                            "  def assigned\n    act = 2\n    act\n  end\nend\n"
                            "class Unrelated\n  def act(v); end\n  def call; act(1); end\nend\n")}
           (fn [root]
             (let [a (index/index-module root {})]
               (is (= #{"base/Base#act"} (edges-to a "base/A::B#nested" :calls)))
               (is (= #{"base/Base::Token"} (edges-to a "base/A::B#nested" :usage)))
               (is (= #{"base/Base::Token"} (edges-to a "base/A::B#compact" :usage)))
               (is (= #{"base/A::B#act" "base/A::B#act~2" "base/Base#act"}
                      (edges-to a "base/A::B#compact" :calls)))
               (is (= #{"base/Unrelated#act"} (edges-to a "base/Unrelated#call" :calls)))
               (is (empty? (edges-to a "base/A::B#local" :calls)))
               (is (empty? (edges-to a "base/A::B#assigned" :calls)))
               (is (= #{"base/A::B#act" "base/A::B#act~2" "base/A::B#compact" "base/A::B#local" "base/A::B#assigned"}
                      (edges-to a "base/A::B~2" :defines-method)))))))

(deftest names-for-renaming
  (scratch {"a.cr" (str "class A\n  property name : String\n  getter? ready : Bool\n"
                         "  def initialize(@name : String); end\n"
                         "  def val=(x); end\n  def real?; @real; end\n"
                         "  def [](x); end\n  def []=(x, v); end\n  def +(other); end\n  def ==(other); end\n"
                         "  def render(x)\n    x.val = 3\n    x.ready?\n    x.name = @name\n    x.real?\n"
                         "    self.[](0)\n    self.[]=(0, x)\n    self[0]\n    self[0] = x\n    x += 1\n    x != self\n  end\nend\n"
                         "class A\n  def again; @name; end\nend\n"
                         "class Desc < A\n  def view; @name; end\nend\n")}
           (fn [root]
             (doseq [[id written exact indirect] [["name" "name" 6 0] ["ready?" "ready" 2 0]
                                                   ["val=" "val" 2 0] ["real?" "real?" 2 0]
                                                   ["[]" "[]" 2 1] ["[]=" "[]=" 2 1]
                                                   ["+" "+" 1 1] ["==" "==" 1 1]]]
               (testing id
                 (let [{:keys [name sites indirect-sites errors] :as a} (refs/refs root (str "a/A#" id) {})]
                   (is (schema/valid-refs-answer? a) (pr-str a))
                   (is (= written name))
                   (is (= exact (count sites)) (pr-str sites))
                   (is (= 1 (count (filter #(= :def (:kind %)) sites))))
                   (is (every? #(= written (:text %)) sites))
                   (is (= indirect (count (remove #(= :unattributed (:rule %)) indirect-sites))))
                   (is (= (if (pos? indirect) 1 0) (count errors))))))
             (is (= :crystal/unknown-id (:error (refs/refs root "a/absent" {})))))))

(deftest compact-namespaces-match-the-compiler
  (let [source (str "class Helper\n  def self.origin; :top; end\nend\n"
                    "class Base\n  Token = :base\nend\n"
                    "module A\n  X = 42\n  Token = :namespace\n"
                    "  class Helper\n    def self.origin; :namespace; end\n  end\nend\n"
                    "class A::B\n  def self.answer\n    {X, Helper.origin}\n  end\nend\n"
                    "class A::C < Base; end\n"
                    "class A::C::D\n  def self.answer\n    {Helper.origin, Token}\n  end\nend\n"
                    "class A::E < Base\n  def self.answer; Token; end\nend\n"
                    "puts A::B.answer\nputs A::C::D.answer\nputs A::E.answer\n")]
    (scratch {"scope.cr" source}
             (fn [root]
               (let [probe (crystal/run (crystal/resolution) ["run" (str root "/scope.cr")] {:dir root :timeout-ms 90000})
                     a (index/index-module root {})]
                 (is (= "{42, :namespace}\n{:namespace, :base}\nbase\n" (:ok probe)) (pr-str (dissoc probe :ok)))
                 (is (= #{"scope/A::X" "scope/A::Helper"} (edges-to a "scope/A::B.answer" :usage)))
                 (is (= #{"scope/A::Helper" "scope/Base::Token"} (edges-to a "scope/A::C::D.answer" :usage)))
                 (is (= #{"scope/Base::Token"} (edges-to a "scope/A::E.answer" :usage)))
                 (doseq [owner ["A::B" "A::C::D"]]
                   (is (= #{"scope/A::Helper.origin"} (edges-to a (str "scope/" owner ".answer") :calls)))))))))

(deftest receiver-and-signature-metadata
  (let [source (str "annotation Decl; end\nmodule A\n  C = 42\n  class B; end\nend\n"
                    "module X\n  C = 0\n  def A::B.answer; C; end\nend\n"
                    "module U\n  extend self\n  # Public docs.\n  @[Decl]\n"
                    "  protected def assemble(\n    x : Int32,\n    y : Int32\n  ) : Int32\n    x + y\n  end\n"
                    "  def self.run; self.assemble(1, 2); end\n  def self.this : self; self; end\nend\n")]
    (scratch {"meta.cr" source}
             (fn [root]
               (let [a (index/index-module root {})
                     i (into {} (map (juxt :id identity)) (:nodes a))]
                 (is (= ["Method" "meta/A::B" "A::B"]
                        ((juxt :label :parent :receiver) (i "meta/A::B.answer"))))
                 (is (= #{"meta/A" "meta/A::B" "meta/A::C"} (edges-to a "meta/A::B.answer" :usage)))
                 (is (= #{"meta/U#assemble"} (edges-to a "meta/U.run" :calls)))
                 (is (= {:signature "protected def assemble( x : Int32, y : Int32 ) : Int32"
                         :return-type "Int32" :doc "Public docs." :line 13 :end-line 19 :exported false}
                        (select-keys (i "meta/U#assemble") [:signature :return-type :doc :line :end-line :exported])))
                 (is (= "self" (:return-type (i "meta/U.this")))))))))

(deftest sample-calls-distinguish-unknown-and-ambiguous-receivers
  (scratch {"calls.cr" (str "class Parent\n  private def choose(x : Int32); end\n"
                            "  private def choose(x : String); end\nend\n"
                            "class Child < Parent\n  def pick(x)\n    self.choose(x)\n    x.choose(1)\n  end\nend\n")}
           (fn [root]
             (let [a (index/index-module root {})
                   calls (filter #(and (= :calls (:rel %)) (= "calls/Child#pick" (:from %))) (:edges a))
                   uses (filter #(= :use (:kind %)) (:sites (refs/refs root "calls/Parent#choose" {})))]
               (is (= #{"calls/Parent#choose" "calls/Parent#choose~2"} (set (map :to calls))))
               (is (= #{7} (set (map :line calls))))
               (is (= #{(index/confidence :overload)} (set (map :confidence calls))))
               (is (= {7 (index/confidence :overload), 8 (index/confidence :unknown-receiver)}
                      (into {} (map (juxt :line :confidence)) uses)))))))
