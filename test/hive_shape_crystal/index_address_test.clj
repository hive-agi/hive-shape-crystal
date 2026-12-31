;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.index-address-test
  "Addresses a host can key by, and the declaration an edge ends on."
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-crystal.calc.scope :as scope]
            [hive-shape-crystal.crystalcmd :as crystal]
            [hive-shape-crystal.index :as index]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.refs :as refs])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- with-source [files f]
  (let [root (Files/createTempDirectory "crystal-index-address-" (make-array FileAttribute 0))]
    (try
      (doseq [[path source] files]
        (let [file (io/file (.toFile root) path)]
          (io/make-parents file)
          (spit file source :encoding "UTF-8")))
      (f (str root))
      (finally
        (doseq [file (reverse (file-seq (.toFile root)))] (Files/deleteIfExists (.toPath file)))))))

(defn- oracle [root entry expected]
  (let [result (crystal/run (crystal/resolution) ["run" entry] {:dir root :timeout-ms 90000})]
    (is (= expected (:ok result)) (pr-str (dissoc result :ok)))))

(defn- edges [answer from rel]
  (into {} (comp (filter #(and (= from (:from %)) (= rel (:rel %)))) (map (juxt :to :confidence)))
        (:edges answer)))

(defn- dangling
  "Edges with an end that no node answers for."
  [{:keys [nodes edges packages]}]
  (let [known (into (set (map :id nodes)) (map :module) packages)]
    (remove #(and (known (:from %)) (known (:to %))) edges)))

(deftest undeclared-path-prefixes-are-modules
  (with-source {"lib.cr" "module A::B::C\n  extend self\n  def hit; 3; end\nend\n"
                "near.cr" (str "module A::E\n  def self.sibling; B::C.hit; end\nend\n"
                               "class A::F\n  include A::B::C\n  def inherited; hit; end\nend\n")
                "main.cr" (str "require \"./lib\"\nrequire \"./near\"\nalias D = A::B\n"
                               "def go; A::B::C.hit; end\ndef aliased; D::C.hit; end\n"
                               "def global; ::A::B::C.hit; end\n"
                               "puts go, aliased, global, A::E.sibling, A::F.new.inherited\n")}
    (fn [root]
      (oracle root "main.cr" "3\n3\n3\n3\n3\n")
      (let [answer (index/index-module root {})]
        (doseq [from ["main/go" "main/aliased" "main/global" "near/A::E.sibling" "near/A::F#inherited"]]
          (is (= #{"lib/A::B::C#hit"} (set (keys (edges answer from :calls)))) from))
        (is (= {"lib/A::B::C" (index/confidence :qualified-constant)} (edges answer "main/go" :usage)))
        (is (= {"lib/A::B::C" (index/confidence :include)} (edges answer "near/A::F" :inherits)))
        (is (empty? (dangling answer)))
        (is (not-any? #{"A" "A::B"} (map :name (:nodes answer)))))
      (is (= #{["lib.cr" 1] ["main.cr" 4] ["main.cr" 5] ["main.cr" 6] ["near.cr" 2] ["near.cr" 5]}
             (into #{} (map (juxt :file :line)) (:sites (refs/refs root "lib/A::B::C" {}))))))))

(deftest undeclared-prefixes-rank-after-inherited-names
  (with-source {"main.cr" (str "module B; def self.who; :outer; end; end\n"
                               "module A\n  module B::C; def self.who; :inner; end; end\n"
                               "  def self.probe; B::C.who; end\nend\n"
                               "class Base\n  module Inner; def self.who; :base; end; end\nend\n"
                               "class Child < Base\n  def self.probe; Inner.who; end\n"
                               "  module Inner::Leaf; end\nend\n"
                               "puts A.probe, Child.probe\n")}
    (fn [root]
      (oracle root "main.cr" "inner\nbase\n")
      (let [answer (index/index-module root {})]
        (is (= #{"main/A::B::C.who"} (set (keys (edges answer "main/A.probe" :calls)))))
        (is (= #{"main/Base::Inner.who"} (set (keys (edges answer "main/Child.probe" :calls)))))
        (is (empty? (dangling answer)))))))

(deftest undeclared-prefixes-are-derived-once
  (let [row (fn [path] {:path path :type? true :exported true})
        catalog (scope/with-namespaces {:constants {["A" "B" "C"] [(row ["A" "B" "C"])] ["A"] [(row ["A"])]}})]
    (is (= #{["A" "B"]} (set (keys (:namespaces catalog)))))
    (is (= catalog (scope/with-namespaces catalog)))
    (is (= [["A"] ["A" "B"] ["A" "B" "C"]]
           (mapv #(:path (first (:rows %)))
                 (scope/resolve-path catalog {:scopes []} {:t :path :names ["A" "B" "C"]}))))))

(deftest macros-in-undeclared-namespaces-shadow-stock-accessors
  (let [source (str "module A::B\n  macro getter(name)\n    def {{name.id}}; 5; end\n  end\nend\n\n"
                    "class C\n  include A::B\n  getter x\nend\n\nputs C.new.x\n")]
    (with-source {"main.cr" source}
      (fn [root]
        (oracle root "main.cr" "5\n")
        (is (not-any? #{"main/C#x"} (map :id (:nodes (index/index-module root {})))))
        (is (not-any? #{"x"} (map :name (:decls (parse/parse source)))))))))

(deftest every-declaration-has-its-own-address
  (with-source {"main.cr" (str "class A\n  getter author = \"a\"\n  def self.author; \"b\"; end\n"
                               "  def json(x : Int32); 1; end\n  def json(x : String); 2; end\n"
                               "  def /(other); 3; end\n  LIMIT = 4\nend\n"
                               "class B\n  getter author = \"c\"\n  LIMIT = 5\nend\n"
                               "def author; \"d\"; end\n"
                               "puts A.new.author, A.author, B.new.author, author()\n")
                "deep/other.cr" "class A\n  def author; 6; end\nend\nenum Kind; Up; end\n"
                "spec/a_spec.cr" "describe \"a/b\" do\n  it \"works\" { }\nend\n"}
    (fn [root]
      (oracle root "main.cr" "a\nb\nc\nd\n")
      (let [nodes (:nodes (index/index-module root {}))
            names (set (map :name nodes))]
        (is (every? #(= (:id %) (str (:module %) "/" (:name %))) nodes))
        (is (apply distinct? (map (juxt :module :name) nodes)))
        (is (every? names ["A" "A#author" "A.author" "B#author" "author" "A#json" "A#json~2" "A#/"
                           "A::LIMIT" "B::LIMIT" "Kind::Up"]))
        (testing "an address is a reference ID, and a reference names the written token"
          (doseq [[address written] [["main/A#author" "author"] ["main/A.author" "author"]
                                     ["main/A#json~2" "json"] ["main/B::LIMIT" "LIMIT"]
                                     ["deep.other/Kind::Up" "Up"]]]
            (let [answer (refs/refs root address {})]
              (is (= written (:name answer)) address)
              (is (= [written] (distinct (map :text (:sites answer)))) address))))))))

(deftest constants-bind-inside-one-program
  (let [files {"spec/helper.cr" "LOGGER = \"spec\"\n"
               "spec/helped_spec.cr" "require \"./helper\"\ndef spec_use; LOGGER; end\nputs spec_use\n"
               "src/app.cr" "require \"./part\"\nLOGGER = \"src\"\nputs part\n"
               "src/part.cr" "def part; LOGGER; end\n"}]
    (with-source files
      (fn [root]
        (oracle root "src/app.cr" "src\n")
        (oracle root "spec/helped_spec.cr" "spec\n")
        (let [answer (index/index-module root {})
              certain (index/confidence :lexical-constant)]
          (is (= {"src.app/LOGGER" certain} (edges answer "src.part/part" :usage)))
          (is (= {"spec.helper/LOGGER" certain} (edges answer "spec.helped_spec/spec_use" :usage)))
          (is (= {"src/part.cr" certain "spec/helped_spec.cr" (index/confidence :unconnected-files)}
                 (into {} (comp (filter #(= :use (:kind %))) (map (juxt :file :confidence)))
                       (:sites (refs/refs root "src.app/LOGGER" {}))))))))
    (testing "a file two programs load has both as candidates, and the index names the application's"
      (with-source (assoc files "spec/helper.cr" "require \"../src/part\"\nLOGGER = \"spec\"\n")
        (fn [root]
          (oracle root "spec/helped_spec.cr" "spec\n")
          (is (= {"src.app/LOGGER" (index/confidence :overload)}
                 (edges (index/index-module root {}) "src.part/part" :usage))))))))

(deftest types-prefer-the-application-opening
  (with-source {"spec/reopen.cr" "require \"../src/app\"\nclass App; def extra; 2; end; end\n"
                "src/app.cr" "class App; end\ndef build; App.new; end\n"
                "src/other.cr" "class Other; end\n"
                "spec/mock.cr" "class Other; end\ndef mocked; Other; end\n"}
    (fn [root]
      (let [answer (index/index-module root {})]
        (is (= #{"src.app/App"} (set (keys (edges answer "src.app/build" :usage)))))
        (is (= #{"spec.mock/Other"} (set (keys (edges answer "spec.mock/mocked" :usage)))))))))
