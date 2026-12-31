;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.tck-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-shape-crystal.descriptor :refer [descriptor]]
            [hive-shape.lang.tck :as tck]))

(defn- named-declaration
  "Find the one declaration with this name in the parsed fixture."
  [parsed name]
  (let [[decl :as matches] (filter #(= name (:name %)) (:decls parsed))]
    (when-not (= 1 (count matches))
      (throw (ex-info "Expected exactly one fixture declaration" {:name name :found (count matches)})))
    decl))

(defn- fixture
  "Build the conformance inputs using the golden project's actual declarations."
  []
  (let [root "test/golden/crmod"
        source (slurp (io/file root "src/crmod.cr") :encoding "UTF-8")
        parse (requiring-resolve (:parse descriptor))
        parsed (parse source)
        _ (when (:error parsed) (throw (ex-info "Crystal parser refused the golden fixture" parsed)))
        provable (named-declaration parsed "evidence_identity")
        unprovable (named-declaration parsed "evidence_untyped")]
    {:source source
     :decl-line (or (:line provable) (:line (meta provable)))
     :new-text "def fixture_replacement(n : UInt8) : UInt8\n  n\nend"
     :absent-import "./crmod/not-present"
     :root root
     :ref-id "src.crmod/Crmod::Math.twice"
     :provable-decl provable
     :unprovable-decl unprovable}))

(deftest crystal-conforms-without-skipping-laws
  (let [report (tck/conform descriptor (fixture))
        explanation (str/join "\n" (tck/explain report))]
    (is (:ok report) explanation)
    (is (= [] (:skips report)) explanation)))
