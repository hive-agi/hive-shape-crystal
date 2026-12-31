;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.calc-index-test
  (:require [clojure.test :refer [deftest is testing]]
            [hive-shape-crystal.calc.ids :as ids]
            [hive-shape-crystal.calc.scope :as scope]))

(deftest file-collision-and-source-ordered-ids
  (is (= {"a/b.cr" "a.b", "a.b.cr" "a%2Eb~2", "a%2Eb.cr" "a%2Eb"}
         (ids/file-modules ["a.b.cr" "a/b.cr" "a%2Eb.cr"])))
  (is (= ["a/A" "a/A~2" "a/A#run" "a/A#run~2" "a/A~3"]
         (mapv :id (ids/assign (mapv #(hash-map :module "a" :qualified-name %)
                                     ["A" "A" "A#run" "A#run" "A"]))))))

(deftest lookup-through-ancestors-and-written-scopes
  (let [outer {:path ["A" "Token"] :type? true :exported true}
        top {:path ["Token"] :type? true :exported true}
        inherited {:path ["Base" "Token"] :type? true :exported true}
        catalog {:constants {(:path outer) [outer] (:path top) [top] (:path inherited) [inherited]}
                 :parents {[ ["A" "B"] :instance] [[["Base"] :instance]]}}
        token {:t :path :names ["Token"]}]
    (is (= [inherited] (:rows (scope/resolved-path catalog {:scopes [["A"] ["A" "B"]]} token))))
    (is (= [outer] (:rows (scope/resolved-path (dissoc catalog :parents) {:owner ["A" "B"]} token))))
    (is (= [inherited] (:rows (scope/resolved-path catalog {:scopes [["A" "B"]]} token))))
    (is (= [top] (:rows (scope/resolved-path catalog {:scopes [["A" "B"]]} (assoc token :global true)))))
    (is (nil? (scope/resolved-path catalog {:scopes [["A" "B"]] :type-vars #{"Token"}} token)))))

(deftest first-segment-shadows-the-whole-qualified-path
  (let [catalog {:constants {["A" "B"] [{:path ["A" "B"] :type? true :exported true}]
                             ["B"] [{:path ["B"] :type? true :exported true}]
                             ["B" "C"] [{:path ["B" "C"] :type? true :exported true}]}}
        context {:scopes [["A"]]}
        path {:t :path :names ["B" "C"]}]
    (is (= 1 (count (scope/resolve-path catalog context path))))
    (is (nil? (scope/resolved-path catalog context path)))))

(deftest narrow-overloads-by-call-shape
  (let [shape (scope/method-shape {:args [{:name "first"}
                                          {:name "last" :external-name "end" :default-value {:t :nil-literal}}]})]
    (is (scope/compatible-arity? shape {:args [{:t :var}]}))
    (is (scope/compatible-arity? shape {:named-args [{:name "first"} {:name "end"}]}))
    (is (not (scope/compatible-arity? shape {:named-args [{:name "last"}]})))
    (is (not (scope/compatible-arity? shape {:args [{:t :var} {:t :var} {:t :var}]})))))

(deftest distinguish-anonymous-and-named-splats-and-blocks
  (let [params [{:name "a"} {:name ""} {:name "k" :default-value {:t :nil-literal}}]
        keyword-only (scope/method-shape {:args params :splat-index 1})
        rest (scope/method-shape {:args (assoc-in params [1 :name] "extra") :splat-index 1})
        block (scope/method-shape {:args [{:name "a"}] :block-arg {:t :arg :name ""}})]
    (is (scope/compatible-arity? keyword-only {:args [1] :named-args [{:name "k"}]}))
    (is (not (scope/compatible-arity? keyword-only {:args [1 2]})))
    (is (scope/compatible-arity? rest {:args [1 2]}))
    (is (not (scope/compatible-arity? block {:args [1]})))
    (is (scope/compatible-arity? block {:args [1] :block {:t :block}}))))
