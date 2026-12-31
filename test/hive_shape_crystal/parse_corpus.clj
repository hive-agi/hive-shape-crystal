;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.parse-corpus
  "Measure the parser over an explicit directory of Crystal sources."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.render :as render]
            [hive-shape-crystal.schema :as schema])
  (:import (java.io File)
           (java.nio.file Files)))

(defn- top-level
  "Return the parser's immediate top-level expressions, excluding an empty Nop."
  [root]
  (cond
    (= :nop (:t root)) []
    (and (= :expressions (:t root)) (= :none (:keyword root))) (:expressions root)
    :else [root]))

(defn- binary-leaves
  "Count non-Unicode Crystal strings carried as hexadecimal bytes."
  [node]
  (->> (tree-seq coll? #(if (map? %) (vals %) (seq %)) node)
       (filter #(and (map? %) (:bytes %)))
       count))

(defn- inspect-file
  "Compare original bytes, AST coverage and declaration validation for one result."
  [totals row]
  (if (:error row)
    (update totals :refusals conj (select-keys row [:file :error :reason :line :col]))
    (let [path (.toPath (io/file (:file row)))
          output (render/render-file row)
          decls (:decls row)
          entries (filter #(nil? (:container %)) decls)
          mapped (frequencies (mapcat (fn [{:keys [annotations node]}] (conj (vec annotations) node)) entries))
          missing (reduce-kv (fn [n node count] (+ n (max 0 (- count (get mapped node 0)))))
                             0 (frequencies (top-level (:ast row))))
          binary-count (binary-leaves (:ast row))
          valid? (and (schema/node? (:ast row)) (every? schema/node? decls))
          round-trip? (and (string? output)
                           (java.util.Arrays/equals (Files/readAllBytes path) (.getBytes ^String output "UTF-8")))]
      (cond-> (-> totals
                  (update :parsed inc)
                  (update :round-trips + (if round-trip? 1 0))
                  (update :declarations + (count (filter :name decls)))
                  (update :entries + (count decls))
                  (update :missing-top-entries + missing)
                  (update :top-entries-without-range + (count (remove :src entries)))
                  (update :binary-string-count + binary-count))
        (pos? binary-count) (update :binary-string-files conj (:file row))
        (not valid?) (update :schema-rejections conj (:file row))
        (not round-trip?) (update :round-trip-failures conj (:file row))))))

(defn measure
  "Measure every .cr path below root; return exact round-trip counts and every refusal."
  [root]
  (let [dir (io/file root)
        start (System/nanoTime)]
    (if-not (.isDirectory dir)
      {:error :crystal/corpus :reason (str "Not a corpus directory: " root)}
      (let [paths (->> (file-seq dir)
                       (filter #(and (.isFile ^File %) (str/ends-with? (.getName ^File %) ".cr")))
                       (map str) sort vec)
            totals (reduce (fn [acc batch]
                             (let [rows (parse/parse-files batch)]
                               (if (:error rows)
                                 (update acc :refusals into (map #(assoc rows :file %) batch))
                                 (reduce inspect-file acc rows))))
                           {:parsed 0 :round-trips 0 :declarations 0 :entries 0
                            :missing-top-entries 0 :top-entries-without-range 0
                            :binary-string-count 0 :binary-string-files []
                            :refusals [] :schema-rejections [] :round-trip-failures []}
                           (partition-all 16 paths))]
        (assoc totals :files (count paths) :elapsed-ms (quot (- (System/nanoTime) start) 1000000))))))
