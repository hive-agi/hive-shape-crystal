;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.edit-corpus
  "Measure declaration edits in a read-only Crystal source corpus."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-crystal.edit :as edit]
            [hive-shape-crystal.parse :as parse])
  (:import (java.io File)))

(defn- record-outcome
  "Count a verdict and retain a representative location for every verdict."
  [totals op verdict where]
  (-> totals
      (update-in [op verdict] (fnil inc 0))
      (update-in [:examples op verdict] #(or % where))))

(defn- measure-decl
  "Measure replace identity and deletion followed by verification."
  [totals source path {:keys [name line src]}]
  (let [where {:file path :line line :name name}
        replacement (edit/replace-decl source line src)
        deletion (edit/delete-decl source line)
        checked (when (:ok deletion) (edit/verify (:source deletion)))]
    (-> totals
        (update :declarations inc)
        (record-outcome :replace (or (:error replacement)
                                     (if (= source (:source replacement)) :identity :changed)) where)
        (record-outcome :delete (or (:error deletion) (:error checked) :verified) where))))

(defn- measure-file
  "Measure each named declaration in a formatter-clean file."
  [^File root totals ^File file]
  (let [path (str (.relativize (.toPath root) (.toPath file)))
        source (slurp file :encoding "UTF-8")
        checked (edit/verify source)]
    (if (:error checked)
      (record-outcome totals :unclean (:error checked) {:file path})
      (let [parsed (parse/parse source)
            totals (update totals :clean-files inc)]
        (if (:error parsed)
          (record-outcome totals :parse (:error parsed) {:file path})
          (reduce (fn [acc decl] (measure-decl acc source path decl))
                  totals (filter :name (:decls parsed))))))))

(defn measure
  "Scan every .cr file below root. Return counts and examples by verdict; never write files."
  [root]
  (let [dir (io/file root)
        started (System/nanoTime)]
    (if-not (.isDirectory dir)
      {:error :crystal/corpus :reason "Expected a corpus directory"}
      (let [files (sort (filter #(and (.isFile ^File %) (str/ends-with? (.getName ^File %) ".cr"))
                                (file-seq dir)))
            counts (reduce (partial measure-file dir)
                           {:files (count files) :clean-files 0 :declarations 0
                            :unclean {} :parse {} :replace {} :delete {} :examples {}}
                           files)]
        (assoc counts :elapsed-ms (quot (- (System/nanoTime) started) 1000000))))))
