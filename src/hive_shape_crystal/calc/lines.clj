;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.calc.lines
  "Pure line and UTF-16 offset calculations for Crystal source."
  (:require [clojure.string :as str]))

(defn line-table
  "Index each physical LF-delimited line, excluding a phantom line at EOF.
   All offsets are UTF-16. :end excludes the terminator; :after includes it."
  [^String source]
  (let [n (count source)]
    (loop [start 0 rows []]
      (if (= start n)
        rows
        (let [lf (.indexOf source (int \newline) (int start))
              after (if (neg? lf) n (inc lf))
              end (if (neg? lf) n lf)
              end (if (and (pos? (- end start)) (= \return (.charAt source (dec end))))
                    (dec end) end)]
          (recur after (conj rows {:start start :end end :after after})))))))

(defn line-at
  "Physical line text without its terminator; nil for a missing line."
  [source rows line]
  (when-let [{:keys [start end]} (when (and (pos-int? line) (<= line (count rows)))
                                 (get rows (dec line)))]
    (subs source start end)))

(defn offset
  "Translate a 1-based [line col] into a UTF-16 offset; nil out of bounds."
  [rows line col]
  (when-let [{:keys [start end]} (when (and (pos-int? line) (<= line (count rows)))
                                 (get rows (dec line)))]
    (when (and (pos-int? col) (<= col (inc (- end start))))
      (+ start (dec col)))))

(defn span-range
  "Half-open source offsets of a complete AST span, or nil if unavailable."
  [rows [line col end-line end-col]]
  (let [a (offset rows line col) b (offset rows end-line end-col)]
    (when (and a b (< a b)) [a b])))

(defn whole-lines
  "Half-open boundaries of inclusive lines, including their terminators."
  [rows start-line end-line]
  [(:start (get rows (dec start-line))) (:after (get rows (dec end-line)))])

(defn splice
  "Replace the half-open range [a b] with text, preserving both flanks."
  [source [a b] text]
  (str (subs source 0 a) text (subs source b)))

(defn local-output?
  "True when output still has both unchanged flanks of the original range."
  [source [a b] output]
  (let [tail (subs source b)]
    (and (<= (+ a (count tail)) (count output))
         (str/starts-with? output (subs source 0 a))
         (str/ends-with? output tail))))

(defn with-newline
  "Add a final LF if nonempty text has none."
  [text]
  (if (or (empty? text) (str/ends-with? text "\n")) text (str text "\n")))

(defn top-level
  "Immediate program expressions only; a macro branch is never descended."
  [ast]
  (case (:t ast)
    :expressions (if (= :none (:keyword ast)) (:expressions ast) [ast])
    (:nop nil) []
    [ast]))

(defn directive?
  "Whether a comment is a shebang or a file-header magic comment."
  [text]
  (boolean (and text
                (re-find #"^\s*#(?:!|\s*(?:-\*-|vim:|(?:en)?coding\s*[:=]))" text))))
