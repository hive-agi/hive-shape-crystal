;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.imports
  "AST-addressed edits to the immediate program's require expressions."
  (:require [clojure.string :as str]
            [hive-shape.lang.schema :as schema]
            [hive-shape-crystal.calc.lines :as lines]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]))

(defn- imports
  "Immediate require nodes in source order; never descend into macro branches."
  [ast]
  (filterv #(= :require (:t %)) (lines/top-level ast)))

(defn- removal-range
  "Range for one require, preserving adjacent statements and comments."
  [source rows {:keys [span]}]
  (when-let [[a b] (lines/span-range rows span)]
    (let [[line _ end-line] span
          from (:start (get rows (dec line)))
          {:keys [end after]} (get rows (dec end-line))
          before (subs source from a)
          following (subs source b end)
          separator (re-find #"^[ \t]*;[ \t]*" following)
          previous (re-find #";[ \t]*$" before)]
      (cond
        separator [a (+ b (count separator))]
        previous [(- a (count previous)) b]
        (and (str/blank? before) (str/blank? following)) [from after]
        (and (str/blank? before) (str/starts-with? (str/triml following) "#"))
        [a (+ b (count (re-find #"^[ \t]*" following)))]))))

(defn- remove-imports
  "Remove matching requires, resolving remaining spans afresh after each edit."
  [source ast remove-paths provider]
  (loop [s source root ast]
    (if-let [node (last (filter #(contains? remove-paths (:string %)) (imports root)))]
      (if-let [range (removal-range s (lines/line-table s) node)]
        (let [new-source (lines/splice s range "")
              parsed (port/ast-of provider new-source)]
          (if (:error parsed) parsed (recur new-source (:ok parsed))))
        {:error :incomplete-import-span :reason "A require has no safely editable source range"})
      {:source s :ast root})))

(defn- quote-path
  "Encode a path into a Crystal string literal, without interpolation."
  [path]
  (str "\""
       (apply str (map (fn [c]
                        (case c
                          \\ "\\\\"
                          \" "\\\""
                          \# "\\#"
                          (if (Character/isISOControl ^char c)
                            (format "\\u%04x" (int c)) c)))
                      path))
       "\""))

(defn- header-end
  "Offset immediately after the leading comment block, or at source start."
  [source rows]
  (let [initial (drop-while (fn [{:keys [start end]}] (str/blank? (subs source start end))) rows)]
    (or (:after (last (take-while (fn [{:keys [start end]}]
                                    (str/starts-with? (str/triml (subs source start end)) "#")) initial)))
        0)))

(defn- insert-imports
  "Splice new requires after the last surviving import, or after the header."
  [source ast paths]
  (let [rows (lines/line-table source)
        statements (map #(str "require " (quote-path %)) paths)
        newline (if (re-find #"^[^\n]*\r\n" source) "\r\n" "\n")
        node (peek (imports ast))
        insert-lines (fn [at]
                       (lines/splice source [at at]
                                     (str (when (and (pos? at) (not= \newline (nth source (dec at)))) newline)
                                          (str/join newline statements) newline)))]
    (if node
      (if-let [[_ b] (lines/span-range rows (:span node))]
        (let [{:keys [end after]} (get rows (dec (nth (:span node) 2)))
              suffix (str/triml (subs source b end))]
          (if (str/starts-with? suffix ";")
            {:ok (lines/splice source [b b] (str "; " (str/join "; " statements)))}
            {:ok (insert-lines after)}))
        {:error :incomplete-import-span :reason "The last require has no complete source span"})
      {:ok (insert-lines (header-end source rows))})))

(defn- add-imports
  "Add absent paths once and verify the resulting require nodes match exactly."
  [{:keys [source ast]} requested provider]
  (let [present (into #{} (map :string) (imports ast))
        paths (distinct (remove present requested))]
    (if-not (seq paths)
      {:ok source}
      (let [result (insert-imports source ast paths)]
        (if (:error result)
          result
          (let [check (port/ast-of provider (:ok result))
                read-paths (mapv :string (imports (:ok check)))]
            (cond
              (:error check) check
              (not= read-paths (into (mapv :string (imports ast)) paths))
              {:error :invalid-import-path :reason "New paths did not round-trip as exact requires"}
              :else result)))))))

(defn edit-imports
  "Remove then add top-level require paths. Empty or ineffective ops are identity.
   Paths are matched literally; macro-local requires and header comments stay.
   Return {:ok source} or a named refusal. :port is injectable."
  ([source ops] (edit-imports source ops {}))
  ([source ops {:keys [port] :or {port crystalast/default-port}}]
   (cond
     (not (schema/valid-import-ops? ops))
     {:error :invalid-import-ops :reason "Expected optional :add/:remove sequences of nonblank paths"}
     (not (string? source))
     {:error :crystal/source :reason "Crystal source must be a string"}
     (not (or (seq (:add ops)) (seq (:remove ops)))) {:ok source}
     :else
     (let [parsed (port/ast-of port source)]
       (if (:error parsed)
         parsed
         (let [remaining (remove-imports source (:ok parsed) (set (:remove ops)) port)]
           (if (:error remaining) remaining (add-imports remaining (:add ops) port))))))))
