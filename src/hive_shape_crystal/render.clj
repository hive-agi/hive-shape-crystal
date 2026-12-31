;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.render
  "Render Crystal syntax data and splice changed declarations into exact source."
  (:require [clojure.string :as str]
            [hive-shape-crystal.parse.crystalast :as crystalast]))

(defn- render-data
  "Ask the compiler's syntax printer to reconstruct and print one AST."
  [node]
  (let [answer (crystalast/render-of crystalast/default-port node)]
    (if (:error answer) answer (:ok answer))))

(defn- render-declaration
  "Print an AST and its annotations, or pass through the first printer refusal."
  [node annotations]
  (let [texts (mapv render-data (conj (vec annotations) node))]
    (or (first (filter map? texts)) (str/join "\n" texts))))

(defn render
  "Return exact :src when supplied, otherwise print a raw AST or declaration via Crystal's AST printer.
   Unsupported AST data returns a refusal with a reason."
  [value]
  (cond
    (string? (:src value)) (:src value)
    (:node value) (render-declaration (:node value) (:annotations value))
    (:t value) (render-data value)
    :else {:error :crystal/render :reason "Expected a Crystal declaration or AST node"}))

(defn- piece-text
  "Join the original source pieces in [start,end)."
  [pieces start end]
  (str/join (subvec pieces start end)))

(defn- printable-slot
  "Remove leading doc attached to a slot; the original comment is outside its range."
  [node]
  (cond-> (dissoc node :doc)
    (= :visibility-modifier (:t node)) (update :exp printable-slot)))

(defn- prepare-edit
  "Compare a declaration to its original slot and prepare a replacement, if any."
  [pieces {:keys [bounds name node annotations] :as slot} declaration]
  (let [edited (:src declaration)
        changed-node? (or (not= node (:node declaration))
                          (not= (seq annotations) (seq (:annotations declaration))))]
    (if-not bounds
      (when (or changed-node? (string? edited))
        {:error :crystal/layout :reason (str "No source range for " (or name "unnamed expression"))})
      (let [[a b] bounds
            original (piece-text pieces a b)
            text (cond
                   (and (string? edited) (not= original edited)) edited
                   changed-node? (render-declaration (printable-slot (:node declaration))
                                                     (mapv printable-slot (:annotations declaration)))
                   :else original)]
        (cond
          (map? text) text
          (not= original text) (assoc slot :replacement text))))))

(defn- overlap
  "Find two changed ranges, or a changed range crossing a non-relative slot."
  [slots edits]
  (let [changed (set (map :bounds edits))]
    (some (fn [{[a b] :bounds :as edit}]
            (some (fn [{[c d] :bounds :as slot}]
                    (when (and (not= (dissoc edit :replacement) slot) c d (< a d) (< c b)
                               (or (contains? changed (:bounds slot))
                                   (and (not (some #{(:bounds edit)} (:ancestors slot)))
                                        (not (some #{(:bounds slot)} (:ancestors edit))))))
                      [edit slot]))
                  slots))
          edits)))

(defn- splice
  "Apply disjoint replacements to the original source pieces."
  [pieces edits]
  (let [[cursor chunks]
        (reduce (fn [[cursor chunks] {:keys [bounds replacement]}]
                  (let [[a b] bounds]
                    [b (conj chunks (piece-text pieces cursor a) replacement)]))
                [0 []] edits)]
    (str/join (conj chunks (piece-text pieces cursor (count pieces))))))

(defn render-file
  "Render a parsed file, preserving comments, whitespace and line endings outside the changed slots.
   Replace a declaration's :src for exact text, or change its :node to print it from data.
   A member-only edit or an enclosing-only edit applies independently. Changing both
   overlapping entries is refused by name; neither wins. A slot crossing an unrelated
   declaration (e.g. a same-line heredoc) cannot be edited. Keep declaration slots in
   their original order; this entry replaces slots rather than inserting or deleting them."
  [{:keys [decls layout] :as file}]
  (let [{:keys [pieces slots]} layout]
    (cond
      (:error file) file
      (not (and (vector? pieces) (vector? slots) (= (count slots) (count decls))))
      {:error :crystal/layout :reason "Rendering a file requires its original declaration slots"}
      :else
      (let [changes (keep identity (map (partial prepare-edit pieces) slots decls))]
        (or (first (filter :error changes))
            (let [edits (sort-by :bounds changes)]
              (if-let [[left right] (overlap slots edits)]
                (let [names (mapv #(or (:name %) (get-in % [:node :name]) "<unnamed expression>") [left right])]
                  {:error :crystal/overlap :declarations names
                   :reason (str "Overlapping Crystal declaration edits: " (str/join " and " names))})
                (splice pieces edits))))))))
