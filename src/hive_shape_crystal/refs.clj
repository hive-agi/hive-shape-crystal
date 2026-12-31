;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.refs
  "Find exact rename sites and disclose indirect references to Crystal declarations."
  (:require [hive-shape-crystal.calc.occurrences :as occurrences]
            [hive-shape-crystal.index :as index]))

(defn- source-site
  "Return a single-line, end-exclusive reference site with its actual text."
  [lines file [line col end-col] kind confidence]
  (let [text-line (when line (get (lines file) (dec line)))]
    (when (and text-line col end-col (<= 1 col (dec end-col) (count text-line)))
      {:file file :line line :col col :end-col end-col :kind kind
       :text (subs text-line (dec col) (dec end-col)) :confidence confidence})))

(defn- distinct-sites
  "Coalesce repeated evidence for one coordinate, keeping the stronger score."
  [sites]
  (->> sites
       (group-by (juxt :file :line :col :end-col :kind))
       vals
       (map #(apply max-key :confidence %))
       (sort-by (juxt :file :line :col :end-col :kind))
       vec))

(defn- use-sites
  "Split exact rename sites from source forms that cannot be renamed by a splice."
  [{:keys [file-lines] :as data} ids name openings]
  (let [{:keys [uses attributed]} (index/reference-evidence data ids name)]
    (reduce (fn [out {:keys [file node site confidence rule indirect? line]}]
              (let [use (source-site file-lines file site :use confidence)
                    opening? (contains? openings [file site])]
                (if (and use (not indirect?) (= name (:text use)))
                  (if opening? out (update out :sites conj use))
                  (update out :indirect-sites conj
                          (assoc (or use {:file file :line line :kind :use :confidence confidence})
                                 :rule rule :syntax (:name node))))))
            {:sites [] :indirect-sites [] :attributed attributed} uses)))

(defn- opening-site
  "Answer an exact name token for an opening; the requested ID gets :def."
  [lines name id row]
  (let [[line col] (:name-site row)
        site (when (and line col)
               (source-site lines (:file row) [line col (+ col (count name))]
                            (if (= id (:id row)) :def :use) (index/confidence :definition)))]
    (when (= name (:text site)) site)))

(defn- uncovered
  "Disclose written and generated names not accounted for by exact sites."
  [{:keys [rows file-lines file-asts]} name spellings exact indirect attributed]
  (let [site-key (juxt :file (juxt :line :col :end-col))
        definitions (into #{} (comp (filter #(and (not= :spec (:kind %)) (= name (index/rename-name %))))
                                    (keep #(opening-site file-lines name (:id %) %))
                                    (map site-key)) rows)
        covered (into (into attributed definitions) (map site-key) (concat exact indirect))
        findings (fn [file ast]
                   (let [lines (file-lines file)]
                     (concat (occurrences/written-occurrences name lines ast)
                             (mapcat (fn [{spelling :name :keys [rule kinds]}]
                                       (sequence (comp (filter #(kinds (:syntax %))) (map #(assoc % :rule rule)))
                                                 (occurrences/written-occurrences spelling lines ast))) spellings))))]
    (->> file-asts
         (mapcat (fn [[file ast]]
                   (keep (fn [{:keys [site rule syntax]}]
                           (when-not (contains? covered [file site])
                             (when-let [r (source-site file-lines file site :use (index/confidence rule))]
                               (assoc r :rule rule :syntax syntax))))
                         (findings file ast))))
         (group-by site-key)
         vals
         (map #(first (sort-by (juxt (comp #{:unattributed} :rule) :syntax) %))))))

(defn refs
  "Find one :def for the requested ID and its uses; other type openings are
   exact :use sites. Setter and accessor sites use the written stem.
   Indirect and unattributed uses are disclosed, never spliced. The list of
   indirect sites is capped at 200; :errors still counts all of them. Names
   a macro constructs by interpolation are not recoverable from source. Whole-name
   matches in literal macro chunks are disclosed even in strings and comments;
   interpolation boundaries make the chunks unsuitable for independent lexing."
  [root id opts]
  (let [{:keys [rows file-lines errors] :as data} (index/analysis-data root opts)]
    (if (:error data)
      data
      (if-let [row (some #(when (= id (:id %)) %) rows)]
        (let [name (index/rename-name row)
              openings (index/type-openings data row)
              definitions (keep #(opening-site file-lines name id %) openings)
              definition (some #(when (= :def (:kind %)) %) definitions)]
          (if definition
            (let [keys (into #{} (map (juxt :file (juxt :line :col :end-col))) definitions)
                  ids (into #{} (map :id) openings)
                  {:keys [sites indirect-sites attributed]} (use-sites data ids name keys)
                  exact (into [definition] (distinct-sites (concat (remove #{definition} definitions) sites)))
                  indirect (->> (uncovered data name (index/generated-spellings row) exact indirect-sites attributed)
                                (concat indirect-sites) distinct
                                (sort-by (juxt :file :line :col :end-col :rule)) vec)
                  total (count indirect)
                  errors (into errors (index/related-methods data row))]
              (cond-> {:root (str root) :id id :name name :sites exact
                       :errors (cond-> errors
                                 (< (count definitions) (count openings))
                                 (conj "Cannot locate every opening of this type")
                                 (pos? total)
                                 (conj (str total " indirect reference(s) cannot be renamed by an exact splice"
                                            (when (> total 200) " (first 200 shown)"))))}
                (pos? total) (assoc :indirect-sites (subvec indirect 0 (min total 200)))))
            {:error :crystal/reference-site :reason (str "No exact definition name token for " id) :id id}))
        {:error :crystal/unknown-id :reason (str "Unknown Crystal declaration ID: " id) :id id}))))
