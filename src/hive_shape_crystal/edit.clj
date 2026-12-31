;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.edit
  "Line-addressed declaration edits and verification via the Crystal compiler."
  (:require [clojure.string :as str]
            [hive-shape-crystal.calc.lines :as lines]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.render :as render]
            [hive-shape-crystal.check :as check]))

(defn- formatted
  "Ask the formatter and distinguish a non-fixpoint from a compiler refusal."
  [source provider]
  (let [answer (port/format-of provider source)]
    (cond
      (:error answer) answer
      (= source (:ok answer)) answer
      :else {:error :not-formatted :reason "Source differs from Crystal's formatter output"
             :formatted (:ok answer)})))

(defn verify
  "Return {:ok source} if Crystal parses it and its formatter leaves it unchanged.
   On a format difference return :not-formatted and :formatted. :port is injectable."
  ([source] (verify source {}))
  ([source {:keys [port] :or {port crystalast/default-port}}]
   (if-not (string? source)
     {:error :crystal/source :reason "Crystal source must be a string"}
     (let [parsed (port/ast-of port source)]
       (if (:error parsed) parsed (formatted source port))))))

(defn- coordinates
  "Return declaration span offsets including attached annotations and delayed heredocs."
  [rows {:keys [node annotations]}]
  (let [[line col] (:span (or (first annotations) node))
        [end-line end-col] (parse/node-end node)]
    (lines/span-range rows [line col end-line end-col])))

(defn- trailing-comment?
  "Whether a line suffix is whitespace or one Crystal line comment."
  [s]
  (boolean (re-matches #"[ \t]*(?:#.*)?" s)))

(defn- shares-statement-line?
  "Find another statement starting within the declaration's physical line range.
   A direct heredoc's AST end may already cover the body and hide header code."
  [ast {:keys [node annotations line end-line]}]
  (let [owned (conj (vec annotations) node)]
    (boolean
     (some (fn [{:keys [t keyword expressions]}]
             (when (and (= :expressions t) (= :none keyword)
                        (some #(identical? node %) expressions))
               (some (fn [{[start] :span :as sibling}]
                       (and start (<= line start end-line)
                            (not-any? #(identical? sibling %) owned)))
                     expressions)))
           (tree-seq coll? #(if (map? %) (vals %) (seq %)) ast)))))

(defn- owns-boundaries?
  "Check the declaration's physical lines for unrelated code, including on a
   delayed heredoc header whose syntax span can end at the final delimiter."
  [source rows ast {:keys [node line end-line] :as decl} [a b]]
  (let [[_ _ lexical-line lexical-col] (:span node)
        start (:start (get rows (dec line)))
        end (:end (get rows (dec end-line)))
        lexical-end (when (and lexical-line (< lexical-line end-line))
                      (lines/offset rows lexical-line lexical-col))]
    (and (str/blank? (subs source start a))
         (trailing-comment? (subs source b end))
         (or (nil? lexical-end)
             (trailing-comment? (subs source lexical-end (:end (get rows (dec lexical-line))))))
         (not (shares-statement-line? ast decl)))))

(defn- address
  "Resolve a physical line to one named declaration owning its boundary lines."
  [source rows {:keys [ast decls]} line]
  (let [text (lines/line-at source rows line)
        matches (filter #(and (:name %) (= line (:line %))) decls)]
    (cond
      (nil? text)
      {:error :invalid-address :reason "Declaration line is outside the source" :line line}

      (str/starts-with? (str/triml text) "#")
      {:error :comment-line :reason "This line is a comment, not a declaration start" :line line}

      (next matches)
      {:error :ambiguous-declaration :reason "More than one declaration starts on this line" :line line}

      :else
      (if-let [decl (first matches)]
        (if-let [span (coordinates rows decl)]
          (if (owns-boundaries? source rows ast decl span)
            {:decl decl :range (lines/whole-lines rows line (:end-line decl))}
            {:error :shared-declaration-line :reason "The declaration shares a boundary line with other code"
             :line line})
          {:error :incomplete-span :reason "Crystal did not supply a complete declaration span" :line line})
        (if (some #(and (:name %) (< (:line %) line) (<= line (:end-line %))) decls)
          {:error :inside-declaration :reason "This line is inside a declaration, not at its start" :line line}
          {:error :no-declaration :reason "No declaration starts on this line" :line line})))))

(defn decl-extent
  "Return the inclusive extent of the declaration starting at `line`, at any depth.
   The first annotation or visibility modifier is included, not its doc comment.
   A sole one-line declaration has equal start/end; multiple starts are ambiguous.
   A declaration sharing a physical line with another statement is refused.
   Macro shadows can be resolved only from this source, not from other files."
  ([source line] (decl-extent source line {}))
  ([source line opts]
   (let [parsed (parse/parse source opts)]
     (if (:error parsed)
       parsed
       (let [{:keys [decl] :as answer} (address source (lines/line-table source) parsed line)]
         (if (:error answer) answer {:start-line (:line decl) :end-line (:end-line decl)}))))))

(defn- doc-start
  "Find the contiguous same-indent comment block immediately above a declaration."
  [source rows line]
  (let [indent (re-find #"^[ \t]*" (lines/line-at source rows line))]
    (loop [start line]
      (let [above (lines/line-at source rows (dec start))]
        (if (and above (str/starts-with? above (str indent "#")) (not (lines/directive? above)))
          (recur (dec start))
          start)))))

(defn- delete-plan
  "Return the edit range and removed text for a declaration deletion."
  [source rows {:keys [line end-line]}]
  (let [doc (doc-start source rows line)
        following (lines/line-at source rows (inc end-line))
        preceding (lines/line-at source rows (dec doc))
        range (cond
                (and following (str/blank? following)) (lines/whole-lines rows doc (inc end-line))
                (and preceding (str/blank? preceding)) (lines/whole-lines rows (dec doc) end-line)
                :else (lines/whole-lines rows doc end-line))
        [a _] (lines/whole-lines rows doc end-line)]
    {:range range :text "" :deleted-text (subs source a (:end (get rows (dec end-line))))}))

(defn- trivia?
  "True for whitespace and whole or trailing Crystal line comments."
  [text]
  (every? #(trailing-comment? (str/trimr %)) (str/split-lines text)))

(defn- single-declaration?
  "Whether exactly one declaration in the anchor's scope covers the inserted code."
  [candidate {:keys [ast decls]} container from to]
  (let [rows (lines/line-table candidate)]
    (boolean
     (some (fn [{:keys [name] :as decl}]
             (when (and name (= container (:container decl)))
               (when-let [[a b :as span] (coordinates rows decl)]
                 (and (<= from a b to)
                      (owns-boundaries? candidate rows ast decl span)
                      (trivia? (subs candidate from a))
                      (trivia? (subs candidate b to))))))
           decls))))

(defn- literal-payloads
  "Return decoded Crystal string fragments, including non-UTF-8 byte strings."
  [node]
  (->> (tree-seq coll? #(if (map? %) (vals %) (seq %)) node)
       (keep #(when (= :string-literal (:t %)) (select-keys % [:value :bytes])))
       vec))

(defn- finish-edit
  "Format a candidate without changing outside text or decoded string contents."
  [source {:keys [range text deleted-text ast]} provider]
  (let [candidate (lines/splice source range text)
        answer (if (= source candidate) {:ok source} (port/format-of provider candidate))
        out (:ok answer)]
    (cond
      (:error answer) answer
      (not (lines/local-output? source range out))
      {:error :non-local-format :reason "Crystal's formatter would change source outside the edit range"}
      :else (let [checked (when (and ast (not= candidate out)) (port/ast-of provider out))]
              (cond
                (:error checked) checked
                (and checked (not= (literal-payloads ast) (literal-payloads (:ok checked))))
                {:error :literal-content-changed :reason "Crystal's formatter would change string literal content"}
                :else (cond-> {:ok true :source out}
                        (some? deleted-text) (assoc :deleted-text deleted-text)))))))

(defn- text-plan
  "Return a splice plan only if the supplied text is one declaration in context."
  [source rows {:keys [decl range]} operation new-text provider]
  (if-not (string? new-text)
    {:error :invalid-declaration-text :reason "New declaration text must be a string"}
    (let [[a b] range
          insert? (= :insert operation)
          range (if insert? [b b] range)
          from (first range)
          text (if (and (not insert?) (= new-text (:src decl)))
                 (subs source a b)
                 (lines/with-newline new-text))
          candidate (lines/splice source range text)
          parsed (when-not (= source candidate) (parse/parse candidate {:port provider}))]
      (cond
        (:error parsed) parsed
        (and parsed (not (single-declaration? candidate parsed (:container decl) from (+ from (count text)))))
        {:error :not-one-declaration :reason "New text must contain exactly one declaration in the anchor's scope"}
        :else (cond-> {:range range :text text :ast (:ast parsed)}
                (not insert?) (assoc :deleted-text (subs source a (:end (get rows (dec (:end-line decl)))))))))))

(defn- perform-edit
  "Gate format and address before planning, rendering or formatting an edit."
  [source line operation new-value {:keys [port] :or {port crystalast/default-port}}]
  (let [parsed (parse/parse source {:port port})]
    (if (:error parsed)
      parsed
      (let [verified (formatted source port)]
        (if (:error verified)
          (cond-> verified (= :not-formatted (:error verified)) (assoc :error :input-not-formatted))
          (let [rows (lines/line-table source)
                {:keys [decl] :as anchor} (address source rows parsed line)]
            (if (:error anchor)
              anchor
              (let [plan (if (= :delete operation)
                           (delete-plan source rows decl)
                           (let [text (if (= :replace-node operation)
                                        (render/render new-value)
                                        new-value)]
                             (if (and (map? text) (:error text)) text
                                 (text-plan source rows anchor operation text port))))]
                (if (:error plan) plan (finish-edit source plan port))))))))))

(defn replace-decl
  "Replace the declaration on `line` with one declaration of Crystal source.
   A column-one snippet is allowed in a nested scope. The result uses Crystal's
   formatter, without changing bytes outside the original declaration lines."
  ([source line new-text] (replace-decl source line new-text {}))
  ([source line new-text opts] (perform-edit source line :replace new-text opts)))

(defn replace-decl-with
  "Render a declaration value and replace the declaration on `line` with it."
  ([source line node] (replace-decl-with source line node {}))
  ([source line node opts] (perform-edit source line :replace-node node opts)))

(defn insert-decl-after
  "Insert one declaration immediately after the extent of the one on `line`."
  ([source line new-text] (insert-decl-after source line new-text {}))
  ([source line new-text opts] (perform-edit source line :insert new-text opts)))

(defn delete-decl
  "Delete the declaration on `line`, its contiguous doc comment and one adjacent
   blank line (following if present, otherwise preceding). A comment separated
   by a blank line stays. :deleted-text excludes the separating blank line."
  ([source line] (delete-decl source line {}))
  ([source line opts] (perform-edit source line :delete nil opts)))

(defn check-module
  "Check format and syntax for src/, spec/ and effective build roots, then build
   and run specs. Refuse modules with no sources or build roots, record an empty
   spec gate as skipped, and stop at the first failure. See check/check-module
   for build-root precedence and options."
  [root files opts]
  (check/check-module root files opts))
