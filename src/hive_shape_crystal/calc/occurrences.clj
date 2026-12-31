;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.calc.occurrences
  "Find written candidate tokens independently from name resolution."
  (:require [clojure.string :as str]
            [hive-shape-crystal.calc.scope :as scope]))

(defn- span-text
  "Read a span, or the end of the start line when the parser omitted its end."
  [lines [l c e z]]
  (when-let [start (and l (get lines (dec l)))]
    (let [e (or e l)
          stop (get lines (dec e))
          z (or z (when stop (inc (count stop))))]
      (when (and c z stop (<= 1 c (inc (count start))) (<= 1 z (inc (count stop))))
        (cond (= l e) (when (<= c z) (subs start (dec c) (dec z)))
              (< l e) (str/join "\n" (concat [(subs start (dec c))]
                                            (subvec lines l (dec e)) [(subs stop 0 (dec z))])))))))

(defn- token-pattern
  "Match a complete Crystal name, including operators and written property stems."
  [name]
  (let [quoted (java.util.regex.Pattern/quote name)
        word (re-matches #"[@$\p{L}_][@\p{L}\p{N}_]*[?!#=]?" name)
        token (if word (str "(?<![\\p{L}\\p{N}_])" quoted "(?![\\p{L}\\p{N}_])") quoted)]
    (re-pattern (str "(" token ")"))))

(defn- spans
  "Find tokens with a forward-only UTF-16 coordinate cursor."
  [name lines [l c :as span]]
  (when-let [^String source (span-text lines span)]
    (let [m (re-matcher (token-pattern name) source)]
      (loop [out [] line l base (- 1 c) newline (.indexOf source "\n")]
        (if (.find m)
          (let [start (.start m 1)
                [line base newline] (loop [line line base base newline newline]
                                      (if (<= 0 newline (dec start))
                                        (recur (inc line) (inc newline) (.indexOf source "\n" (inc newline)))
                                        [line base newline]))]
            (recur (conj out [line (inc (- start base)) (inc (- (.end m 1) base))]) line base newline))
          out)))))

(defn- source-fields
  "Reflect scalar name-bearing fields from the AST, including new node kinds.
   Nested nodes are visited separately; literal payloads can denote names."
  [{:keys [t] :as node}]
  (mapcat (fn [[k v]]
            (cond
              (and (= :entries k) (= t :named-tuple-literal)) (keep #(when (string? (:key %)) (:key %)) v)
              (and (string? v) (or (str/includes? (name k) "name")
                                   (#{:op :offset} k) (#{:string-literal :symbol-literal} t))) [v]
              (and (vector? v) (or (str/includes? (name k) "name")
                                   (#{:type-vars :free-vars} k))) (filter string? v))) node))

(defn- name-field-match?
  "Match a literal field, or its written accessor/setter or storage stem."
  [name field]
  (or (= name field)
      (= name (str/replace field #"^(?:@@?|\$)|[?!=]$" ""))))

(defn- embedded-name-spans
  "Locate whole-name matches in raw macro chunks, including strings and comments.
   The compiler may locate a comment chunk on the line after the comment."
  [name lines {:keys [span value]}]
  (let [[l c] span]
    (when (and l c (string? value) (str/includes? value name))
      (let [parts (str/split value #"\n" -1)
            last-line (dec (count parts))
            extent (fn [line col] [line col (+ line last-line)
                                   (+ (if (zero? last-line) col 1) (count (peek parts)))])
            at (fn [line col]
                 (let [candidate (extent line col)]
                   (when (= value (span-text lines candidate)) (spans name lines candidate))))
            align (fn [line]
                    (let [text (get lines (dec line))
                          head (first parts)]
                      (when (and text (not (str/blank? head)))
                        (let [offset (.indexOf ^String text ^String head)]
                          (when-not (neg? offset) (at line (inc offset)))))))]
        (or (at l c) (align l)
            (when (str/starts-with? (str/triml value) "#")
              (align (dec l))))))))

(defn- general-name-spans
  "Use a reflected name field to locate written tokens, not synthesized names."
  [name lines {:keys [span name-span t] :as node}]
  (when (some #(name-field-match? name %) (source-fields node))
    (let [[l c e z] span
          [nl nc nz] name-span
          exact (when nl (spans name lines [nl nc nl nz]))
          ;; A long definition span also holds its body. Search the header only.
          end (when (and e (or (= e l) (#{:path :named-tuple-literal} t))) [e z])]
      (or (seq exact)
          (when l (spans name lines (into [l c] end)))))))

(defn written-occurrences
  "Return every recoverable written occurrence of name annotated with its syntax kind.
   Recognition follows AST fields, not an allowlist of node types."
  [name lines ast]
  (let [nodes (tree-seq map? #(mapcat scope/child-nodes (vals %)) ast)]
    (into []
          (mapcat (fn [{:keys [t] :as node}]
                    (let [macro? (= :macro-literal t)
                          ss (if macro?
                               (embedded-name-spans name lines node)
                               (general-name-spans name lines node))]
                      (map #(hash-map :site % :syntax t :rule (if macro? :macro-text :unattributed)) ss))))
          nodes)))

(defn template-method-names
  "Collect possible def names from raw macro literal chunks, even in quotes or
   comments. Split chunks cannot be lexed independently; false positives only
   lower call confidence."
  [ast]
  (into #{}
        (comp (filter #(and (= :macro-literal (:t %)) (string? (:value %))))
              (keep (fn [{value :value}] (when (str/includes? value "def") value)))
              (mapcat #(re-seq #"\bdef\s+(?:(?:self|(?:::)?[\p{Lu}][\p{L}\p{N}_]*(?:::[\p{Lu}][\p{L}\p{N}_]*)*+)\.)?([\p{L}_][\p{L}\p{N}_]*[?!=]?|\[\][?=]?|[-+*/%<>=~!&|^]+)(?=\s|[;(]|$)" %))
              (keep second))
        (tree-seq map? #(mapcat scope/child-nodes (vals %)) ast)))
