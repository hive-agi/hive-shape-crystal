;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.calc.shard
  "Read the build fields of a block-style shard.yml without interpreting other fields."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]))

(def ^:private key-value
  #"^('(?:[^']++|'')*+'|\"(?:[^\"\\]++|\\.)*+\"|[^ \t:\[\]{},&*#?!|>%@`'\"-][^:]*|-[^\s:][^:]*):(?=\s|$)\s*(.*)$")

(def ^:private scalar-text
  #"^('(?:[^']++|'')*+'|\"(?:[^\"\\]++|\\.)*+\"|[^'\"\[\]{},&*#!|>%@`\s].*?)(?:[ \t]+#.*)?[ \t]*$")

(defn- refusal
  "Name the manifest line that cannot be read exactly."
  [line reason]
  {:error :crystal/shard :reason reason :line line})

(defn- scalar
  "Read an unambiguous, single-line YAML string or nil for unsupported values."
  [s]
  (when-let [[_ token] (re-matches scalar-text (str/trim s))]
    (let [answer (cond
                   (str/starts-with? token "'") (str/replace (subs token 1 (dec (count token))) "''" "'")
                   (str/starts-with? token "\"")
                   (when (re-matches #"\"(?:[^\"\\\p{Cntrl}]++|\\(?:[\"\\bfnrt]|u[0-9a-fA-F]{4}))*+\"" token)
                     (try (edn/read-string token) (catch RuntimeException _ nil)))
                   (or (re-find #"(?:^[-?:](?:\s|$)|:(?:\s|$))" token)
                       (re-matches #"(?i)(?:null|true|false|~|[+-]?\.(?:inf|nan)|[+-]?(?:[0-9][0-9a-z_.+-]*|\.[0-9]+)|[0-9]{4}-[0-9]{2}-[0-9]{2}(?:[Tt ].*)?)" token)) nil
                   :else token)]
      (when (and (string? answer) (not (str/blank? answer))) answer))))

(defn- entries
  "Split rows into a block mapping of key/value/children entries, or a refusal."
  [rows indent]
  (loop [remaining (seq rows) result [] seen #{}]
    (if-let [{:keys [line text] :as row} (first remaining)]
      (let [[_ raw-key value] (re-matches key-value text)
            key (some-> raw-key scalar)]
        (cond
          (not= indent (:indent row)) (refusal line "Inconsistent mapping indentation")
          (not key) (refusal line "Expected a block mapping entry")
          (seen key) (refusal line (str "Duplicate key: " key))
          :else (let [[children rest] (split-with #(> (:indent %) indent) (next remaining))]
                  (recur rest (conj result {:key key :value value :line line :children children}) (conj seen key)))))
      {:ok result})))

(defn- block
  "Read the child mapping of a named build field. Inline collections are refused."
  [{:keys [value line children]}]
  (if (re-matches #"\s*(?:#.*)?" value)
    (entries children (:indent (first children)))
    (refusal line "Expected a block-style mapping")))

(defn- field-text
  "Read a scalar field, insisting there is no indented continuation."
  [{:keys [key value line children]}]
  (if-let [value (when-not (seq children) (scalar value))]
    {:ok value}
    (refusal line (str key " must be a single-line string without YAML aliases or tags"))))

(defn- target
  "Read one named target and its required main path."
  [{:keys [key line] :as field}]
  (let [fields (block field)]
    (if (:error fields) fields
        (if-let [main (some #(when (= "main" (:key %)) %) (:ok fields))]
          (let [path (field-text main)]
            (if (:error path) path {:ok [key (:ok path)]}))
          (refusal line (str "Target " key " has no main"))))))

(defn- targets
  "Read each target in order, or return its first refusal."
  [field]
  (let [result (block field)]
    (if (:error result) result
        (reduce (fn [acc field]
                  (let [answer (target field)]
                    (if (:error answer) (reduced answer) (update acc :ok conj (:ok answer)))))
                {:ok []} (:ok result)))))

(defn- dependencies
  "Recognize an empty or nonempty dependency mapping without reading its values."
  [{:keys [value line children] :as field}]
  (if (and (not (seq children)) (re-matches #"\{\s*\}(?:\s+#.*)?\s*" value))
    {:ok false}
    (let [result (block field)]
      (if (:error result) result
          (if (seq (:ok result)) {:ok true} (refusal line "Expected dependency entries or {}"))))))

(defn- rows
  "Scan non-comment lines with one-based line numbers and literal indentation."
  [source]
  (keep-indexed (fn [i text]
                  (when-not (re-matches #"[ \t]*(?:#.*)?" text)
                    (let [indent (count (re-find #"^ *" text))]
                      {:line (inc i) :indent indent :text (subs text indent)})))
                (str/split-lines (str/replace-first source "\uFEFF" ""))))

(defn read-shard
  "Return {:ok {:name string-or-nil :targets [[name main] ...] :dependencies? bool}}
   for supported block-style shard YAML. Unknown fields are skipped, including
   their indented children. Unsupported build fields are refused by line."
  [source]
  (let [rows (rows source)]
    (if-let [tab (some #(when (str/starts-with? (:text %) "\t") %) rows)]
      (refusal (:line tab) "Tabs are not supported in YAML indentation")
      (let [result (entries rows (:indent (first rows)))]
        (if (:error result) result
            (reduce (fn [acc {:keys [key] :as field}]
                      (let [answer (case key
                                     "name" (field-text field)
                                     "targets" (targets field)
                                     ("dependencies" "development_dependencies") (dependencies field)
                                     nil)]
                        (if (:error answer) (reduced answer)
                            (case key
                              "name" (assoc-in acc [:ok :name] (:ok answer))
                              "targets" (assoc-in acc [:ok :targets] (:ok answer))
                              ("dependencies" "development_dependencies")
                              (update-in acc [:ok :dependencies?] #(or % (:ok answer)))
                              acc))))
                    {:ok {:name nil :targets [] :dependencies? false}}
                    (:ok result)))))))
