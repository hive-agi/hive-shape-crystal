;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.parse
  "Project Crystal syntax into source-ordered declarations and lossless layout."
  (:require [clojure.string :as str]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.calc.declaration-macro :as decl-macro]
            [hive-shape-crystal.calc.macro-scope :as macro-scope])
  (:import (java.nio.file Files Paths)))

(defn- line-starts
  "Return the UTF-16 source offsets at the beginning of each line."
  [^String source]
  (loop [starts (transient [0]) from 0]
    (let [newline (.indexOf source 10 (int from))]
      (if (neg? newline)
        (persistent! (conj! starts (inc (.length source))))
        (recur (conj! starts (inc newline)) (inc newline))))))

(defn- offset
  "Translate a 1-based source coordinate to a bounded UTF-16 offset."
  [starts line col]
  (when (and (pos-int? line) (pos-int? col) (< line (count starts)))
    (min (dec (starts line)) (+ (starts (dec line)) (dec col)))))

(defn- expressions
  "Return the immediate expressions in a parser sequence or singleton."
  [node]
  (case (:t node)
    :expressions (if (= :none (:keyword node)) (:expressions node) [node])
    (:nop nil) []
    [node]))

(def ^:private containers
  "Node kinds that contain addressable member declarations."
  #{:class-def :module-def :lib-def :enum-def :c-struct-or-union-def})

(def ^:private named-kinds
  "Node kinds with a direct declaration name."
  (into containers #{:alias :annotation-def :def :external-var :fun-def :macro :type-def}))

(defn- spelling
  "Return the structural spelling of a string or Path name."
  [x]
  (cond
    (string? x) x
    (= :path (:t x)) (str (when (:global x) "::") (str/join "::" (:names x)))))

(defn- declaration-name
  "Return the written name for a declaration, or nil for an expression."
  [node scope-kind visible-macro?]
  (let [{:keys [t name target var]} node]
    (cond
      (named-kinds t) (spelling name)
      (and (= :assign t) (= :path (:t target))) (spelling target)
      (and (= :assign t) (= :class-var (:t target))) (:name target)
      (and (= :arg t) (= :enum-def scope-kind)) name
      (and (= :type-declaration t)
           (or (#{:instance-var :class-var} (:t var)) (= :c-struct-or-union-def scope-kind))) (:name var)
      (= :call t) (let [arg (decl-macro/declaration-name-node node visible-macro?)]
                    (if (= :path (:t arg)) (spelling arg) (:name arg))))))

(defn- qualified
  "Qualify a local container name, respecting a Crystal global path."
  [container name]
  (cond
    (str/starts-with? name "::") (subs name 2)
    container (str container "::" name)
    :else name))

(defn- unwrap
  "Find the declaration expression below any visibility wrappers."
  [node]
  (loop [x node]
    (if (= :visibility-modifier (:t x)) (recur (:exp x)) x)))

(defn node-end
  "Return the latest end in a syntax subtree as a 1-based [line UTF-16-column], or nil.
   A bare enum member is represented by an Arg whose compiler span may cover only the first character."
  [node]
  (let [[line col] (:span node)
        arg-end (when (and line col (= :arg (:t node)) (string? (:name node)))
                  [line (+ col (count (:name node)))])]
    (reduce (fn [latest x]
              (let [[_ _ end-line end-col] (:span x)
                    end (when (and end-line end-col) [end-line end-col])]
                (if (and end (or (nil? latest) (pos? (compare end latest)))) end latest)))
            arg-end
            (tree-seq coll? #(if (map? %) (vals %) (seq %)) node))))

(defn- entries
  "Flatten declaration-bearing scopes, retaining each entry's AST and source range."
  [^String source starts nodes container scope-kind top? ancestors macros]
  (let [owner (if container (str/split container #"::") [])]
    (loop [[node & more] (seq nodes), pending [], result (transient [])]
      (if-not node
        (persistent! result)
        (if (and (= :annotation (:t node)) (seq more))
          (recur more (conj pending node) result)
          (let [core (unwrap node)
                name (declaration-name core scope-kind #(macro-scope/shadows? macros owner core %))
                [line col] (:span (or (first pending) node))
                [end-line end-col] (node-end node)
                start (offset starts line col)
                stop (offset starts end-line end-col)
                range (when (and start stop (< start stop)) [start stop])
                entry (when (or top? name (= :require (:t core)))
                        (cond-> {:node node :container container :ancestors ancestors}
                          line (assoc :line line)
                          end-line (assoc :end-line end-line)
                          range (assoc :src (subs source start stop) :range range)
                          (seq pending) (assoc :annotations pending)
                          name (assoc :name name)))
                children (when (and name (containers (:t core)))
                           (entries source starts
                                    (if (= :enum-def (:t core)) (:members core) (expressions (:body core)))
                                    (if-let [opened (macro-scope/container-path macros owner core)]
                                      (str/join "::" opened) (qualified container name))
                                    (:t core) false (conj ancestors range) macros))]
            (recur more [] (reduce conj! (cond-> result entry (conj! entry)) children))))))))

(defn- layout
  "Split source at declaration boundaries and retain original slot coordinates and nodes."
  [source entries]
  (let [cuts (vec (into (sorted-set 0 (count source)) (mapcat :range) entries))
        by-offset (zipmap cuts (range))
        to-bounds #(when % (mapv by-offset %))]
    {:pieces (mapv (fn [[a b]] (subs source a b)) (partition 2 1 cuts))
     :slots (mapv (fn [{:keys [range node name annotations ancestors]}]
                    {:bounds (to-bounds range) :ancestors (mapv to-bounds ancestors)
                     :node node :name name :annotations annotations})
                  entries)}))

(defn ast->file
  "Project the syntax root into a file value with flat, source-ordered declarations."
  [source root]
  (let [entries (entries source (line-starts source) (expressions root) nil nil true []
                         (macro-scope/catalog root))]
    {:ast root
     :decls (mapv #(dissoc % :range :ancestors) entries)
     :layout (layout source entries)}))

(defn parse
  "Parse source into {:ast :decls :layout}, or return a refusal. Stock declaration
   macro calls are named only if not shadowed by a visible macro in this source;
   definitions in other files cannot be seen from one source string. An unresolved
   superclass or included module may shadow a stock macro. Supply :port to
   override the compiler adapter."
  ([source] (parse source {}))
  ([source opts]
   (if-not (string? source)
     {:error :crystal/source :reason "Crystal source must be a string"}
     (let [provider (or (:port opts) crystalast/default-port)
           {:keys [ok] :as answer} (port/ast-of provider source)]
       (if (:error answer) answer (ast->file source ok))))))

(defn- file-value
  "Read an accepted file as UTF-8 and pair the exact source with its AST."
  [{:keys [file ok] :as answer}]
  (if (:error answer)
    answer
    (try
      (assoc (ast->file (Files/readString (Paths/get file (make-array String 0))) ok) :file file)
      (catch java.io.IOException ex
        {:file file :error :crystal/file :reason (or (ex-message ex) "Could not read Crystal source")}))))

(defn parse-files
  "Parse paths in order, returning one file value or refusal per path, or a batch transport refusal.
   Supply :port to override the compiler adapter. Files must remain stable during the call."
  ([paths] (parse-files paths {}))
  ([paths opts]
   (let [rows (port/asts-of-files (or (:port opts) crystalast/default-port) paths)]
     (if (:error rows) rows (mapv file-value rows)))))
