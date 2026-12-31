;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.index
  "Index Crystal files using syntax and the declarations available under a root."
  (:require [clojure.string :as str]
            [hive-shape-crystal.calc.declaration-macro :as declaration-macro]
            [hive-shape-crystal.calc.ids :as ids]
            [hive-shape-crystal.calc.occurrences :as occurrences]
            [hive-shape-crystal.crystalcmd :as crystal]
            [hive-shape-crystal.calc.scope :as scope]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port])
  (:import (java.io IOException)
           (java.nio.file Files InvalidPathException LinkOption Path Paths)
           (java.util ArrayDeque BitSet)))

(def confidence
  "Confidence by evidence rule. Static names can still be changed by macro
   expansion, load order or dispatch on types not represented in the index."
  {:relative-import 1.0 :lexical-parent 1.0
   :superclass 0.96 :include 0.92 :extend 0.92
   :lexical-constant 0.95 :qualified-constant 0.95 :ancestor-constant 0.84
   :reopened-constant 0.72 :raised-constant 0.9 :describe-constant 0.94
   :constant-call 0.93 :self-call 0.87 :bare-call 0.86 :ancestor-call 0.8
   :top-level-call 0.81 :constructor 0.9 :implicit-constructor 0.74
   :overload 0.55 :unconnected-files 0.5 :unknown-receiver 0.25 :implicit-operator 0.23
   :macro-call 0.93 :super-call 0.9 :previous-definition 0.91
   :macro-text 0.2 :unattributed 0.2
   :enum-predicate 0.35 :enum-symbol 0.25
   :accessor-field 0.92 :inherited-accessor-field 0.68
   :definition 1.0})

(def ^:private ignored-dirs #{"lib" "bin" "tmp" "node_modules"})

(defn- skipped-dir? [^Path p]
  (let [name (str (.getFileName p))]
    (or (ignored-dirs name) (str/starts-with? name "."))))

(defn- real-path ^Path [^Path p]
  (.toRealPath p (make-array LinkOption 0)))

(defn- relative-file [^Path root ^Path path]
  (str/join "/" (map str (iterator-seq (.iterator (.relativize root path))))))

(defn- allowed-real-path? [^Path root ^Path target]
  (and (.startsWith target root)
       (not-any? skipped-dir? (butlast (iterator-seq (.iterator (.relativize root target)))))))

(defn- discover-files
  "Walk beneath the real root; never parse outside symlinks or descend into a cycle."
  [^Path root]
  (letfn [(walk [^Path dir lineage]
            (with-open [entries (Files/newDirectoryStream dir)]
              (into []
                    (mapcat (fn [^Path path]
                              (when-let [target (try (real-path path)
                                                    (catch java.nio.file.NoSuchFileException _ nil)
                                                    (catch java.nio.file.FileSystemLoopException _ nil))]
                                (when (allowed-real-path? root target)
                                  (cond
                                    (Files/isDirectory target (make-array LinkOption 0))
                                    (when-not (or (skipped-dir? path) (skipped-dir? target) (lineage target))
                                      (walk path (conj lineage target)))
                                    (and (Files/isRegularFile target (make-array LinkOption 0))
                                         (str/ends-with? (str (.getFileName path)) ".cr"))
                                    [(relative-file root path)])))))
                    (iterator-seq (.iterator entries)))))]
    (sort (walk root #{root}))))

(defn- text-between
  "Read an exact UTF-16 AST span from split source lines."
  [lines [l c e z]]
  (when (and l c e z (<= 1 l e (count lines))
             (<= 1 c (inc (count (lines (dec l)))))
             (<= 1 z (inc (count (lines (dec e)))))
             (or (< l e) (<= c z)))
    (if (= l e)
      (subs (lines (dec l)) (dec c) (dec z))
      (str/join "\n" (concat [(subs (lines (dec l)) (dec c))]
                             (subvec lines l (dec e))
                             [(subs (lines (dec e)) 0 (dec z))])))))

(defn- token-at
  "Return a name's span only if the requested spelling is present there."
  [lines [line col] name]
  (when (and line col (not (str/blank? name)))
    (let [end (+ col (count name))]
      (when (= name (text-between lines [line col line end])) [line col end]))))

(defn- path-tokens
  "Locate each written segment of a constant path without consuming separators."
  [{:keys [span names]} lines]
  (let [source (text-between lines span)
        matches (when source (re-matcher #"[^:\s]+" source))]
    (mapv (fn [name]
            (when (and matches (.find matches) (= name (.group matches)))
              (let [prefix (subs source 0 (.start matches))
                    line (+ (first span) (count (filter #{\newline} prefix)))
                    col (if (= line (first span))
                          (+ (second span) (.start matches))
                          (- (.start matches) (.lastIndexOf prefix "\n")))]
                (token-at lines [line col] name)))) names)))

(defn- expressions [node]
  (cond
    (= :nop (:t node)) []
    (and (= :expressions (:t node)) (= :none (:keyword node))) (:expressions node)
    node [node]))

(defn- body-expressions [node]
  (if (= :enum-def (:t node)) (:members node) (expressions (:body node))))

(defn- node-key
  "A compact coordinate key for declaration matching across the flat and raw AST."
  [node]
  [(:t node) (:span node)])

(def ^:private type-labels
  {:class-def "Class", :module-def "Module", :lib-def "Module", :enum-def "Type"
   :alias "Type", :annotation-def "Type", :type-def "Type", :c-struct-or-union-def "Struct"})

(def ^:private containers
  #{:class-def :module-def :lib-def :enum-def :c-struct-or-union-def})

(def ^:private spec-names #{"describe" "context" "it" "pending"})

(defn- local-call? [{:keys [t obj global]}]
  (and (= :call t) (nil? obj) (not global)))

(defn- name-node
  "Return the name-bearing child of a declaration argument or binding."
  [node]
  (case (:t node)
    :assign (:target node)
    :type-declaration (:var node)
    node))

(defn- written-token
  "Read a declaration name from its parser location or an exact header token."
  [lines node name]
  (let [[line col :as start] (:span node)
        source (get lines (some-> line dec))]
    (or (token-at lines (:name-span node) name)
        (token-at lines start name)
        (when (and source col (<= col (inc (count source))))
          (let [tail (subs source (dec col))
                prefix (case (:t node)
                         :symbol-literal (re-find #"^:\"?" tail)
                         :c-struct-or-union-def (re-find #"^(?:struct|union)\s+" tail)
                         :external-var (re-find #"^\$" tail)
                         :require (re-find #"^require\s+\"" tail)
                         nil)]
            (when prefix (token-at lines [line (+ col (count prefix))] name)))))))

(defn- named-declaration [node lines]
  (let [raw (:name node)]
    (cond
      (string? raw) {:name raw :name-site (written-token lines node raw)}
      (= :path (:t raw)) {:name (peek (:names raw)) :name-site (peek (path-tokens raw lines))})))

(defn- constant-declaration
  "Describe a constant or type and its exact leaf token."
  [ctx path lines label type?]
  (let [owner (scope/declared-path (:scopes ctx) path)]
    {:name (peek owner) :path owner :type? type? :label label
     :name-site (peek (path-tokens path lines))
     :qualified-name (str/join "::" owner)}))

(defn- type-declaration [node {:keys [lines] :as ctx}]
  (let [name (:name node)
        label (if (:struct node) "Struct" (type-labels (:t node)))
        path (if (string? name) {:names [name]} name)]
    (merge (constant-declaration ctx path lines label true)
           (when (string? name) (named-declaration node lines)))))

(defn- variable-declaration [node {:keys [lines owner scope-kind]}]
  (let [{:keys [t name] :as binding} (name-node node)]
    (when (or (= :class-var t)
              (and (= :type-declaration (:t node))
                   (or (= :instance-var t) (and (= :var t) (= :c-struct-or-union-def scope-kind)))))
      {:name name :name-site (written-token lines binding name) :label "Variable"
       :field [owner t name] :qualified-name (ids/qualified-name owner :constant name)})))

(defn- method-declaration [node {:keys [owner scopes lines scope-kind]}]
  (let [{:keys [name receiver t]} node
        alias-owner (scope/path-node receiver)
        owner (if alias-owner (scope/declared-path scopes alias-owner) owner)
        mode (cond (= :macro t) :macro
                   (or receiver (= :fun-def t)) :class
                   :else :instance)
        sep (if (#{:macro :class} mode) :class :instance)]
    (merge (named-declaration node lines)
           {:kind t :owner owner :mode mode :shape (scope/method-shape node)
            :label (if (or (= :fun-def t) (:abstract node) (and (not= :macro t) (seq owner)))
                     "Method" "Function")
            :rename-name (when (and (str/ends-with? name "=") (re-matches #"[\p{L}_][\p{L}\p{N}_]*=" name))
                           (subs name 0 (dec (count name))))
            :qualified-name (ids/qualified-name owner sep name)})))

(defn- accessor-kind [node]
  (when (local-call? node)
    (re-matches #"(class_)?(getter|setter|property)([?!])?" (:name node))))

(defn- accessor-declarations
  "Describe one accessor entity per written argument, with all generated call names."
  [node {:keys [owner lines]} [_ class? kind suffix]]
  (let [mode (if class? :class :instance)
        shape0 (scope/method-shape {})
        shape1 (scope/method-shape {:args [{:name "value"}]})]
    (keep (fn [arg]
            (let [binding (name-node arg)
                  stem (case (:t binding) (:call :var) (:name binding) :symbol-literal (:value binding) nil)]
              (when (and stem (re-matches #"[\p{L}_][\p{L}\p{N}_]*" stem))
                (let [query (str stem "?") setter (str stem "=")
                      names (case kind
                              "setter" [[setter shape1]]
                              "getter" (case suffix "?" [[query shape0]] "!" [[stem shape0] [query shape0]] [[stem shape0]])
                              "property" (case suffix "?" [[query shape0] [setter shape1]]
                                                       "!" [[stem shape0] [query shape0] [setter shape1]]
                                                       [[stem shape0] [setter shape1]]))]
                  {:name stem :name-site (written-token lines binding stem) :label "Method"
                   :kind :accessor :owner owner :mode mode :method-names names
                   :field [owner (if class? :class-var :instance-var) (str (if class? "@@" "@") stem)]
                   :return-node (when (= :type-declaration (:t arg)) (:declared-type arg))
                   :qualified-name (ids/qualified-name owner mode (ffirst names))}))))
          (:args node))))

(defn- spec-declaration [node {:keys [lines owner spec?]}]
  (when (and spec? (local-call? node) (spec-names (:name node))
             (or (:block node) (= "pending" (:name node))))
    (let [arg (first (:args node))
          path (scope/path-node arg)
          literal (case (:t arg) :string-literal (:value arg) nil)
          direct-site (when (and literal (= 1 (count (str/split-lines literal))))
                        (token-at lines (update (vec (take 2 (:span arg))) 1 inc) literal))
          name (or (peek (:names path)) (when direct-site literal) (:name node))]
      {:name name :name-site (or (peek (path-tokens path lines)) direct-site (:name-span node))
       :label "Function" :kind :spec :owner owner
       :qualified-name (ids/qualified-name owner :constant (str (:name node) " " name))})))

(defn- declaration-parts
  "The index-visible declarations occurring at this AST node."
  [{:keys [t target name] :as node} {:keys [owner scope-kind lines] :as ctx}]
  (cond
    (type-labels t) [(type-declaration node ctx)]
    (#{:def :fun-def :macro} t) [(method-declaration node ctx)]
    (and (= t :arg) (= :enum-def scope-kind))
    [(merge (constant-declaration ctx {:names [name]} lines "Constant" false)
            (named-declaration node lines) {:kind :enum-member})]
    (and (= t :assign) (= :path (:t target))) [(constant-declaration ctx target lines "Constant" false)]
    (#{:assign :type-declaration} t) (when-let [v (variable-declaration node ctx)] [v])
    (= t :external-var) [(merge (named-declaration node lines)
                                {:label "Variable" :qualified-name (ids/qualified-name owner :constant name)})]
    (= t :require) [{:name (:string node) :label "Other" :kind :require
                     :name-site (written-token lines node (:string node))
                     :qualified-name (str "require " (:string node))}]
    (and (local-call? node) (= "record" name) (scope/path-node (first (:args node))))
    [(assoc (constant-declaration ctx (scope/path-node (first (:args node))) lines "Struct" true)
            :kind :record)]
    (and (seq owner) (accessor-kind node)) (accessor-declarations node ctx (accessor-kind node))
    (local-call? node) (when-let [s (spec-declaration node ctx)] [s])))

(defn- signature
  "The written declaration header on one line, without annotations or a body."
  [lines original node [end-line end-col]]
  (let [[l c] (:span original)
        body (:body node)
        [bl bc] (:span body)
        [hl hc he hz] (:span (or (:return-type node) (:superclass node)))
        body? (and bl bc l c (pos? (compare [bl bc] [l c]))
                   (not= :macro (:t node))
                   (not (some #(= [bl bc] (take 2 (:span %))) (:args node))))
        stop (cond
               (and body? (= bl l)) [bl bc]
               (and body? he hz (<= l he bl)) [he hz]
               (and body? (#{:def :fun-def} (:t node))
                    (some #(when-let [al (first (:span %))] (> al l)) (:args node)))
               (let [previous (loop [line (dec bl)]
                                (let [s (get lines (dec line))]
                                  (if (and (> line l) (or (str/blank? s) (str/starts-with? (str/triml s) "#")))
                                    (recur (dec line)) line)))]
                 [previous (inc (count (get lines (dec previous))))])
               (and (= l end-line) end-col) [end-line end-col]
               l [l (inc (count (get lines (dec l))))])]
    (some-> (text-between lines (into [l c] stop))
            (str/replace #"[ \t]*\r?\n[ \t]*" " ")
            (str/replace #"(?:\s*;\s*end|\s*;)\s*$" "")
            str/trim)))

(defn- row-data
  "Attach file coordinates and lexical provenance to declaration parts."
  [ctx entries annotations original node part]
  (let [{:keys [file module lines spec? anchor owner]} ctx
        entry (get entries (node-key original))
        [l] (:span (or (first annotations) original))
        [e :as end] (or (when (nth (:span original) 2 nil) (subvec (:span original) 2))
                         (when (nth (:span node) 2 nil) (subvec (:span node) 2))
                         (parse/node-end original))
        start (or (:line entry) l)
        stop (or (:end-line entry) e start)
        ret (or (:return-node part) (:return-type node))
        ret-text (or (text-between lines (:span ret))
                     (when (= :self (:t ret))
                       (let [[rl rc] (:span ret)]
                         (when (and rl rc) (text-between lines [rl rc rl (+ rc 4)])))))
        sig (signature lines original node end)
        visibility (or (:modifier original) (:visibility node))
        doc (or (:doc node) (:doc original) (some :doc annotations))]
    (when (and (pos-int? start) (pos-int? stop) (string? (:name part)))
      (cond-> (assoc part :file file :module module :line start :end-line stop
                          :test spec? :exported (not (#{:private :protected} visibility))
                          :visibility visibility :anchor (node-key original)
                          :parent-anchor anchor :lexical-owner owner :scopes (:scopes ctx)
                          :type-vars (:type-vars ctx) :node node :annotations annotations)
        doc (assoc :doc doc)
        (not-empty sig) (assoc :signature sig)
        (not-empty ret-text) (assoc :return-type ret-text)
        (and (#{"Method" "Function"} (:label part)) (seq (:owner part)))
        (assoc :receiver (str/join "::" (:owner part)))))))

(defn- file-rows
  "Extract source-order declaration rows, preserving truly opened namespaces."
  [{:keys [ast decls] :as file} openings]
  (let [entries (into {} (map (juxt (comp node-key :node) identity)) decls)]
    (letfn [(scan [nodes ctx]
              (loop [[original & more] (seq nodes) annotations [] out (transient [])]
                (if-not original
                  (persistent! out)
                  (if (= :annotation (:t original))
                    (recur more (conj annotations original) out)
                    (let [node (scope/declaration original)
                          rows (into [] (keep #(row-data ctx entries annotations original node %))
                                     (if-let [opened (get openings (node-key original))]
                                       (let [[part] (declaration-parts node ctx)]
                                         [(assoc part :path opened :qualified-name (str/join "::" opened)
                                                      :alias-opening? true)])
                                       (declaration-parts node ctx)))
                          row (first rows)
                          type? (and (:path row) (containers (:t node)))
                          spec? (= :spec (:kind row))
                          child-ctx (cond-> (assoc ctx :anchor (node-key original))
                                      type? (assoc :scope-kind (:t node) :owner (:path row))
                                      type? (update :scopes conj (:path row))
                                      type? (update :type-vars into (:type-vars node)))
                          children (cond type? (body-expressions node)
                                         spec? (expressions (get-in node [:block :body])))]
                      (recur more [] (reduce conj! (reduce conj! out rows) (scan children child-ctx))))))))]
      (scan (expressions ast) (assoc file :scopes [] :owner [] :type-vars #{})))))

(defn- file-data
  "Pair the parser result with its root-relative file identity and source lines."
  [row relative module]
  (let [spec? (str/starts-with? relative "spec/")]
    (cond-> (assoc row :file relative :module module :spec? spec?)
      (not (:error row)) (assoc :lines (vec (str/split (str/join (get-in row [:layout :pieces])) #"\r?\n" -1))))))

(defn- failure-text [{:keys [file reason line col error]}]
  (str file (when line (str ":" line (when col (str ":" col)))) ": " (or reason (name error))))

(defn- package-row [{:keys [file module spec? error] :as row}]
  (cond-> {:module module :name module :dir (or (second (re-matches #"(.*)/[^/]+" file)) ".")
           :files 1 :test-files (if spec? 1 0)}
    error (assoc :errors [(failure-text row)])))

(def ^:private public-node-keys
  [:id :label :name :module :file :line :end-line :exported :test :doc :signature :return-type :parent :receiver])

(defn- load-files
  "Discover and batch-parse source, returning a refusal only for root or transport failures."
  [root opts]
  (try
    (let [absolute (real-path (Paths/get (str root) (make-array String 0)))
          files (vec (discover-files absolute))
          modules (ids/file-modules files)
          paths (mapv #(str (.resolve absolute ^String %)) files)
          batches (reduce (fn [out batch]
                            (let [rows (parse/parse-files batch opts)]
                              (if (:error rows) (reduced rows) (into out rows))))
                          [] (partition-all 48 paths))]
      (cond
        (:error batches) batches
        (and (empty? files) (not (port/available? (:port opts))))
        (let [probe (port/ast-of (:port opts) "")]
          (if (:error probe) probe {:files []}))
        :else
        {:files (mapv #(file-data %1 %2 (modules %2)) batches files)}))
    (catch IOException ex {:error :crystal/root :reason (or (ex-message ex) "Cannot walk Crystal root")})
    (catch InvalidPathException ex {:error :crystal/root :reason (ex-message ex)})
    (catch SecurityException ex {:error :crystal/root :reason (ex-message ex)})))

(declare method-signature)

(defn- catalog
  "Group declarations by Crystal constant path, dispatch key, and field."
  [rows]
  (scope/with-namespaces
   (reduce
    (fn [acc {:keys [path mode name owner field method-names shape] :as row}]
      (let [acc (cond-> acc
                  path (update-in [:constants path] (fnil conj []) row)
                  field (update-in [:fields field] (fnil conj []) row)
                  (= :macro mode) (update :macro-names (fnil conj #{}) name))]
        (if mode
          (reduce (fn [a [method shape]]
                    (let [target (cond-> (assoc row :shape shape)
                                   (= :def (:kind row)) (assoc :dispatch-signature (method-signature row)))]
                      (cond-> (update-in a [:methods [owner mode method]] (fnil conj []) target)
                        (and (seq owner) (#{:class :instance} mode))
                        (update-in [:receiver-methods method] (fnil conj []) target))))
                  acc (or method-names [[name shape]]))
          acc)))
    {} rows)))

(defn- resolve-method-owners
  "Resolve explicit receiver declarations from where they were written."
  [rows]
  (let [catalog (catalog rows)]
    (mapv (fn [{:keys [node lexical-owner name] :as row}]
            (if-let [receiver (scope/path-node (:receiver node))]
              (if-let [target (scope/resolve-type catalog (assoc row :owner lexical-owner :scopes [lexical-owner]) receiver)]
                (let [owner (:path target)]
                  (assoc row :owner owner :receiver (str/join "::" owner) :label "Method"
                             :qualified-name (ids/qualified-name owner :class name)))
                (dissoc row :mode))
              row)) rows)))

(defn- attach-parents
  "Prefer the enclosing occurrence of a reopened type over another occurrence."
  [rows]
  (let [by-anchor (into {} (map (fn [r] [[(:file r) (:anchor r)] r])) rows)
        types (group-by :path (filter :type? rows))]
    (mapv (fn [{:keys [file parent-anchor path owner] :as row}]
            (let [enclosing (get by-anchor [file parent-anchor])
                  expected (if (seq owner) owner (when (seq path) (pop path)))
                  parent (or (when (or (nil? expected) (= expected (:path enclosing))) enclosing)
                             (first (get types expected)))]
              (cond-> row parent (assoc :parent (:id parent))))) rows)))

(defn- locals-in
  "Find first positions of assignments and declarations in a single local scope."
  [root]
  (loop [nodes (list root) first-use {}]
    (if-let [{:keys [t target targets var] :as node} (first nodes)]
      (if (#{:block :def :fun-def :macro :proc-literal :class-def :module-def :lib-def :rescue} t)
        (recur (next nodes) first-use)
        (let [bindings (case t :assign [target] :multi-assign targets :type-declaration [var] [])
              position (if (= :type-declaration t) (take 2 (:span node))
                           (or (some->> (:span node) (drop 2) seq) (take 2 (:span node))))]
          (recur (concat (mapcat scope/child-nodes (vals node)) (next nodes))
                 (if (= 2 (count position))
                   (reduce (fn [out {:keys [name t]}]
                             (if (= :var t)
                               (let [p (vec position) prev (get out name)]
                                 (if (or (nil? prev) (neg? (compare p prev))) (assoc out name p) out))
                               out)) first-use bindings)
                   first-use))))
      first-use)))

(defn- open-locals
  "Augment a context with parameters and source-ordered locals of one body."
  [ctx node]
  (-> ctx
      (update :parameters into (scope/parameter-names node))
      (update :parameters into (when (= :rescue (:t node)) (some-> (:name node) vector)))
      (update :local-scopes conj (locals-in (:body node)))))

(defn- local-shadow?
  "Only an unadorned bare name can denote a local variable."
  [ctx {:keys [name span global obj args named-args block block-arg has-parentheses]}]
  (and (not (or global obj (seq args) (seq named-args) block block-arg has-parentheses))
       (or ((:parameters ctx) name)
           (and (second span)
                (some (fn [positions]
                        (when-let [pos (positions name)] (not (pos? (compare pos (subvec span 0 2))))))
                      (:local-scopes ctx))))))

(defn- role-path
  "Mark only the head path of a possibly generic type expression with a role."
  [walk ctx node role]
  (if (= :generic (:t node))
    (do (walk ctx (:name node) role)
        (doseq [[k value] node :when (not= k :name)
                child (scope/child-nodes value)]
          (walk ctx child nil)))
    (walk ctx node role)))

(defn- syntax-events
  "Collect call, path, field and import occurrences with lexical provenance."
  [{:keys [ast file lines]} file-rows]
  (let [by-anchor (group-by :anchor file-rows)
        events (volatile! (transient []))]
    (letfn [(emit [event ctx node role]
              (vswap! events conj! {:event event :ctx ctx :node node :role role}))
            (visit [ctx value]
              (doseq [child (scope/child-nodes value)] (walk ctx child nil)))
            (fields [ctx node skip]
              (doseq [[k value] node :when (not (skip k))] (visit ctx value)))
            (type-body [ctx node row]
              (let [child (-> ctx (assoc :owner (:path row) :mode :class :type-id (:id row)
                                         :parameters #{} :local-scopes [])
                              (update :scopes conj (:path row))
                              (update :type-vars into (:type-vars node)))]
                (role-path walk (update ctx :type-vars into (:type-vars node)) (:superclass node)
                           {:rel :inherits :rule :superclass :mode :both :owner (:path row)})
                (if (:alias-opening? row)
                  (walk (assoc ctx :opening? true) (:name node) nil)
                  (when (next (get-in node [:name :names]))
                    (walk child (assoc (:name node) :names (pop (get-in node [:name :names])))
                          {:written-owner (:path row)})))
                (fields child node #{:name :superclass})))
            (declaration-call [ctx node row]
              (case (:kind row)
                :accessor
                (do (doseq [arg (:args node)] (fields ctx arg #{:var :target :obj}))
                    (visit ctx (:block node)))
                :spec
                (let [arg (first (:args node))
                      path (when (= "describe" (:name node)) (scope/path-node arg))]
                  (if path
                    (role-path walk ctx arg {:rel :tests :rule :describe-constant})
                    (visit ctx arg))
                  (doseq [a (rest (:args node))] (visit ctx a))
                  (visit ctx (:block node)))
                (doseq [arg (rest (:args node))] (fields ctx arg #{:var :target}))))
            (call [ctx node role]
              (if (and (nil? (:obj node)) (:method ctx) (#{"super" "previous_def"} (:name node)))
                (emit :implicit-method ctx node role)
                (when-not (local-shadow? ctx node) (emit :call ctx node role)))
              (if (and (= "raise" (:name node)) (nil? (:obj node)))
                (let [arg (first (:args node))
                      raised {:rel :raises :rule :raised-constant}]
                  (cond
                    (= :path (:t arg)) (walk ctx arg raised)
                    (and (= :call (:t arg)) (= "new" (:name arg)) (scope/path-node (:obj arg)))
                    (walk ctx arg raised)
                    :else (walk ctx arg nil))
                  (doseq [a (rest (:args node))] (visit ctx a))
                  (fields ctx node #{:args}))
                (do (when-let [object (:obj node)] (role-path walk ctx object role))
                    (fields (if (and (or (nil? (:obj node)) (scope/path-node (:obj node)))
                                    (or (seq (:args node)) (seq (:named-args node)) (:block node)))
                             (update ctx :macro-arguments (fnil conj []) [ctx node])
                             ctx)
                           node #{:obj}))))
            (walk [ctx original role]
              (when original
                (let [node (scope/declaration original)
                      rows (by-anchor (node-key original))
                      row (first rows)
                      ctx (cond-> ctx row (assoc :from (:id row)))]
                  (case (:t node)
                    :require (when row (emit :import ctx node nil))
                    :path (emit :path ctx node role)
                    (:instance-var :class-var) (emit :field ctx node role)
                    (:include :extend)
                    (let [mode (if (= :extend (:t node)) :class :instance)]
                      (if (and (= :extend (:t node)) (= :self (get-in node [:name :t])) (seq (:owner ctx)))
                        (emit :extend-self ctx node nil)
                        (role-path walk ctx (:name node)
                                   (when (seq (:owner ctx))
                                     {:rel :inherits :rule (:t node) :mode mode :owner (:owner ctx)
                                      :from (:type-id ctx)}))))
                    (:class-def :module-def :lib-def :enum-def :c-struct-or-union-def)
                    (when row (type-body ctx node row))
                    (:def :fun-def)
                    (let [method (cond-> (update ctx :type-vars into (:free-vars node))
                                   row (assoc :owner (:owner row) :mode (:mode row) :method row
                                              :parameters #{} :local-scopes [])
                                   true (assoc :runtime? true)
                                   true (open-locals node))]
                      (when (scope/path-node (:receiver node)) (visit ctx (:receiver node)))
                      (fields method node #{:receiver}))
                    :macro (fields (open-locals ctx node) node #{:body})
                    (:block :rescue) (fields (open-locals ctx node) node #{})
                    :call (if row (declaration-call ctx node row) (call ctx node role))
                    :proc-pointer (do (emit :proc-pointer ctx node nil) (fields ctx node #{}))
                    (:alias :annotation-def :type-def) (fields ctx node #{:name})
                    :assign (fields ctx node (if (or (:path row) (:field row)) #{:target} #{}))
                    :type-declaration (fields ctx node (if (:field row) #{:var} #{}))
                    :op-assign (do (emit :operator ctx node role) (fields ctx node #{}))
                    (fields ctx node #{})))))]
      (walk {:file file :owner [] :scopes [] :mode :instance :type-vars #{}
             :parameters #{} :local-scopes [(locals-in ast)]} ast nil)
      (persistent! @events))))

(defn- inheritance
  "Resolve written ancestry to dispatch pairs, repeating for ancestor-qualified names."
  [catalog events]
  (let [relations (filter #(= :inherits (get-in % [:role :rel])) events)
        extensions (into {} (keep (fn [{:keys [event ctx]}]
                                     (when (= event :extend-self)
                                       (let [owner (:owner ctx)] [[owner :class] [[owner :instance]]])))) events)]
    (loop [parents extensions n 0]
      (let [next-parents
            (reduce (fn [out {:keys [ctx node role]}]
                      (let [current (assoc catalog :parents parents)
                            {:keys [owner mode rule]} role
                            target (scope/resolve-type current ctx node)
                            path (:path target)
                            pairs (case mode :both [[:instance :instance] [:class :class]]
                                             :instance [[:instance :instance]]
                                             :class [[:class :instance]])]
                        (if (and (:type? target) (not= path owner))
                          (reduce (fn [out [from-mode to-mode]]
                                    (let [parent [path to-mode]]
                                      (update out [owner from-mode]
                                              (fn [xs] (if (= :superclass rule)
                                                          (vec (distinct (conj (vec xs) parent)))
                                                          (vec (distinct (cons parent xs))))))))
                                  out pairs)
                          out))) extensions relations)]
        (if (or (= next-parents parents) (>= n (count relations)))
          next-parents
          (recur next-parents (inc n)))))))

(defn- ancestry-events
  "Read the structural ancestry headers without traversing method bodies."
  [rows]
  (mapcat
   (fn [{:keys [path node lexical-owner type-vars] :as row}]
     (when (and path (containers (:t node)))
       (let [outer (assoc row :owner lexical-owner :type-vars (into type-vars (:type-vars node)))
             inner (assoc outer :owner path)
             relation (fn [ctx target rule mode]
                        (when-let [p (scope/path-node target)]
                          {:ctx ctx :node p :role {:rel :inherits :rule rule :mode mode :owner path}}))]
         (into (cond-> [] (:superclass node) (conj (relation outer (:superclass node) :superclass :both)))
               (keep (fn [original]
                       (let [{:keys [t name]} (scope/declaration original)]
                         (case t
                           :include (relation inner name :include :instance)
                           :extend (if (= :self (:t name))
                                     {:event :extend-self :ctx inner}
                                     (relation inner name :extend :class))
                           nil)))) (body-expressions node))))) rows))

(defn- type-target
  "Resolve a dispatch target while leaving written constant evidence intact."
  [catalog ctx node]
  (scope/resolve-type catalog ctx node))

(defn- constructors
  "Use generated and written new overloads, without crossing a nearer initialize owner."
  [{:keys [methods parents] :as catalog} {:keys [owner] :as ctx} target call]
  (let [tiers (scope/dispatch-tiers parents owner :class false)
        family (some (fn [[p _]] (not-empty (get methods [p :instance "initialize"]))) tiers)
        barrier (:owner (first family))
        prefix (take-while #(not= barrier (first %)) tiers)
        tiers (if barrier (concat prefix [[barrier :class]]) tiers)
        result (scope/method-targets catalog (assoc ctx :tiers tiers :generated-at [barrier :class]
                                                        :generated family) :class "new" call)]
    (or result (when (and (not barrier) (not (:implicit? target))
                          (not-any? #(get methods [(first %) (second %) "new"]) tiers))
                 {:rows [(assoc target :call-rule :implicit-constructor)]}))))

(defn- resolve-call
  "Resolve a Crystal call with macro precedence and ordered method fallback."
  [catalog ctx {:keys [name obj global] :as call} unknown?]
  (let [{:keys [owner mode]} ctx
        target (when (scope/path-node obj) (type-target catalog ctx obj))
        receiver (cond
                   global (assoc ctx :owner [] :mode :instance)
                   (nil? obj) (assoc ctx :program? true)
                   target (assoc ctx :owner (:path target) :mode :class :caller owner :explicit? true))
        macro (when (and receiver (contains? (:macro-names catalog) name) (not= :proc-pointer (:t call)))
                (scope/macro-target catalog (cond-> receiver (not (:runtime? ctx))
                                             (assoc :declaration-position (:span call))) call))
        direct-rule (cond global :top-level-call (nil? obj) :bare-call target :constant-call :else :self-call)
        retag (fn [hit]
                (when hit
                  (update hit :rows (fn [rows]
                                      (mapv #(if (= :direct-call (:call-rule %))
                                               (assoc % :call-rule direct-rule) %) rows)))))]
    (cond
      (seq (:rows macro)) (assoc macro :rule :macro-call)
      (= :builtin macro) nil
      receiver
      (retag (if (and target (= "new" name))
               (constructors catalog receiver target call)
               (scope/method-targets catalog receiver (:mode receiver) name call)))
      (and (= :var (:t obj)) (= "self" (:name obj)))
      (retag (when (seq owner) (scope/method-targets catalog ctx mode name call)))
      unknown?
      {:rule :unknown-receiver
       :rows (filterv #(scope/compatible-arity? (:shape %) call) (get-in catalog [:receiver-methods name]))})))

(defn- import-targets
  "Resolve explicit relative Crystal requires using indexed paths only."
  [files ^String source ^String req]
  (when (and (string? req) (re-find #"^\.\.?/" req))
    (try
      (let [base (.getParent (Paths/get (str "/" source) (make-array String 0)))
            sentinel (Paths/get "/ROOT" (make-array String 0))
            target (.normalize (.resolve (Paths/get (str "/ROOT" base) (make-array String 0)) req))
            components (concat (rest (str/split (str base) #"/")) (str/split req #"/"))
            levels (reductions (fn [n x] (case x ("" ".") n ".." (dec n) (inc n))) 0 components)]
        (when (and (.startsWith target sentinel) (every? #(<= 0 %) levels))
          (let [rel (str/replace (str (.relativize sentinel target)) "\\" "/")
                directory (str/replace rel #"(?:^|/)\*\*?$" "")]
            (if (not= rel directory)
              (let [prefix (if (empty? directory) "" (str directory "/"))
                    recursive? (str/ends-with? rel "**")]
                (filter #(and (not= source %) (str/starts-with? % prefix)
                              (or recursive? (not (str/includes? (subs % (count prefix)) "/")))) files))
              (let [stem (str/replace rel #"\.cr$" "")
                    nested (str rel "/" (last (str/split stem #"/")) ".cr")
                    names (set files)]
                (when-let [found (some names [(str stem ".cr") nested])] [found]))))))
      (catch InvalidPathException _ nil))))

(defn- loader-targets
  "Resolve relative requires, and plain paths only in the installed compiler source."
  [files compiler-source? file req]
  (when (and (string? req) (not (str/blank? req)) (not (str/starts-with? req "/")))
    (cond
      (re-find #"^\.\.?/" req) (import-targets files file req)
      compiler-source? (import-targets files "_" (str "./" req)))))

(defn- file-loaders
  "Propagate transitive loader membership once, using BitSets and a work queue."
  [files rows compiler-source?]
  (let [file-numbers (zipmap files (range))
        readers (mapv (fn [i] (doto (BitSet. (count files)) (.set (int i)))) (range (count files)))
        deps (reduce (fn [acc {:keys [file node kind]}]
                       (if (= :require kind)
                         (update acc (file-numbers file) (fnil into #{})
                                 (keep file-numbers (loader-targets files compiler-source? file (:string node))))
                         acc)) {} rows)
        queue (ArrayDeque. ^java.util.Collection (vec (sort (keys deps))))
        queued (doto (BitSet. (count files)) (#(doseq [i (keys deps)] (.set ^BitSet % (int i)))))]
    (loop []
      (when-let [source (.poll queue)]
        (.clear queued (int source))
        (doseq [target (deps source)]
          (let [^BitSet target-set (readers target)
                before (.cardinality target-set)]
            (.or target-set ^BitSet (readers source))
            (when (and (not= before (.cardinality target-set))
                       (contains? deps target) (not (.get queued (int target))))
              (.set queued (int target))
              (.add queue target))))
        (recur)))
    (zipmap files readers)))

(defn- co-loaded?
  "Whether some indexed entry point loads both files."
  [loaders a b]
  (or (= a b)
      (let [^BitSet left (get loaders a), ^BitSet right (get loaders b)]
        (and left right (.intersects left right)))))

(defn- loader-confidence
  "Do not promote an edge across files with no common indexed loader."
  [loaders {:keys [file target-file target-files] :as occurrence}]
  (if (and target-file (not (co-loaded? loaders file target-file))
           (not-any? #(co-loaded? loaders file %) target-files)
           (> (:confidence occurrence) (confidence :unconnected-files)))
    (assoc occurrence :rule :unconnected-files :confidence (confidence :unconnected-files))
    occurrence))

(defn- evidence
  "Represent one resolved target and its source token, if available."
  [event row rel rule span ambiguous?]
  (let [{:keys [ctx node role]} event
        scale (confidence rule)
        score (if ambiguous? (min scale (confidence :overload)) scale)]
    {:from (or (:from role) (:from ctx)) :file (:file ctx) :to (:id row)
     :target-file (:file row) :node node :rel rel :rule rule :confidence score :site span
     :line (or (first span) (first (:span node)))}))

(defn- preferred-rows
  "Order declarations of one constant by how plausibly the using file denotes them.
   First those some entry point loads together with the file, then for a value
   the one in the file itself, and a spec's declaration after the application's."
  [loaders {:keys [file]} rows]
  (if (next rows)
    (sort-by (fn [{:keys [type? test] declared :file}]
               [(not (co-loaded? loaders file declared))
                (not (or type? (= file declared)))
                (boolean test)])
             rows)
    rows))

(defn- alternatives
  "Count the values one use can denote. A program defines a constant once, so a
   declaration that no entry point loads together with the use is not one of
   them, unless none is loaded together with it."
  [loaders {:keys [file]} rows]
  (let [loaded (count (filter #(co-loaded? loaders file (:file %)) rows))]
    (if (zero? loaded) (count rows) loaded)))

(defn- path-evidence
  "Resolve written path tokens; openings of one indexed type are not alternatives.
   Undeclared modules take part in the lookup but have nothing to point at."
  [catalog loaders lines {:keys [ctx role node] :as event} for-refs?]
  (let [steps (if-let [owner (:written-owner role)]
                (let [start (- (count owner) (inc (count (:names node))))]
                  (mapv (fn [n]
                          {:rows (get-in catalog [:constants (subvec owner 0 n)])
                           :rule :qualified-constant})
                        (range (inc start) (count owner))))
                (scope/resolve-path catalog ctx node))
        n (dec (count (:names node)))
        tokens (path-tokens node lines)]
    (mapcat (fn [i {:keys [rows rule]}]
              (when-let [token (get tokens i)]
                (let [rows (preferred-rows loaders ctx (remove :implicit? rows))
                      leaf? (= i n)
                      rel (or (when leaf? (:rel role)) :usage)
                      type? (and (seq rows) (every? :type? rows))
                      ambiguous? (and (not type?) (> (alternatives loaders ctx rows) 1))
                      rule (or (when leaf? (:rule role)) rule)
                      candidates (if for-refs? rows (take 1 rows))]
                  (for [row candidates :when (or (not (#{:inherits :raises} rel)) (:type? row))]
                    (cond-> (evidence event row rel rule token ambiguous?)
                      type? (assoc :target-files (distinct (map :file rows)))))))) (range) steps)))

(defn- field-evidence
  "Resolve field storage and mark shared accessors as ambiguous."
  [{:keys [fields parents]} lines {:keys [ctx node] :as event}]
  (let [{:keys [owner]} ctx
        {:keys [t name span]} node
        steps (cons [owner :instance] (scope/ancestors parents [owner :instance]))
        rows (into [] (mapcat (fn [[path _]]
                               (filter #(or (= path owner) (= :accessor (:kind %)))
                                       (get fields [path t name])))) steps)
        ambiguous? (< 1 (count (filter #(= :accessor (:kind %)) rows)))]
    (for [row rows
          :let [stem (if (= :accessor (:kind row)) (:name row) name)
                offset (- (count name) (count stem))
                site (when (second span) (token-at lines [(first span) (+ (second span) offset)] stem))
                rule (if (= (first (:field row)) owner) :accessor-field :inherited-accessor-field)]]
      (evidence event row :usage rule site ambiguous?))))

(defn rename-name
  "Return the written rename token for one declaration, not its qualified ID."
  [row]
  (or (:rename-name row) (:name row)))

(defn- pointer-span
  "Locate the written proc pointer name after its receiver or arrow."
  [lines {:keys [span obj global name]}]
  (let [[l c e z] (:span obj)
        [nl nc] span
        line (or e l nl)
        col (if obj (or z c) (when nc (+ nc 2 (if global 2 0))))
        text (get lines (some-> line dec))
        head (when (and text col (<= 1 col (inc (count text))))
               (re-find (if obj #"^\s*\.\s*" #"^\s*") (subs text (dec col))))]
    (when head (token-at lines [line (+ col (count head))] name))))

(defn- written-call-span
  "Locate parser-supplied call names or the opening bracket of indexing syntax."
  [lines {:keys [obj args-in-brackets span name-span t] :as call}]
  (or name-span
      (when (= :proc-pointer t) (pointer-span lines call))
      (when args-in-brackets
        (let [[l c e z] (:span obj)
              [nl nc] span
              line (or e l nl)
              from (or z c nc)
              text (get lines (some-> line dec))
              bracket (when (and text from) (.indexOf ^String text "[" (int (dec from))))]
          (when (and bracket (not (neg? bracket))) [line (inc bracket) (+ bracket 2)])))))

(defn- call-evidence
  "Resolve written calls; keep implicit spellings separate from spliceable sites."
  [catalog lines {:keys [ctx node] :as event} for-refs?]
  (let [{:keys [rows rule]} (resolve-call catalog ctx node for-refs?)
        raw (written-call-span lines node)
        ambiguous? (or (> (count rows) 1) (contains? (:template-methods catalog) (:name node)))
        hit (fn [row rule]
              (let [written (rename-name row)
                    exact (when (or (= written (:name node))
                                    (and (or (:rename-name row) (= :accessor (:kind row)))
                                         (str/starts-with? (:name node) written)))
                            (token-at lines raw written))]
                (cond-> (evidence event row :calls rule (or exact raw) ambiguous?)
                  (not exact) (assoc :indirect? true))))]
    (concat (map #(hit % (or (:call-rule %) rule)) rows)
            (when-let [operator (and for-refs? ({"!=" "==", "!~" "=~"} (:name node)))]
              (let [alias (resolve-call catalog ctx (assoc node :name operator) true)]
                (map #(assoc (hit % :implicit-operator) :indirect? true) (:rows alias)))))))

(defn- op-assign-evidence
  "Report operator assignment as an indirect operator use, not a plain splice."
  [catalog {:keys [node ctx] :as event}]
  (let [target (:target node)
        receiver (when (= :instance-var (:t target)) nil)
        pseudo {:name (:op node) :obj (or receiver target) :args [(:value node)]}
        {:keys [rows]} (resolve-call catalog ctx pseudo true)
        [l c e] (:name-span node)]
    (when (and l c e)
      (map #(assoc (evidence event % :calls :implicit-operator [l c (inc e)] true) :indirect? true) rows))))

(defn- restriction-shape
  "Compare signature syntax without source coordinates, docs or parameter names."
  [node]
  (cond
    (map? node) (into {} (map (fn [[k v]] [k (restriction-shape v)])) (dissoc node :span :name-span :doc :visibility))
    (sequential? node) (mapv restriction-shape node)
    :else node))

(defn- method-signature
  "The written overload key, independent of positional parameter names."
  [{:keys [node shape]}]
  (let [{:keys [args splat-index double-splat block-arg]} node]
    [splat-index (mapv #(restriction-shape (:restriction %)) args)
     (when splat-index (->> (drop (inc splat-index) args)
                           (remove #(contains? % :default-value)) (map :external-name) sort vec))
     (boolean double-splat) (:block-required? shape) (restriction-shape (:restriction block-arg))]))

(defn- forwarded-call
  "Model the arguments forwarded by unparenthesized super or previous_def."
  [method call]
  (if (some call [:has-parentheses :args :named-args])
    call
    (let [{:keys [args splat-index double-splat block-arg]} (:node method)
          params (mapv #(assoc % :t :var) args)]
      (cond-> (assoc call :args (if splat-index
                                  (conj (subvec params 0 splat-index) {:t :splat}) params))
        splat-index (assoc :named-args (mapv #(assoc % :name (:external-name %))
                                           (drop (inc splat-index) params)))
        double-splat (update :named-args (fnil conj []) {:t :double-splat})
        (or block-arg (get-in method [:shape :block-required?]))
        (assoc :block-arg {:t :var})))))

(defn- previous-methods
  "Find the earlier overwritten overload; cross-file order remains uncertain."
  [catalog {:keys [id owner mode name file line] :as method}]
  (let [signature (method-signature method)
        rows (filter #(and (not= id (:id %)) (= signature (method-signature %)))
                     (get-in catalog [:methods [owner mode name]]))
        same-file (filter #(and (= file (:file %)) (<= (:line %) line)
                                (neg? (compare (:anchor %) (:anchor method)))) rows)]
    (or (some->> same-file seq last vector) (remove #(= file (:file %)) rows))))

(defn- implicit-call-evidence
  "Resolve language-defined method calls whose spelling is not the method name."
  [catalog lines {:keys [ctx node] :as event}]
  (let [{:keys [method owner mode]} ctx
        call (forwarded-call method node)
        super? (= "super" (:name node))
        rows (if super?
               (:rows (scope/method-targets catalog (assoc ctx :tiers (scope/ancestors (:parents catalog) [owner mode]))
                                            mode (:name method) call))
               (filter #(scope/compatible-arity? (:shape %) call) (previous-methods catalog method)))
        rule (if super? :super-call :previous-definition)
        token (written-call-span lines node)]
    (map #(assoc (evidence event % :calls rule token (> (count rows) 1)) :indirect? true) rows)))

(defn- macro-argument?
  "Whether an occurrence belongs to syntax passed unevaluated to a macro."
  [catalog guards]
  (boolean
   (some (fn [[ctx call]]
           (when (contains? (:macro-names catalog) (:name call))
             (let [obj (:obj call)
                   target (when obj (type-target catalog ctx obj))
                   receiver (cond
                              (:global call) (assoc ctx :owner [] :mode :instance)
                              (nil? obj) (assoc ctx :program? true)
                              target (assoc ctx :owner (:path target) :mode :class :explicit? true))]
               (and receiver (seq (:rows (scope/macro-target catalog
                                                               (cond-> receiver (not (:runtime? ctx))
                                                                 (assoc :declaration-position (:span call))) call))))))) guards)))

(defn- event-evidence
  "Resolve a syntax event and grade cross-file evidence by common load paths."
  [{:keys [catalog files file-lines loaders]} {:keys [event ctx node] :as occurrence} for-refs?]
  (when-not (macro-argument? catalog (:macro-arguments ctx))
    (let [lines (file-lines (:file ctx))]
      (map #(loader-confidence loaders %)
           (case event
             :path (path-evidence catalog loaders lines occurrence for-refs?)
             (:call :proc-pointer) (call-evidence catalog lines occurrence for-refs?)
             :implicit-method (implicit-call-evidence catalog lines occurrence)
             :field (field-evidence catalog lines occurrence)
             :operator (when for-refs? (op-assign-evidence catalog occurrence))
             :import (when-not for-refs?
                       (map (fn [file]
                              (evidence occurrence {:id (files file)} :imports :relative-import nil false))
                            (import-targets (keys files) (:file ctx) (:string node))))
             nil)))))

(defn- standard-sources
  "Locate the compiler's installed macro files by real path, not by user filenames."
  [root files opts]
  (when (and (identical? (:port opts) crystalast/default-port)
             (some #{"macros.cr" "object/properties.cr"} files))
    (let [binary (:binary (crystal/resolution))
          empty-path (make-array String 0)]
      (try
        (let [executable (real-path (Paths/get binary empty-path))
              installation (.getParent (.getParent executable))
              bundled (.resolve installation "share/crystal/src")
              shared (.resolve installation "lib/crystal/src")
              root (real-path (Paths/get (str root) empty-path))]
          (when (some #(and (Files/isDirectory ^Path % (make-array LinkOption 0))
                            (= root (real-path %))) [bundled shared])
            #{"macros.cr" "object/properties.cr"}))
        (catch IOException _ nil)
        (catch InvalidPathException _ nil)))))

(defn- stock-macro?
  "Whether a macro comes from the compiler's own matching declaration file and owner."
  [stock-files {:keys [file owner name]}]
  (and (contains? stock-files file)
       (if (= "record" name)
         (and (= "macros.cr" file) (empty? owner))
         (and (= "object/properties.cr" file) (= ["Object"] owner)))))

(defn- declaration-macro-row?
  "Keep generated rows only when a stock declaration macro won lookup."
  [catalog stock-files {:keys [node lexical-owner kind] :as row}]
  (if (#{:record :accessor} kind)
    (declaration-macro/declaration-call?
     node
     (fn [_]
       (let [target (scope/macro-target
                     (assoc catalog :implicit-property? (= :accessor kind))
                     (assoc row :owner lexical-owner :mode :class :program? true
                                :declaration-position (:span node)) node)]
         (or (= :blocked target)
             (some (fn [candidate]
                     (and (not (stock-macro? stock-files candidate))
                          (or (seq (:owner candidate)) (not= :record kind)
                              (let [{:keys [splat-index args double-splat]} (:node candidate)]
                                (and (= 1 splat-index) (= 2 (count args)) double-splat
                                     (= "__name" (:external-name (first args))))))))
                   (:rows target))))))
    true))

(defn- relocated-openings
  "Group alias-backed container openings by their file and source anchor."
  [catalog rows]
  (reduce (fn [out {:keys [node file anchor lexical-owner path] :as row}]
            (if-let [opened (when (and (containers (:t node)) (scope/path-node (:name node)))
                              (scope/reopened-path catalog (assoc row :owner lexical-owner) (:name node)))]
              (if (= opened path) out (assoc-in out [file anchor] opened))
              out)) {} rows))

(defn analysis-data
  "Prepare the shared syntax inventory and resolution catalog for a root."
  [root opts]
  (let [opts (update opts :port #(or % crystalast/default-port))
        {:keys [files] :as result} (load-files root opts)]
    (if (:error result)
      result
      (let [good (remove :error files)
            written (mapv #(file-rows % nil) good)
            openings (let [all (into [] cat written)] (relocated-openings (catalog all) all))
            candidates (->> (mapcat (fn [file rows]
                                      (if-let [moves (openings (:file file))] (file-rows file moves) rows)) good written)
                            vec resolve-method-owners)
            preliminary (catalog (remove #(#{:accessor :record} (:kind %)) candidates))
            preliminary (assoc preliminary :parents (inheritance preliminary (ancestry-events candidates)))
            names (mapv :file files)
            stock-files (standard-sources root names opts)
            rows (->> candidates (filter #(declaration-macro-row? preliminary stock-files %)) vec ids/assign attach-parents)
            by-file (group-by :file rows)
            events (into [] (comp (remove :error) (mapcat #(syntax-events % (by-file (:file %))))) files)
            catalog (catalog rows)]
        {:root (str root) :rows rows :events events
         :catalog (assoc catalog :parents (inheritance catalog events)
                                 :template-methods (into #{} (comp (keep :ast) (mapcat occurrences/template-method-names)) files))
         :loaders (file-loaders names rows (boolean stock-files))
         :file-lines (into {} (map (juxt :file :lines)) files)
         :file-asts (into {} (keep #(when (:ast %) [(:file %) (:ast %)])) files)
         :files (into (sorted-map) (map (juxt :file :module)) files)
         :packages (mapv package-row files)
         :errors (into [] (comp (filter :error) (map failure-text)) files)}))))

(defn type-openings
  "Return the declarations of the same type, keeping separate private file types apart."
  [{:keys [catalog]} {:keys [path type? label exported file] :as row}]
  (if type?
    (filter #(and (:type? %) (= label (:label %)) (= exported (:exported %))
                  (= (rename-name row) (rename-name %))
                  (or (seq (pop path)) exported (= file (:file %))))
            (get-in catalog [:constants path]))
    [row]))

(defn- underscored
  "Convert an enum constant to Crystal's lowercase underscore spelling."
  [s]
  (-> s (str/replace #"([\p{Lu}\p{N}])(\p{Lu}\p{Ll})" "$1_$2")
      (str/replace #"([\p{Ll}\p{N}])(\p{Lu})" "$1_$2")
      str/lower-case))

(defn generated-spellings
  "Disclose generated names that change when an enum member is renamed."
  [{:keys [kind name]}]
  (when (= :enum-member kind)
    (let [stem (underscored name)]
      [{:name (str stem "?") :rule :enum-predicate :kinds #{:call :proc-pointer :responds-to}}
       {:name stem :rule :enum-symbol :kinds #{:symbol-literal}}])))

(defn related-methods
  "Name related methods whose inheritance or shared storage makes rename unsafe."
  [{:keys [catalog]} {:keys [id owner mode kind name method-names field]}]
  (let [{:keys [methods parents fields]} catalog
        names (or (seq (map first method-names)) [name])
        start [owner mode]
        inherits? (fn [child ancestor] (some #{ancestor} (scope/ancestors parents child)))
        by-name (when (and (seq owner) (#{:class :instance} mode))
                  (->> (mapcat #(get-in catalog [:receiver-methods %]) names)
                       (keep (fn [{other-id :id other-owner :owner other-mode :mode}]
                               (let [other [other-owner other-mode]]
                                 (when (not= owner other-owner)
                                   (cond (inherits? other start) ["Possible overriding method: " other-id]
                                         (inherits? start other) ["Possible overridden method: " other-id])))))))
        by-field (when (= :accessor kind)
                   (for [row (get fields field) :when (and (= :accessor (:kind row)) (not= id (:id row)))]
                     ["Accessor shares backing storage with: " (:id row)]))]
    (->> (concat by-name by-field) (map (partial apply str)) distinct sort vec)))

(defn reference-evidence
  "Resolve one pass of references; identify exact sites attributed elsewhere."
  [data ids name]
  (let [matches? (fn [{:keys [file site]}]
                   (when-let [[l c e] site]
                     (= name (text-between (get-in data [:file-lines file]) [l c l e]))))]
    (reduce (fn [out evidence]
              (if (contains? ids (:to evidence))
                (update out :uses conj evidence)
                (if (and (not (:indirect? evidence)) (>= (:confidence evidence) 0.8) (matches? evidence))
                  (update out :attributed conj [(:file evidence) (:site evidence)])
                  out)))
            {:uses [] :attributed #{}}
            (mapcat #(event-evidence data % true) (:events data)))))

(defn- index-edges
  "Return distinct, stably ordered edges whose sources are indexed declarations."
  [{:keys [rows events] :as data}]
  (let [types (into #{} (comp (filter :type?) (map :id)) rows)
        methods (keep (fn [{:keys [label parent id line]}]
                        (when (and (types parent) (= label "Method"))
                          {:from parent :to id :line line :rel :defines-method
                           :rule :lexical-parent :confidence (confidence :lexical-parent)})) rows)]
    (->> events (mapcat #(event-evidence data % false))
         (keep (fn [edge]
                 (when (:from edge)
                   (cond-> (select-keys edge [:from :to :rel :rule :confidence])
                     (pos-int? (:line edge)) (assoc :line (:line edge))))))
         (concat methods) distinct
         (sort-by (juxt :from :line :rel :to :rule)) vec)))

(defn- public-node
  "Project a row for a host. :name is the part of :id after :module, qualified
   by the receiver and numbered for overloads, so a host that stores a node
   under module and name gives each declaration its own address."
  [{:keys [id module] :as row}]
  (assoc (select-keys row public-node-keys) :name (subs id (inc (count module)))))

(defn index-module
  "Index a Crystal root, or answer a cheap `{:available? bool}` with :probe?.
   Every node's :id is its :module, a slash, and its :name.
   Opts may inject a parser port. Batch and root failures are refusals; a
   syntax error affects only the declarations and relations of its file.
   Surviving overloads matched only by call shape are alternatives at 0.55,
   not claims that every candidate is a dispatch target. Overloads defined
   entirely outside the indexed root cannot be discovered."
  [root opts]
  (if (:probe? opts)
    {:available? (boolean (port/available? (or (:port opts) crystalast/default-port)))}
    (let [{:keys [root rows packages errors] :as data} (analysis-data root opts)]
      (if (:error data)
        data
        (let [nodes (mapv public-node rows)
              edges (index-edges data)]
          {:root root :language :crystal :packages packages :nodes nodes :edges edges :errors errors
           :stats {:files (count packages) :nodes (count nodes) :edges (count edges) :errors (count errors)}})))))
