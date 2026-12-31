;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.check
  "The ordered Crystal format, syntax, build and specification gates."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape-crystal.calc.shard :as shard]
            [hive-shape-crystal.crystalcmd :as cmd]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.spec-runner :as spec-runner])
  (:import (java.nio.file Files LinkOption NoSuchFileException Path)
           (java.nio.file.attribute BasicFileAttributes)))

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- discovered-entry
  "Classify one wildcard entry, following it for file/directory type only."
  [^Path root ^Path path spec? literal-root?]
  (let [name (str (.getFileName path))
        relative (str (.relativize root path))
        source? (str/ends-with? name ".cr")
        spec-entry? (and spec? (str/ends-with? name "_spec.cr"))
        link? (Files/isSymbolicLink path)]
    (when-not (and spec? (not literal-root?) (str/starts-with? name "."))
      (try
        (let [^BasicFileAttributes attrs (Files/readAttributes path BasicFileAttributes (make-array LinkOption 0))]
          (cond
            (.isDirectory attrs) {:directory? (or literal-root? (not (and spec? link?)))
                                  :spec-entry? spec-entry?}
            (and (not literal-root?) source?)
            (if (.isRegularFile attrs)
              {:file relative :spec-entry? spec-entry?}
              {:error :crystal/source-file :reason (str "Not a regular Crystal source file: " relative)})))
        (catch NoSuchFileException _
          (when (and link? (or literal-root? source?))
            {:error :crystal/broken-link :reason (str "Broken source link: " relative)}))
        (catch java.io.IOException ex
          {:error :crystal/source-file :reason (str "Cannot inspect " relative ": " (ex-message ex))})))))

(defn- directory-children
  "Snapshot child paths before descending, retaining Crystal's native glob order."
  [^Path path]
  (with-open [children (Files/list path)]
    (vec (iterator-seq (.iterator children)))))

(defn- source-files
  "Discover src like a recursive require and spec like Crystal's spec glob."
  [^Path root ^String name]
  (let [spec? (= name "spec")]
    (letfn [(visit [found ^Path path ancestors literal-root?]
              (let [{:keys [error directory? file spec-entry?] :as entry}
                    (discovered-entry root path spec? literal-root?)]
                (if error
                  entry
                  (let [found (cond-> found
                                file (update :files conj file)
                                spec-entry? (update :spec-paths conj (str (.relativize root path))))]
                    (if-not directory?
                      found
                      (let [real (.toRealPath path (make-array LinkOption 0))]
                        (if (ancestors real)
                          {:error :crystal/link-cycle
                           :reason (str "Recursive source link: " (.relativize root path))}
                          (let [lineage (conj ancestors real)]
                            (reduce (fn [acc child]
                                      (let [result (visit acc child lineage false)]
                                        (if (:error result) (reduced result) result)))
                                    found (directory-children path))))))))))]
      (let [answer (visit {:files [] :spec-paths []} (.resolve root name) #{} true)]
        (if (:error answer) answer (update answer :files #(vec (sort %))))))))

(defn- failed-run
  "Convert a boundary refusal into a named gate result with diagnostic output."
  [gate {:keys [error reason stdout stderr line]}]
  (cond-> {:gate gate :ok false :error error
           :output (str/join "\n" (distinct (remove str/blank? [(when reason (str (when line (str "line " line ": ")) reason)) stdout stderr])))}
    line (assoc :line line)))

(defn- skipped-run
  "Record a non-failing gate that had nothing to run."
  [gate output]
  {:gate gate :ok true :skipped? true :output output})

(defn- process-result
  "Convert a subprocess exchange into a gate record with output and exit status."
  [gate {:keys [ok stderr exit] :as answer}]
  (if (:error answer)
    (cond-> (failed-run gate answer) (some? exit) (assoc :exit exit))
    (cond-> {:gate gate :ok true}
      (or (not (str/blank? ok)) (not (str/blank? stderr)))
      (assoc :output (str/join "\n" (remove str/blank? [ok stderr]))))))

(defn- command-run
  "Run a timed compiler command and translate its result into one gate record."
  [{:keys [run resolution root timeout-ms]} gate args]
  (process-result gate (run @resolution args {:dir (str root) :timeout-ms timeout-ms})))

(defn- format-run
  "Format-check all covered files, or record why nothing can be checked."
  [{:keys [files] :as ctx}]
  (if (seq files)
    (command-run ctx "format" (into ["tool" "format" "--check"]
                                    (map #(if (str/starts-with? % "-") (str "./" %) %) files)))
    (skipped-run "format" "No available Crystal source files to format")))

(defn- syntax-run
  "Parse every available covered file with the compiler helper."
  [{:keys [^Path root files provider]}]
  (if (seq files)
    (let [answers (port/asts-of-files provider (mapv #(str (.resolve root ^String %)) files))]
      (if (:error answers)
        (failed-run "syntax" answers)
        (if-let [{:keys [file line col reason] :as bad} (some #(when (:error %) %) answers)]
          (failed-run "syntax" (assoc bad :reason (str file (when line (str ":" line ":" col)) ": " reason)))
          {:gate "syntax" :ok true})))
    (skipped-run "syntax" "No available Crystal source files to parse")))

(defn- read-shard
  "Read the build fields of an optional top-level shard.yml."
  [^Path root]
  (let [file (.resolve root "shard.yml")]
    (try
      (cond
        (Files/isRegularFile file no-follow) (shard/read-shard (Files/readString file))
        (Files/notExists file no-follow) {:ok {}}
        :else {:error :crystal/shard :reason "shard.yml is not a readable regular file"})
      (catch java.io.IOException ex
        {:error :crystal/shard :reason (str "Cannot read shard.yml: " (ex-message ex))}))))

(defn- target-argument
  "Plan a target's build argument and include it in coverage only if it exists safely."
  [^Path root ^Path real-root source]
  (when (string? source)
    (try
      (let [path (.getPath (.getFileSystem root) ^String source (make-array String 0))
            resolved (.normalize (.resolve root path))]
        (when (and (not (.isAbsolute path)) (not= root resolved) (.startsWith resolved root))
          (let [relative (str (.relativize root resolved))
                real (try (.toRealPath resolved (make-array LinkOption 0))
                          (catch java.io.IOException _ nil))]
            (when (or (nil? real) (.startsWith ^Path real real-root))
              (cond-> {:arg (str "./" relative)}
                (and real (Files/isRegularFile real no-follow))
                (assoc :file relative))))))
      (catch java.nio.file.InvalidPathException _ nil))))

(defn- build-targets
  "Check each configured target (or the library entrypoint) and stop on failure."
  [ctx targets]
  (reduce (fn [runs {:keys [name path arg]}]
            (let [answer (if arg
                           (command-run ctx "build" ["build" "--no-codegen" arg])
                           (failed-run "build" {:error :crystal/shard
                                                :reason (str "Target path must be relative to and stay inside the module: " path)}))
                  runs (conj runs (assoc answer :target name))]
              (if (:ok answer) runs (reduced runs))))
          [] targets))

(defn- build-plan
  "Read the manifest once and compute the targets shared by coverage and build."
  [^Path root src main]
  (let [{:keys [ok] :as manifest} (read-shard root)
        {:keys [name targets dependencies?]} ok
        library (when name (str "src/" name ".cr"))
        explicit (if (some? main) [["main" main]] targets)]
    (if (:error manifest)
      {:failure manifest}
      (let [real-root (.toRealPath root (make-array LinkOption 0))]
        {:targets (if (seq explicit)
                    (mapv (fn [[label path]]
                            (merge {:name label :path path} (target-argument root real-root path)))
                          explicit)
                    (when (some #{library} src)
                      [{:name name :path library :arg (str "./" library)}]))
         :fallback src
         :dependencies? dependencies?}))))

(defn- build-runs
  "Run the recorded plan, reporting manifest and target errors at the build gate."
  [{:keys [^Path root] {:keys [failure targets fallback dependencies?]} :plan :as ctx}]
  (cond
    failure [(failed-run "build" failure)]
    (and dependencies? (not (Files/isDirectory (.resolve root "lib") (make-array LinkOption 0))))
    [(failed-run "build" {:error :crystal/missing-dependencies
                          :reason "Dependencies declared but lib/ is missing; run `shards install`"})]
    (seq targets) (build-targets ctx targets)
    (seq fallback) [(command-run ctx "build" (into ["build" "--no-codegen"] (map #(str "./" %) fallback)))]
    :else [(skipped-run "build" "No Crystal build roots")]))

(defn- spec-run
  "Run Crystal specs if its glob would find a candidate."
  [{:keys [spec-paths] :as ctx}]
  (if (seq spec-paths)
    (process-result "spec" (spec-runner/run-specs ctx spec-paths))
    (skipped-run "spec" "No *_spec.cr files under spec/; nothing to run")))

(defn- check-gates
  "Accumulate named results in cost order and stop at the first failed run."
  [ctx skip-tests?]
  (let [stages (cond-> [#(vector (format-run %)) #(vector (syntax-run %)) build-runs]
                 (not skip-tests?) (conj #(vector (spec-run %))))
        runs (reduce (fn [runs stage]
                       (let [answers (stage ctx) total (into runs answers)]
                         (if (every? :ok answers) total (reduced total))))
                     [] stages)]
    {:ok (every? :ok runs) :runs runs}))

(defn check-module
  "Check format and syntax for src/, spec/ and effective build roots, then build
   and run specs. Discovery follows Crystal's recursive require under src/ (including
   hidden entries and directory links) and its spec glob under spec/ (no hidden
   entries or nested directory links). File links are checked under their written
   paths even outside the module. Broken source links and traversal cycles refuse.
   Build roots come from :main, shard targets, an existing src/<name>.cr, or all
   discovered src files together, in order. Explicit roots must stay inside the
   module. Bad manifests and invalid roots fail at build; empty modules refuse
   :crystal/no-sources. Empty spec discovery is skipped; :skip-tests? omits spec.
   Each spec gate compiles a private executable and shares its timeout across
   compilation and execution. Stop on the first failure.
   Never install dependencies. Use :timeout-ms and :port, :resolve or :run
   to inject boundaries. The caller's changed-files subset is ignored."
  [root _files {:keys [port resolve run timeout-ms skip-tests? main]
                :or {port crystalast/default-port resolve cmd/resolution run cmd/run timeout-ms 120000}}]
  (try
    (let [root (.normalize (.toAbsolutePath (.toPath (io/file root))))]
      (if (Files/isDirectory root (make-array LinkOption 0))
        (let [src (source-files root "src")
              spec (when-not (:error src) (source-files root "spec"))]
          (if-let [failure (some #(when (:error %) %) [src spec])]
            {:ok false :runs [(failed-run "format" failure)]}
            (let [plan (build-plan root (:files src) main)
                  files (vec (distinct (concat (:files src) (:files spec) (keep :file (:targets plan)))))]
              (if (or (seq files) (and (not skip-tests?) (seq (:spec-paths spec)))
                      (:failure plan) (seq (:targets plan)))
                (check-gates {:root root :files files :spec-paths (:spec-paths spec) :plan plan
                              :provider port :run run :resolution (delay (resolve)) :timeout-ms timeout-ms}
                             skip-tests?)
                {:error :crystal/no-sources :reason "No Crystal files under src/ or spec/ and no build roots"}))))
        {:error :crystal/module :reason "Expected a Crystal module directory"}))
    (catch RuntimeException ex
      {:error :crystal/module :reason (or (ex-message ex) "Could not check the module")})
    (catch java.io.IOException ex
      {:error :crystal/module :reason (or (ex-message ex) "Could not read the module")})))
