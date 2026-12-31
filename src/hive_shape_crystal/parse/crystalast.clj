;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.parse.crystalast
  "The EDN transport and compiled-helper cache for the Crystal parser."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape.lang.toolchain :as toolchain]
            [hive-shape-crystal.crystalcmd :as cmd]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.resource :as resource])
  (:import (java.io PushbackReader StringReader)
           (java.nio.file CopyOption Files Path StandardCopyOption)
           (java.nio.file.attribute FileAttribute)))

(def ^:private helper-files
  "Ordered classpath resources that make up the helper program."
  ["main.cr" "wire.cr" "nodes.cr" "data.cr" "rebuild.cr"])

(defn- cache-root
  "Return the helper cache directory for this user."
  []
  (io/file (or (not-empty (System/getenv "XDG_CACHE_HOME"))
               (io/file (System/getProperty "user.home") ".cache"))
           "hive-shape-crystal"))

(defn- build!
  "Compile in a private directory and atomically install the resulting executable."
  [resolution ^Path cache ^Path target sources]
  (Files/createDirectories cache (make-array FileAttribute 0))
  (let [work (Files/createTempDirectory cache "build-" (make-array FileAttribute 0))
        binary (.resolve work "crystalast")]
    (try
      (doseq [[filename source] (map vector helper-files sources)]
        (spit (.toFile (.resolve work filename)) source :encoding "UTF-8"))
      (let [answer (cmd/run resolution ["build" "--no-color" (str (.resolve work "main.cr")) "-o" (str binary)]
                            {:timeout-ms 120000})]
        (cond
          (not (:error answer))
          (do (Files/move binary target (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE
                                                                StandardCopyOption/REPLACE_EXISTING]))
              {:ok (str target)})

          (= :crystal/non-zero (:error answer))
          (assoc answer :error :crystal/compile
                        :reason (str "Crystal could not build the parser helper: " (:reason answer)
                                     (when-not (str/blank? (:stdout answer))
                                       (str "\n" (:stdout answer)))))

          :else answer))
      (finally
        (doseq [f (reverse (file-seq (.toFile work)))]
          (Files/deleteIfExists (.toPath f)))))))

(defn- ensure-helper
  "Return the executable for these sources and the actual Crystal version banner."
  [resolve cache-dir artifacts]
  (try
    (let [resolution (resolve)
          f (io/file (:binary resolution))
          identity [resolution (.lastModified f) (.length f)]
          existing (get @artifacts identity)]
      (if (and existing (.canExecute (io/file existing)))
        {:ok existing}
        (locking artifacts
          (if-let [cached (some-> (get @artifacts identity) io/file)]
            (if (.canExecute cached)
              {:ok (str cached)}
              (do (swap! artifacts dissoc identity) (ensure-helper resolve cache-dir artifacts)))
            (let [version (cmd/run resolution ["--version"] {:timeout-ms 5000})]
              (if (:error version)
                version
                (let [sources (mapv #(resource/text (str "crystalast/" %)) helper-files)
                      digest (toolchain/helper-key sources (:ok version))
                      cache (.toPath (.getAbsoluteFile (io/file cache-dir digest)))
                      target (.resolve cache "crystalast")
                      answer (if (Files/isExecutable target)
                               {:ok (str target)}
                               (build! resolution cache target sources))]
                  (when-let [binary (:ok answer)] (swap! artifacts assoc identity binary))
                  answer)))))))
    (catch Exception ex
      {:error :crystal/cache :reason (str "Could not prepare the parser helper: " (ex-message ex))})))

(defn- ask
  "Run one helper command with an optional UTF-8 input."
  [resolve cache-dir artifacts command input timeout-ms]
  (let [{:keys [ok] :as helper} (ensure-helper resolve cache-dir artifacts)]
    (if (:error helper)
      helper
      (cmd/run {:binary ok :executable? true} [command] {:input input :timeout-ms timeout-ms}))))

(def ^:private max-wire-depth
  "Cap EDN map/vector nesting before the recursive reader. Corpus AST maxima:
   Invidious 68, Crystal 1.22.3 stdlib 46, excluding the wire envelope."
  161)

(defn- over-depth?
  "Measure nested wire collections without recursion or reading quoted text."
  [^String text]
  (let [n (.length text)]
    (loop [i 0 depth 0 quoted? false]
      (cond
        (> depth max-wire-depth) true
        (>= i n) false
        :else
        (let [ch (.charAt text i)]
          (cond
            (and quoted? (= ch \\)) (recur (+ i 2) depth true)
            (= ch \") (recur (inc i) depth (not quoted?))
            quoted? (recur (inc i) depth true)
            (#{\{ \[ \(} ch) (recur (inc i) (inc depth) false)
            (#{\} \] \)} ch) (recur (inc i) (dec depth) false)
            :else (recur (inc i) depth false)))))))

(defn- read-answer
  "Decode one complete EDN map, or return a wire refusal."
  [^String text file]
  (if (over-depth? text)
    (cond-> {:error :crystal/ast-depth
             :reason (str "Crystal syntax exceeds " (dec max-wire-depth) " nested collections")}
      file (assoc :file file))
    (try
      (with-open [r (PushbackReader. (StringReader. text))]
        (let [value (edn/read {:eof ::eof} r)]
          (if (and (map? value) (= ::eof (edn/read {:eof ::eof} r)))
            value
            {:error :crystal/wire :reason "Expected one EDN map from the parser helper"})))
      (catch Exception ex
        {:error :crystal/wire :reason (str "Invalid helper EDN: " (ex-message ex))}))))

(defn- request-one
  "Decode one EDN map or forward a process refusal."
  [run command input]
  (let [answer (run command input 30000)]
    (if (:error answer) answer (read-answer (:ok answer) nil))))

(defn- request-files
  "Request one EDN row per file and check the helper returned the requested paths."
  [run paths]
  (let [paths (mapv str paths)]
    (cond
      (empty? paths) []
      (some #(or (empty? %) (str/includes? % "\n") (str/includes? % "\r")) paths)
      {:error :crystal/path :reason "Batch paths must be nonempty and cannot contain line breaks"}
      :else
      (let [answer (run "ast-files" (str (str/join "\n" paths) "\n") 120000)]
        (if (:error answer)
          answer
          (let [lines (str/split (:ok answer) #"\n")
                rows (mapv read-answer lines paths)]
            (if (and (= (count lines) (count paths)) (= paths (mapv :file rows))) rows
                {:error :crystal/wire :reason "Parser helper did not return one EDN row per requested file"
                 :cause (first (filter #(nil? (:file %)) rows))})))))))

(defprotocol VocabularySource
  "The helper's reflected vocabulary, for compatibility checks."
  (vocabulary [provider] "Return the live helper vocabulary or a refusal."))

(defprotocol RenderSource
  "The compiler's AST-to-source printer."
  (render-of [provider node] "Return {:ok source} or a refusal for one reconstructed AST node."))

(defn adapter
  "Create a parser port. Pass :resolve and :cache-dir to supply a toolchain or cache."
  ([] (adapter {}))
  ([{:keys [resolve cache-dir] :or {resolve cmd/resolution}}]
   (let [run (partial ask resolve (or cache-dir (cache-root)) (atom {}))]
     (reify
       port/AstSource
       (available? [_] (boolean (:executable? (resolve))))
       (ast-of [_ source] (request-one run "ast" source))
       (asts-of-files [_ paths] (request-files run paths))
       (format-of [_ source] (request-one run "format" source))
       RenderSource
       (render-of [_ node] (request-one run "render" (binding [*print-length* nil *print-level* nil *print-meta* false *print-readably* true] (pr-str node))))
       VocabularySource
       (vocabulary [_] (request-one run "vocab" ""))))))

(def default-port
  "The parser port backed by the installed Crystal compiler."
  (adapter))
