;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.spec-runner
  "Compile and run Crystal's spec entrypoints without sharing a runnable binary."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File IOException)
           (java.nio.file FileVisitOption Files LinkOption Path)
           (java.nio.file.attribute FileAttribute)))

(defn- require-line
  "Encode a module-relative spec path as a literal Crystal require."
  [path]
  (let [path (if (= File/separator "\\") (str/replace path "\\" "/") path)]
    (str "require \"./"
         (str/replace path #"\\|\"|#(?=\{)|\p{Cc}"
                      (fn [s]
                        (if (Character/isISOControl (char (first s)))
                          (format "\\u%04x" (int (first s)))
                          (str "\\" s))))
         "\"")))

(defn- remove-work!
  "Delete the private executable directory, without walking symlinks."
  [^Path work]
  (with-open [paths (Files/walk work (make-array FileVisitOption 0))]
    (doseq [p (reverse (vec (iterator-seq (.iterator paths))))]
      (Files/deleteIfExists p))))

(defn- resolved-executable
  "Return the canonical path of the compiler already resolved by the checker."
  [binary]
  (try (str (.toRealPath (.toPath (io/file binary)) (make-array LinkOption 0)))
       (catch IOException _ binary)))

(defn- compiler-env
  "Provide the compiler path that the spec CLI exposes to compilation and runtime."
  [resolution]
  (if (some? (System/getenv "CRYSTAL_SPEC_COMPILER_BIN"))
    {}
    {"CRYSTAL_SPEC_COMPILER_BIN"
     (if-some [exec-path (System/getenv "CRYSTAL_EXEC_PATH")]
       (str (io/file exec-path "crystal"))
       (resolved-executable (:binary resolution)))}))

(defn- combined-output
  "Keep compiler diagnostics and child output while preserving the child verdict."
  [compiled executed]
  (if (:error executed)
    (-> executed
        (update :stdout #(str (:ok compiled) %))
        (update :stderr #(str (:stderr compiled) %)))
    (-> executed
        (update :ok #(str (:ok compiled) %))
        (update :stderr #(str (:stderr compiled) %)))))

(defn run-specs
  "Run the ordered spec glob in the module directory with a private executable.
   Compile the same synthetic source as `crystal spec`, retaining the compiler's
   spec object cache key. Compilation and execution share one timeout."
  [{:keys [^Path root run resolution timeout-ms]} spec-paths]
  (let [deadline (+ (System/nanoTime) (* 1000000 timeout-ms))
        invoke (fn [program args opts]
                 (let [remaining (quot (- deadline (System/nanoTime)) 1000000)]
                   (if (pos? remaining)
                     (run program args (assoc opts :dir (str root) :timeout-ms remaining))
                     {:error :crystal/timeout :reason (str "Spec gate exceeded " timeout-ms "ms")})))
        compiler @resolution
        env (compiler-env compiler)]
    (try
      (let [work (Files/createTempDirectory "hive-crystal-spec-" (make-array FileAttribute 0))
            windows? (str/starts-with? (System/getProperty "os.name") "Windows")
            binary (str (.resolve work (if windows? "spec.exe" "spec")))]
        (try
          (let [source (str/join "\n" (map require-line spec-paths))
                compiled (invoke compiler ["build" "--stdin-filename" (str (.resolve root "spec")) "-o" binary]
                                 {:input source :env env})]
            (if (:error compiled)
              compiled
              (combined-output compiled (invoke {:binary binary :executable? true} ["--no-color"] {:env env}))))
          (finally (remove-work! work))))
      (catch IOException ex
        {:error :crystal/spec-io :reason (str "Could not manage the isolated spec runner: " (ex-message ex))}))))
