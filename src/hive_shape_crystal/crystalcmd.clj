;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.crystalcmd
  "Resolve Crystal and run bounded UTF-8 subprocess exchanges."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [hive-shape.lang.toolchain :as toolchain])
  (:import (java.io File IOException)
           (java.util.concurrent Callable ExecutionException FutureTask TimeUnit TimeoutException)))

(defn resolution
  "Return the configured, environment, or PATH resolution for Crystal without invoking a shell."
  []
  (let [cfg (not-empty (str (toolchain/config-value (toolchain/config-path :crystal))))
        env (not-empty (System/getenv "HIVE_SHAPE_CRYSTAL"))
        derived (when-not (or cfg env) (toolchain/derive-binary :crystal))
        [binary source] (cond cfg [cfg :config] env [env :env]
                              derived [(str derived) :derived] :else ["crystal" :default])
        files (if (or (str/includes? binary "/") (str/includes? binary "\\"))
                [(io/file binary)]
                (map #(io/file (if (empty? %) "." %) binary)
                     (str/split (or (System/getenv "PATH") "")
                                (re-pattern (java.util.regex.Pattern/quote File/pathSeparator)) -1)))
        executable (some #(when (and (.isFile ^File %) (.canExecute ^File %)) %) files)]
    {:binary (if executable (.getAbsolutePath ^File executable) binary)
     :source source :executable? (boolean executable)}))

(defn available?
  "True when the resolved Crystal executable is present. Does not compile."
  []
  (boolean (:executable? (resolution))))

(defn- start-job
  "Start a daemon I/O task and return its future."
  [f]
  (let [job (FutureTask. ^Callable (reify Callable (call [_] (f))))]
    (doto (Thread. ^Runnable job "crystalast-io") (.setDaemon true) .start)
    job))

(defn- collect-job
  "Collect a job within the exchange deadline, or throw a timeout."
  [^FutureTask job deadline]
  (.get job (max 0 (- deadline (System/nanoTime))) TimeUnit/NANOSECONDS))

(defn- stop-process!
  "Terminate the process and any currently running descendants."
  [^Process process]
  (with-open [children (.descendants (.toHandle process))]
    (doseq [^java.lang.ProcessHandle child (iterator-seq (.iterator children))]
      (.destroyForcibly child)))
  (.destroyForcibly process))

(defn- exchange
  "Write input and drain both output streams concurrently under one deadline."
  [^Process process input timeout-ms]
  (let [deadline (+ (System/nanoTime) (* 1000000 timeout-ms))
        stdout (start-job #(with-open [s (.getInputStream process)] (slurp s :encoding "UTF-8")))
        stderr (start-job #(with-open [s (.getErrorStream process)] (slurp s :encoding "UTF-8")))
        stdin (start-job #(with-open [w (io/writer (.getOutputStream process) :encoding "UTF-8")]
                           (.write w ^String input)))]
    (try
      (when-not (.waitFor process (max 0 (- deadline (System/nanoTime))) TimeUnit/NANOSECONDS)
        (throw (TimeoutException.)))
      (let [out (collect-job stdout deadline)
            err (collect-job stderr deadline)
            exit (.exitValue process)]
        (if (zero? exit)
          (do (collect-job stdin deadline) {:ok out :stderr err})
          {:error :crystal/non-zero :exit exit :stdout out :stderr err
           :reason (str "Process exited " exit (when-not (str/blank? err) (str ": " (str/trim err))))}))
      (catch TimeoutException _
        {:error :crystal/timeout :reason (str "Process exceeded " timeout-ms "ms")})
      (catch InterruptedException _
        (.interrupt (Thread/currentThread))
        {:error :crystal/interrupted :reason "Interrupted while running Crystal"})
      (catch ExecutionException ex
        {:error :crystal/io :reason (str (.getCause ex))})
      (finally
        (when-not (every? #(.isDone ^FutureTask %) [stdout stderr stdin])
          (stop-process! process)
          (doseq [^FutureTask job [stdout stderr stdin]] (.cancel job true)))
        (when (.isAlive process) (stop-process! process))))))

(defn- installed?
  "True if an explicit path or a PATH entry names the executable."
  [{:keys [binary executable?]}]
  (or executable?
      (if (or (str/includes? binary "/") (str/includes? binary "\\"))
        (.isFile (io/file binary))
        (some #(.isFile (io/file (if (empty? %) "." %) binary))
              (str/split (or (System/getenv "PATH") "")
                         (re-pattern (java.util.regex.Pattern/quote File/pathSeparator)) -1)))))

(defn run
  "Run a resolved executable without a shell. Returns :ok stdout or a refusal.
   Options: :dir working directory, :input UTF-8 stdin, :env subprocess overrides,
   :timeout-ms (default 30000)."
  ([resolution args] (run resolution args {}))
  ([{:keys [binary] :as resolution} args {:keys [dir input env timeout-ms]
                                          :or {input "", timeout-ms 30000}}]
   (try
     (let [builder (ProcessBuilder. ^java.util.List (into [binary] args))]
       (when dir (.directory builder (io/file dir)))
       (doseq [[k v] env] (.put (.environment builder) k v))
       (exchange (.start builder) input timeout-ms))
     (catch IOException ex
       (if (installed? resolution)
         {:error :toolchain/unrunnable :reason (ex-message ex) :resolution resolution}
         {:error :crystal/no-toolchain
          :reason (str "Crystal executable not found: " binary
                       "; set [:formatters :crystal :binary] or HIVE_SHAPE_CRYSTAL")
          :resolution resolution}))
     (catch SecurityException ex
       {:error :toolchain/unrunnable :reason (ex-message ex) :resolution resolution}))))
