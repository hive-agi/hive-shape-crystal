;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.check-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing]]
            [hive-shape.lang.schema :as schema]
            [hive-shape-crystal.calc.shard :as shard]
            [hive-shape-crystal.edit :as edit]
            [hive-shape-crystal.parse.port :as port]
            [clojure.string :as str]
            [hive-shape-crystal.crystalcmd :as cmd])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- with-module
  "Exercise a temporary module and clean it up without following fixture links."
  [files f]
  (let [root (.toFile (Files/createTempDirectory "crystal-check-test-" (make-array FileAttribute 0)))]
    (try
      (doseq [[path content] files]
        (let [file (io/file root path)]
          (io/make-parents file)
          (spit file content :encoding "UTF-8")))
      (f root)
      (finally
        (with-open [paths (Files/walk (.toPath root) (make-array java.nio.file.FileVisitOption 0))]
          (doseq [p (reverse (vec (iterator-seq (.iterator paths))))] (Files/delete p)))))))

(defn- scenario
  "Build injected checker options and an ordered gate trace for one case."
  [failure]
  (let [trace (atom [])
        provider (reify port/AstSource
                   (available? [_] true)
                   (ast-of [_ _] (throw (AssertionError. "Expected batch parsing")))
                   (asts-of-files [_ paths]
                     (swap! trace conj (into [:syntax] (map #(.getName (io/file %))) paths))
                     (mapv (fn [path]
                             (if (= :syntax failure)
                               {:file path :error :crystal/syntax :line 2 :col 1 :reason "unexpected end"}
                               {:file path :ok {:t :nop}}))
                           paths))
                   (format-of [_ _] (throw (AssertionError. "Expected format --check"))))
        run (fn [resolution args {:keys [dir timeout-ms]}]
              (is (.isDirectory (io/file dir)))
              (cond
                (some #{"--stdin-filename"} args) (do (is (< 0 timeout-ms 9182)) {:ok ""})
                :else
                (let [spec? (= ["--no-color"] args)]
                  (if spec?
                    (is (< 0 timeout-ms 9182))
                    (do (is (= {:binary "crystal"} resolution))
                        (is (= 9182 timeout-ms))))
                  (swap! trace conj (if spec? ["spec"] args))
                  (case failure
                    :missing {:error :crystal/no-toolchain :reason "not on PATH"}
                    :unrunnable {:error :toolchain/unrunnable :reason "cannot spawn"}
                    :format {:error :crystal/non-zero :stdout "format failed" :reason "status 1"}
                    :timeout {:error :crystal/timeout :reason "process timed out"}
                    (if (or (and (= :build failure) (= (first args) "build"))
                            (and (= :spec failure) spec?))
                      {:error :crystal/non-zero :stderr "gate failed" :reason "status 1"}
                      {:ok ""})))))]
    [trace {:port provider :run run :resolve (constantly {:binary "crystal"}) :timeout-ms 9182}]))

(def ^:private example-files
  {"src/a.cr" "" "src/nested/b.cr" "" "spec/a_spec.cr" "" "lib/ignored/src/lib.cr" "unformatted"})

(def ^:private two-targets
  "name: sample\ntargets:\n  first:\n    main: src/a.cr\n  second:\n    main: src/nested/b.cr\n")

(deftest strict-shard-projection
  (is (= {:ok {:name "crmod" :targets [["crmod" "src/crmod.cr"]] :dependencies? false}}
         (shard/read-shard (slurp "test/golden/crmod/shard.yml"))))
  (is (= {:ok {:name "pkg", :targets [["app''" "src/app #1.cr"]], :dependencies? true}}
         (shard/read-shard (str "name: \"pkg\" # title\n"
                                "authors:\n - Someone\n"
                                "targets: # heading\n   'app''''':\n        main: 'src/app #1.cr' # path\n"
                                "        ignored: |\n          any text\n"
                                "dependencies:\n  sub:\n    branch: master\n"))))
  (is (false? (get-in (shard/read-shard "name: lib\ndependencies: {}\n") [:ok :dependencies?])))
  (doseq [[line source] [[1 "{name: lib}"]
                         [1 "name: &anchor lib"]
                         [2 "name: lib\ntargets: {app: {main: src/a.cr}}"]
                         [2 "targets:\n  app: {main: src/a.cr}"]
                         [3 "targets:\n  app:\n    main: >\n      src/a.cr"]
                         [3 "targets:\n  app:\n    main: *anchor"]
                         [2 "targets:\n  app:"]
                         [2 "targets:\n\tapp:"]
                         [1 "name: 'a\n  b'"]
                         [2 "name: lib\nname: other"]]]
    (let [answer (shard/read-shard source)]
      (is (= :crystal/shard (:error answer)) source)
      (is (= line (:line answer)) (pr-str answer))
      (is (string? (:reason answer))))))

(deftest ordered-actions
  (with-module (assoc example-files "shard.yml" two-targets)
    (fn [root]
      (let [[trace opts] (scenario nil)
            result (edit/check-module root ["ignored.cr"] opts)]
        (is (schema/valid-check-answer? result))
        (is (:ok result))
        (is (= ["format" "syntax" "build" "build" "spec"] (mapv :gate (:runs result))))
        (is (= [["tool" "format" "--check" "src/a.cr" "src/nested/b.cr" "spec/a_spec.cr"]
                [:syntax "a.cr" "b.cr" "a_spec.cr"]
                ["build" "--no-codegen" "./src/a.cr"]
                ["build" "--no-codegen" "./src/nested/b.cr"]
                ["spec"]]
               @trace))))))

(deftest build-root-precedence
  (doseq [[manifest override expected]
          [[two-targets "src/nested/b.cr" ["./src/nested/b.cr"]]
           ["name: a\n" nil ["./src/a.cr"]]
           ["name: not-a-file\n" nil ["./src/a.cr" "./src/nested/b.cr"]]
           [nil nil ["./src/a.cr" "./src/nested/b.cr"]]]]
    (with-module (cond-> example-files manifest (assoc "shard.yml" manifest))
      (fn [root]
        (let [[trace opts] (scenario nil)
              result (edit/check-module root [] (assoc opts :main override :skip-tests? true))]
          (is (:ok result) (pr-str result))
          (is (= ["format" "syntax" "build"] (mapv :gate (:runs result))))
          (is (= (into ["build" "--no-codegen"] expected) (peek @trace))))))))

(deftest stops-at-first-refusal
  (with-module (assoc example-files "shard.yml" two-targets)
    (fn [root]
      (doseq [[failure error gates] [[:format :crystal/non-zero ["format"]]
                                     [:timeout :crystal/timeout ["format"]]
                                     [:missing :crystal/no-toolchain ["format"]]
                                     [:unrunnable :toolchain/unrunnable ["format"]]
                                     [:syntax :crystal/syntax ["format" "syntax"]]
                                     [:build :crystal/non-zero ["format" "syntax" "build"]]
                                     [:spec :crystal/non-zero ["format" "syntax" "build" "build" "spec"]]]]
        (let [[trace opts] (scenario failure)
              result (edit/check-module root [] opts)]
          (is (= false (:ok result)))
          (is (= error (:error (peek (:runs result)))))
          (is (= gates (mapv :gate (:runs result))))
          (is (= (count gates) (count @trace))))))))

(deftest missing-dependencies-and-malformed-targets
  (doseq [[manifest error message]
          [[(str two-targets "dependencies:\n  subsystem:\n    version: 1\n")
            :crystal/missing-dependencies #"shards install"]
           ["name: demo\ntargets: [broken]\n" :crystal/shard #"line 2"]
           ["name: demo\ntargets:\n  x:\n    main: ../outside.cr\n" :crystal/shard #"relative"]]]
    (with-module {"src/a.cr" "" "shard.yml" manifest}
      (fn [root]
        (let [[trace opts] (scenario nil)
              result (edit/check-module root [] opts)
              build (peek (:runs result))]
          (is (false? (:ok result)))
          (is (= ["format" "syntax" "build"] (mapv :gate (:runs result))))
          (is (= error (:error build)))
          (is (re-find message (:output build)))
          (is (= 2 (count @trace))))))))

(deftest golden-module
  (let [checked (edit/check-module "test/golden/crmod" [] {})]
    (is (:ok checked) (pr-str checked))
    (is (= ["format" "syntax" "build" "spec"] (mapv :gate (:runs checked))))))

(deftest root-files-alone-are-not-checked-sources
  (with-module {"bad.cr" "def missing_end\n"}
    (fn [root]
      (let [[trace opts] (scenario nil)
            result (edit/check-module root [] opts)]
        (is (= :crystal/no-sources (:error result)))
        (is (not-empty (:reason result)))
        (is (empty? @trace))))))

(deftest effective-roots-are-formatted-and-parsed-once
  (let [manifest (str two-targets "  third:\n    main: main.cr\n  fourth:\n    main: ./main.cr\n")
        files (assoc example-files "shard.yml" manifest "main.cr" "puts 42\n" "other.cr" "puts 99\n")]
    (with-module files
      (fn [root]
        (doseq [[override expected] [[nil "main.cr"] ["other.cr" "other.cr"]]]
          (let [[trace opts] (scenario nil)
                answer (edit/check-module root [] (assoc opts :main override :skip-tests? true))]
            (is (:ok answer) (pr-str answer))
            (is (= ["tool" "format" "--check" "src/a.cr" "src/nested/b.cr" "spec/a_spec.cr" expected]
                   (first @trace)))
            (is (= [:syntax "a.cr" "b.cr" "a_spec.cr" expected] (second @trace)))))))))

(deftest unformatted-root-refused-before-build
  (doseq [[manifest opts] [["targets:\n  app:\n    main: main.cr\n" {}] [nil {:main "main.cr"}]]]
    (with-module (cond-> {"src/ok.cr" "X = 1\n" "main.cr" "puts    42\n"}
                   manifest (assoc "shard.yml" manifest))
      (fn [root]
        (let [result (edit/check-module root [] (assoc opts :skip-tests? true))]
          (is (false? (:ok result)))
          (is (= ["format"] (mapv :gate (:runs result))))
          (is (= :crystal/non-zero (-> result :runs first :error))))))))

(deftest no-spec-files-is-an-explicit-skip
  (doseq [spec-files [nil {"spec/README.md" "No tests"} {"spec/support.cr" ""}]]
    (with-module (into {"src/app.cr" ""} spec-files)
      (fn [root]
        (let [[trace opts] (scenario nil)
              result (edit/check-module root [] opts)
              spec (peek (:runs result))]
          (is (:ok result))
          (is (= "spec" (:gate spec)))
          (is (true? (:skipped? spec)))
          (is (re-find #"nothing to run" (or (:output spec) "")))
          (is (not-any? #{["spec"]} @trace)))))))

(deftest build-plan-errors-stay-at-build
  (doseq [[manifest options error message]
          [["targets: {broken: true}\n" {} :crystal/shard #"line 1"]
           [nil {:main "../escape.cr"} :crystal/shard #"relative"]
           ["targets:\n  app:\n    main: missing.cr\n" {} :crystal/non-zero #"missing\.cr"]]]
    (with-module (cond-> {} manifest (assoc "shard.yml" manifest))
      (fn [root]
        (let [result (edit/check-module root [] options)
              failure (peek (:runs result))]
          (is (false? (:ok result)) (pr-str result))
          (is (= "build" (:gate failure)))
          (is (= error (:error failure)))
          (is (re-find message (or (:output failure) ""))))))))

(deftest an-explicit-root-can-be-the-only-source
  (with-module {"main.cr" "puts 42\n"}
    (fn [root]
      (let [[trace opts] (scenario nil)
            result (edit/check-module root [] (assoc opts :main "main.cr" :skip-tests? true))]
        (is (:ok result))
        (is (= [["tool" "format" "--check" "main.cr"] [:syntax "main.cr"]
                ["build" "--no-codegen" "./main.cr"]]
               @trace))))))

(deftest a-symlink-root-cannot-escape-the-module
  (with-module {"outside.cr" "puts 42\n"}
    (fn [outside]
      (with-module {"src/ok.cr" ""}
        (fn [root]
          (Files/createSymbolicLink (.toPath (io/file root "escape.cr"))
                                    (.toPath (io/file outside "outside.cr"))
                                    (make-array FileAttribute 0))
          (let [[trace opts] (scenario nil)
                result (edit/check-module root [] (assoc opts :main "escape.cr"))]
            (is (false? (:ok result)))
            (is (= "build" (-> result :runs peek :gate)))
            (is (= :crystal/shard (-> result :runs peek :error)))
            (is (= [["tool" "format" "--check" "src/ok.cr"] [:syntax "ok.cr"]] @trace))))))))

(defn- link!
  "Create a fixture symlink without resolving its relative target."
  [root path target]
  (let [link (io/file root path)]
    (io/make-parents link)
    (Files/createSymbolicLink (.toPath link) (.toPath (io/file target)) (make-array FileAttribute 0))))

(deftest a-linked-spec-can-fail-the-check
  (with-module {"src/a.cr" "puts 1\n"
                "payload.cr" "require \"spec\"\n\nit(\"fails\") { 1.should eq(2) }\n"}
    (fn [root]
      (link! root "spec/a_spec.cr" "../payload.cr")
      (let [answer (edit/check-module root [] {})
            spec (peek (:runs answer))]
        (is (false? (:ok answer)) (pr-str answer))
        (is (= "spec" (:gate spec)))
        (is (= :crystal/non-zero (:error spec)))
        (is (re-find #"1 failures" (or (:output spec) "")))))))

(deftest crystal-wildcard-and-spec-glob-discovery-differ
  (with-module {"outside.cr" "" "outside_spec.cr" ""}
    (fn [outside]
      (with-module {"src/a.cr" "" "src/.hidden.cr" "" "src/.hidden/inside.cr" ""
                    "payload/sibling.cr" "" "payload/spec_spec.cr" ""
                    "spec/.hidden_spec.cr" "" "spec/.hidden/inner_spec.cr" ""}
        (fn [root]
          (link! root "src/linked" "../payload")
          (link! root "src/ext.cr" (str (io/file outside "outside.cr")))
          (link! root "spec/linked" "../payload")
          (link! root "spec/ext_spec.cr" (str (io/file outside "outside_spec.cr")))
          (let [[trace opts] (scenario nil)
                answer (edit/check-module root [] opts)]
            (is (:ok answer) (pr-str answer))
            (is (= ["tool" "format" "--check" "src/.hidden.cr" "src/.hidden/inside.cr"
                    "src/a.cr" "src/ext.cr" "src/linked/sibling.cr" "src/linked/spec_spec.cr"
                    "spec/ext_spec.cr"] (first @trace)))
            (is (= [:syntax ".hidden.cr" "inside.cr" "a.cr" "ext.cr" "sibling.cr"
                    "spec_spec.cr" "ext_spec.cr"] (second @trace)))
            (is (= ["spec"] (peek @trace)))))))))

(deftest spec-glob-follows-its-root-but-not-nested-or-hidden-directories
  (with-module {"src/a.cr" "" "actual/.hidden/hidden_spec.cr" "" "actual/.hidden_spec.cr" ""
                "payload/deep_spec.cr" ""}
    (fn [root]
      (link! root "spec" "actual")
      (link! root "actual/linked" "../payload")
      (let [[trace opts] (scenario nil)
            result (edit/check-module root [] opts)]
        (is (:ok result))
        (is (true? (-> result :runs peek :skipped?)))
        (is (= ["tool" "format" "--check" "src/a.cr"] (first @trace))))
      (spit (io/file root "actual/visible_spec.cr") "")
      (let [[trace opts] (scenario nil)
            result (edit/check-module root [] opts)]
        (is (:ok result))
        (is (= ["tool" "format" "--check" "src/a.cr" "spec/visible_spec.cr"] (first @trace)))
        (is (= ["spec"] (peek @trace)))))))

(deftest broken-source-links-and-recursive-link-cycles-are-refused
  (doseq [[path target error] [["src/dangling.cr" "missing.cr" :crystal/broken-link]
                               ["spec/dangling_spec.cr" "missing.cr" :crystal/broken-link]
                               ["src/cycle" "." :crystal/link-cycle]]]
    (with-module {"src/a.cr" ""}
      (fn [root]
        (link! root path target)
        (let [[trace opts] (scenario nil)
              result (edit/check-module root [] opts)
              refusal (peek (:runs result))]
          (is (false? (:ok result)))
          (is (= ["format"] (mapv :gate (:runs result))))
          (is (= error (:error refusal)))
          (is (clojure.string/includes? (or (:output refusal) "") path))
          (is (empty? @trace)))))))

(deftest linked-library-entrypoint-is-used-for-build
  (with-module {"shard.yml" "name: app\n" "src/ok.cr" "puts 1\n"
                "bad.cr" "undefined_call_here\n"}
    (fn [root]
      (link! root "src/app.cr" "../bad.cr")
      (let [answer (edit/check-module root [] {:skip-tests? true})
            build (peek (:runs answer))]
        (is (false? (:ok answer)) (pr-str answer))
        (is (= "build" (:gate build)))
        (is (= "app" (:target build)))
        (is (= :crystal/non-zero (:error build)))
        (is (str/includes? (or (:output build) "") "undefined_call_here"))))))

(deftest discovered-source-link-does-not-relax-explicit-build-containment
  (with-module {"outside.cr" ""}
    (fn [outside]
      (doseq [[manifest options] [[nil {:main "src/linked.cr"}]
                                  ["targets:\n  app:\n    main: src/linked.cr\n" {}]]]
        (with-module (cond-> {"src/local.cr" ""} manifest (assoc "shard.yml" manifest))
          (fn [root]
            (link! root "src/linked.cr" (str (io/file outside "outside.cr")))
            (let [[trace opts] (scenario nil)
                  result (edit/check-module root [] (merge opts options))]
              (is (false? (:ok result)))
              (is (= "build" (-> result :runs peek :gate)))
              (is (= :crystal/shard (-> result :runs peek :error)))
              (is (= [["tool" "format" "--check" "src/linked.cr" "src/local.cr"]
                      [:syntax "linked.cr" "local.cr"]]
                     @trace)))))))))

(deftest parallel-checks-run-their-own-spec-executables
  (let [files (fn [verdict value]
                {"src/a.cr" "puts 1\n"
                 "module-marker" verdict
                 "spec/a_spec.cr" (str "require \"spec\"\n\nputs File.read(\"module-marker\")\n"
                                       "puts \"spec-program-" verdict "\"\n\nit(\"" verdict "\") { " value ".should eq(1) }\n")})
        paths (atom [])
        run-base (fn [resolution args opts]
                   (when (some #{"--stdin-filename"} args)
                     (swap! paths conj (io/file (last args))))
                   (cmd/run resolution args opts))]
    (with-module (files "good" 1)
      (fn [good]
        (with-module (files "bad" 2)
          (fn [bad]
            (doseq [_ (range 3)]
              (let [start (promise)
                    both-linked (promise)
                    compiled (atom 0)
                    run (fn [resolution args opts]
                          (let [answer (run-base resolution args opts)]
                            (when (and (some #{"--stdin-filename"} args) (not (:error answer)))
                              (when (= 2 (swap! compiled inc)) (deliver both-linked true))
                              (is (= true (deref both-linked 60000 ::link-timeout))))
                            answer))
                    jobs (mapv (fn [[root label expected]]
                                 (future @start [label expected (edit/check-module root [] {:run run})]))
                               [[good "good" true] [bad "bad" false]])]
                (deliver start true)
                (doseq [job jobs]
                  (let [[label expected answer] (deref job 180000 [nil nil {:error :test-timeout}])
                        spec (peek (:runs answer))]
                    (is (= "spec" (:gate spec)) (pr-str answer))
                    (is (= expected (:ok answer)) (pr-str answer))
                    (is (str/includes? (or (:output spec) "") (str label "\nspec-program-" label)))))))
            (is (= 6 (count (distinct @paths))))
            (is (every? #(not (.exists (.getParentFile %))) @paths))))))))

(deftest isolated-spec-pipeline-cleans-up-and-shares-one-deadline
  (with-module {"src/a.cr" "" "spec/quoted #{name}_spec.cr" "" "spec/nested/b_spec.cr" ""}
    (fn [root]
      (doseq [phase [:compile-error :compile-timeout :run-timeout :success]]
        (let [[_ opts] (scenario nil)
              output (atom nil)
              step (atom nil)
              run (fn [resolution args {:keys [dir input timeout-ms env] :as options}]
                    (case (first args)
                      "build" (if-not (some #{"--stdin-filename"} args)
                                ((:run opts) resolution args options)
                                (do (is (= (str (io/file root "spec")) (nth args 2)))
                                    (is (str/includes? input "require \"./spec/quoted \\#{name}_spec.cr\""))
                                    (is (str/includes? input "require \"./spec/nested/b_spec.cr\""))
                                    (reset! output (io/file (last args)))
                                    (spit @output "incomplete or compiled output")
                                    (reset! step timeout-ms)
                                    (Thread/sleep 30)
                                    (case phase
                                      :compile-timeout {:error :crystal/timeout :reason "compiler timed out"}
                                      :compile-error {:error :crystal/non-zero :exit 3 :reason "compile error" :stderr "compile diagnostics"}
                                      {:ok "compiler stdout" :stderr "compiler stderr"})))
                      "--no-color" (do (is (= (str @output) (:binary resolution)))
                                      (is (= (str root) dir))
                                      (is (string? (or (get env "CRYSTAL_SPEC_COMPILER_BIN")
                                                       (System/getenv "CRYSTAL_SPEC_COMPILER_BIN"))))
                                      (is (< 0 timeout-ms @step))
                                      (reset! step :ran)
                                      (if (= :run-timeout phase)
                                        {:error :crystal/timeout :reason "spec timed out"}
                                        {:ok "runner stdout" :stderr "runner stderr"}))
                      ((:run opts) resolution args options)))
              result (edit/check-module root [] (assoc opts :run run))
              spec (peek (:runs result))]
          (is (= "spec" (:gate spec)))
          (is (= (case phase :compile-error :crystal/non-zero
                             (:compile-timeout :run-timeout) :crystal/timeout nil) (:error spec)))
          (is (= (contains? #{:success :run-timeout} phase) (= :ran @step)))
          (is (some? @output))
          (when @output (is (not (.exists (.getParentFile @output)))))
          (when (= :success phase)
            (doseq [message ["compiler stdout" "compiler stderr" "runner stdout" "runner stderr"]]
              (is (str/includes? (or (:output spec) "") message)))))))))

(deftest runner-matches-crystal-spec-source-order-and-process-contract
  (let [snippet (fn [tag]
                  (str "require \"spec\"\n\nputs \"spec-order:" tag "\"\n"))]
    (with-module {"src/a.cr" "puts 1\n"
                  "spec/z_spec.cr" (snippet "z")
                  "spec/nested/x_spec.cr" (snippet "nested")
                  "spec/quo\"ted #{name}_spec.cr" (snippet "quoted")
                  "spec/a_spec.cr" (str (snippet "a")
                                        "puts({ARGV, Dir.current, ENV[\"CRYSTAL_SPEC_COMPILER_BIN\"]?})\n"
                                        "STDERR.puts \"spec-stderr\"\n"
                                        "exit 7\n")}
      (fn [root]
        (let [legacy-cache (io/file root "stock-cache")
              expected (cmd/run (cmd/resolution) ["spec"]
                                {:dir (str root) :timeout-ms 60000
                                 :env {"CRYSTAL_CACHE_DIR" (str legacy-cache)}})
              actual (edit/check-module root [] {})
              spec (peek (:runs actual))]
          (is (= 7 (:exit expected)) (pr-str expected))
          (is (= "spec" (:gate spec)))
          (is (= (:exit expected) (:exit spec)))
          (is (str/includes? (or (:output spec) "") (str/trim (:stdout expected))))
          (is (str/includes? (or (:output spec) "") "spec-stderr")))))))
