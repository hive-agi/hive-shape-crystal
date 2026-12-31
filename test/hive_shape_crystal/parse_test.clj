;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.parse-test
  (:require [clojure.data :as data]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [clojure.test.check.clojure-test :refer [defspec]]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [clojure.walk :as walk]
            [hive-shape-crystal.crystalcmd :as cmd]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.render :as render]
            [hive-shape-crystal.schema :as schema])
  (:import (java.nio.file Files OpenOption)
           (java.nio.file.attribute FileAttribute)))

(defn- with-temp-dir
  "Run f with a temporary IO file and clean up its contents."
  [f]
  (let [root (.toFile (Files/createTempDirectory "crystal-tier-test-" (make-array FileAttribute 0)))]
    (try (f root)
         (finally (doseq [file (reverse (file-seq root))]
                    (Files/deleteIfExists (.toPath file)))))))

(deftest vocabulary-matches-the-compiler
  (let [provider crystalast/default-port
        live (crystalast/vocabulary provider)]
    (is (port/available? provider) "Crystal is required for the syntax integration tests")
    (is (= schema/vocabulary live)
        (str "Crystal AST vocabulary changed: "
             (pr-str (take 2 (data/diff schema/vocabulary live)))))))

(deftest syntax-and-format
  (let [provider crystalast/default-port
        failure (parse/parse "def foo(")
        format #(port/format-of provider %)
        formatted (format "def foo;  1; end\n")]
    (is (= :crystal/syntax (:error failure)) (pr-str failure))
    (is (and (pos-int? (:line failure)) (pos-int? (:col failure)) (string? (:reason failure))))
    (is (= :crystal/syntax (:error (format "def foo("))))
    (is (= "def foo\n  1\nend\n" (:ok formatted)))
    (is (= formatted (format (:ok formatted))))))

(deftest unavailable-and-unrunnable-toolchain
  (with-temp-dir
    (fn [dir]
      (let [path (str (io/file dir "missing"))
            provider (crystalast/adapter {:resolve (constantly {:binary path :executable? false})
                                         :cache-dir (io/file dir "cache")})]
        (is (false? (port/available? provider)))
        (is (= :crystal/no-toolchain (:error (parse/parse "" {:port provider}))))
        (is (not (.exists (io/file dir "cache"))))
        (spit path "not executable")
        (is (= :toolchain/unrunnable (:error (parse/parse "" {:port provider}))))))))

(deftest timeout-and-pipe-drain
  (let [shell {:binary "/bin/sh" :executable? true}
        a (cmd/run shell ["-c" "while :; do :; done"] {:timeout-ms 80})
        text (apply str (repeat 100000 "x"))
        b (cmd/run shell ["-c" "cat; head -c 120000 /dev/zero >&2; exit 7"] {:input text})]
    (is (= :crystal/timeout (:error a)))
    (is (= :crystal/non-zero (:error b)))
    (is (= 7 (:exit b)))
    (is (= text (:stdout b)))
    (is (= 120000 (count (:stderr b))))))

(deftest simultaneous-first-compiles-share-one-atomic-artifact
  (with-temp-dir
    (fn [dir]
      (let [crystal (cmd/resolution)
            cache (io/file dir "empty-cache")
            outputs (io/file dir "outputs")
            wrapper (io/file dir "crystal-wrapper")
            start (promise)]
        (is (:executable? crystal) "Crystal is required for first-use integration")
        (.mkdirs cache)
        (.mkdirs outputs)
        (spit (io/file dir "compiler") (str (:binary crystal) "\n"))
        (spit wrapper
              (str "#!/bin/sh\nset -eu\n"
                   "base=${0%/*}\n"
                   "IFS= read -r crystal < \"$base/compiler\"\n"
                   "if [ \"$1\" = build ]; then\n"
                   "  record=\"$base/outputs/$$\"\n"
                   "  printf '%s\\n' \"$5\" > \"$record.next\"\n"
                   "  mv \"$record.next\" \"$record.ready\"\n"
                   "  for attempt in 1 2 3 4 5 6 7 8 9 10; do\n"
                   "    files=$(find \"$base/outputs\" -name '*.ready' -type f | wc -l)\n"
                   "    [ \"$files\" -ge 2 ] && break\n"
                   "    sleep 1\n"
                   "  done\n"
                   "  [ \"$files\" -ge 2 ] || exit 42\n"
                   "fi\nexec \"$crystal\" \"$@\"\n"))
        (is (.setExecutable wrapper true))
        (let [resolve (constantly {:binary (str wrapper) :executable? true})
              providers (repeatedly 2 #(crystalast/adapter {:cache-dir cache :resolve resolve}))
              jobs (mapv (fn [[provider input]] (future @start [input (port/ast-of provider input)]))
                         (map vector providers ["41" "42"]))]
          (is (every? port/available? providers))
          (is (empty? (seq (.listFiles cache))) "availability must not compile")
          (deliver start true)
          (doseq [job jobs]
            (let [[input a] (deref job 125000 [nil {:error ::timeout}])]
              (is (string? input))
              (is (= input (get-in a [:ok :value])) (pr-str a))))
          (let [staging (mapv #(io/file (str/trim (slurp %))) (.listFiles outputs))
                contents (rest (file-seq cache))]
            (is (= 2 (count (distinct staging))))
            (is (every? #(str/starts-with? (.getName (.getParentFile %)) "build-") staging))
            (is (every? #(not (.exists (.getParentFile %))) staging))
            (is (= 2 (count contents)))
            (is (some #(and (= "crystalast" (.getName %)) (.canExecute %)) contents))))))))

(deftest mixed-batch-preserves-errors-and-order
  (with-temp-dir
    (fn [dir]
      (let [good (io/file dir "good.cr")
            bad (io/file dir "bad.cr")
            paths (mapv str [good bad good])]
        (spit good "A = 1\n" :encoding "UTF-8")
        (Files/write (.toPath bad) (byte-array [(unchecked-byte 0xff) (unchecked-byte 0xfe)])
                     (make-array OpenOption 0))
        (let [[first middle last :as answers] (parse/parse-files paths)]
          (is (= paths (mapv :file answers)))
          (is (= "A" (get-in first [:decls 0 :name])))
          (is (= :crystal/encoding (:error middle)))
          (is (string? (:reason middle)))
          (is (= first last)))))))

(defspec utf16-name-spans-slice-the-written-name 80
  (prop/for-all [prefix (gen/vector (gen/elements ["é" "ñ" "😀" "🪐" "a"]) 0 12)
                 ending (gen/vector (gen/elements ["é" "ñ" "a" "b"]) 1 9)]
    (let [name (str "f" (apply str ending))
          source (str "\"" (apply str prefix) "\"; " name)
          node (second (get-in (parse/parse source) [:ast :expressions]))
          [line col end] (:name-span node)]
      (and (= 1 line) (integer? col) (integer? end)
           (= name (subs source (dec col) (dec end)))))))

(deftest exact-source-and-independent-member-edits
  (let [src "# title\r\nmodule A\r\n  # doc\r\n  def f; end\r\nend"
        file (parse/parse src)
        member (assoc-in file [:decls 1 :src] "def g; end")
        enclosing (assoc-in file [:decls 0 :src] "module B; end")]
    (is (= src (render/render-file file)))
    (is (= "def f; end" (render/render (get-in file [:decls 1]))))
    (is (= (str/replace src "def f" "def g") (render/render-file member)))
    (is (= "# title\r\nmodule B; end" (render/render-file enclosing)))
    (is (= ["A" "f"] (:declarations (render/render-file (assoc-in member [:decls 0 :src] "module B; end")))))
    (doseq [source ["" "\n" "# only\n"]]
      (let [value (parse/parse source)]
        (is (= [] (:decls value)))
        (is (= source (render/render-file value)))))))

(deftest heredoc-extents-and-nonhierarchical-overlap
  (doseq [source ["Y = foo(<<-EOS, 1)\n  hi\n  EOS\n"
                  "puts <<-Z.lines\n  hi\n  Z\n"
                  "private getter? ready : Bool = <<-Q == \"\"\n  hi\n  Q\n"
                  "Y = foo(<<-FIRST, <<-SECOND)\n  hi\n  FIRST\n  bye\n  SECOND\n"]]
    (let [file (parse/parse source)
          [entry] (:decls file)]
      (is (= source (render/render-file file)) (pr-str file))
      (is (= (subs source 0 (dec (count source))) (:src entry)))
      (is (= (count (str/split-lines source)) (:end-line entry)))))
  (let [source "foo(<<-A); B = 1\n  Hi\n  A\n"
        file (parse/parse source)]
    (is (= source (render/render-file file)))
    (doseq [edited [(assoc-in file [:decls 0 :src] "foo(0)")
                    (assoc-in file [:decls 1 :src] "B = 2")]]
      (let [answer (render/render-file edited)]
        (is (= :crystal/overlap (:error answer)))
        (is (= #{"foo" "B"} (set (:declarations answer))))))))

(deftest enum-member-source-covers-the-full-name
  (let [file (parse/parse "enum Choice\n  First\n  Second = 2\nend\n")
        [_ first second] (:decls file)]
    (is (= "First" (:src first)))
    (is (= [2 8] (parse/node-end (:node first))))
    (is (= "Second = 2" (:src second)))))

(defn- without-spans [node]
  (walk/postwalk #(if (map? %) (dissoc % :span :name-span) %) node))

(deftest data-printing-preserves-ast-and-shows-edits
  (let [file (parse/parse (str "# doc\nprivate def café(xs : Array(Int32 | String))\n"
                              "  if xs.empty?\n    0\n  else\n"
                              "    xs.map { |i| i + 1 }\n  end\nend\n"))
        node (without-spans (:ast file))
        expected (assoc-in node [:exp :name] "other")
        printed (render/render expected)
        changed (render/render-file (assoc-in file [:decls 0 :node :exp :name] "other"))]
    (is (string? printed) (pr-str printed))
    (is (= expected (when (string? printed) (without-spans (:ast (parse/parse printed))))))
    (is (= expected (when (string? changed) (without-spans (:ast (parse/parse changed))))))
    (is (= {:t :bool-literal} (-> (render/render {:t :bool-literal}) parse/parse :ast without-spans)))
    (is (every? schema/node? (cons (:ast file) (:decls file))))
    (is (not-any? schema/node? [::x 42 "" nil [::x] {:t :imaginary} {:t :def :body 17}]))))

(deftest standalone-type-fragments-use-type-grammar
  (let [[a b c] (get-in (parse/parse "def f(x : Int32 | String, y : Array(Int32), z : Foo::Bar); end") [:ast :args])]
    (is (= "Int32 | String" (render/render (:restriction a))))
    (is (= "Array(Int32)" (render/render (:restriction b))))
    (is (= "Foo::Bar" (render/render (:restriction c))))))

(deftest binary-strings-and-canonical-render-verification
  (let [source "X = \"a\\xffb\"\n"
        file (parse/parse source)
        literal (get-in file [:ast :value])
        rendered (render/render literal)]
    (is (= "61ff62" (:bytes literal)))
    (is (not (contains? literal :value)))
    (is (schema/node? literal))
    (is (not (schema/node? (assoc literal :value "replacement"))))
    (is (= source (render/render-file file)))
    (is (= "61ff62" (-> rendered parse/parse :ast :bytes))))
  (is (= "show(1)" (render/render (:ast (parse/parse "show 1")))))
  (let [file (parse/parse "Y = <<-TEXT\n  hello\n  TEXT\n")
        answer (render/render (:ast file))]
    (is (= :crystal/render (:error answer)))
    (is (str/includes? (:reason answer) "Assign"))))
