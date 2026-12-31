;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.index-review-round2-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [hive-shape-crystal.crystalcmd :as crystal]
            [hive-shape-crystal.index :as index]
            [hive-shape-crystal.edit :as edit]
            [hive-shape-crystal.parse :as parse]
            [hive-shape-crystal.refs :as refs])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- with-source [files f]
  (let [root (Files/createTempDirectory "crystal-index-round-" (make-array FileAttribute 0))]
    (try
      (doseq [[path source] files]
        (let [file (io/file (.toFile root) path)]
          (io/make-parents file)
          (spit file source :encoding "UTF-8")))
      (f (str root))
      (finally
        (doseq [file (reverse (file-seq (.toFile root)))] (Files/deleteIfExists (.toPath file)))))))

(defn- oracle [root entry expected]
  (let [result (crystal/run (crystal/resolution) ["run" entry] {:dir root :timeout-ms 90000})]
    (is (= expected (:ok result)) (pr-str (dissoc result :ok)))))

(defn- uses [root id]
  (filter #(= :use (:kind %)) (:sites (refs/refs root id {}))))

(deftest redefinitions-follow-expansion-and-runtime-order
  (with-source {"main.cr" (str "macro f; 1; end\n1.times { puts f }\nmacro f; 2; end\n1.times { puts f }\n"
                              "def g(x : Int32); 3; end\nputs g(0)\n"
                              "def g(y : Int32); 4; end\nputs g(0)\n"
                              "class A; macro value; 5; end; def run; value; end; end\n"
                              "puts A.new.run\nclass A; macro value; 6; end; end\nputs A.new.run\n")}
    (fn [root]
      (oracle root "main.cr" "1\n2\n4\n4\n6\n6\n")
      (is (= [2] (mapv :line (uses root "main/f"))))
      (is (= [4] (mapv :line (uses root "main/f~2"))))
      (is (empty? (uses root "main/g")))
      (is (= [6 8] (mapv :line (uses root "main/g~2"))))
      (is (= #{(index/confidence :top-level-call)} (set (map :confidence (uses root "main/g~2")))))
      (is (empty? (uses root "main/A.value")))
      (is (= [9] (mapv :line (uses root "main/A.value~2")))))))

(deftest yielding-and-nonyielding-defs-are-distinct-overloads
  (with-source {"main.cr" "def h\n  yield 1\nend\ndef h\n  5\nend\nh { |x| puts x }\nputs h\n"}
    (fn [root]
      (oracle root "main.cr" "1\n5\n")
      (doseq [[id line] [["main/h" 7] ["main/h~2" 8]]]
        (is (= [[line 0.81]] (mapv (juxt :line :confidence) (uses root id))))))))

(deftest cross-file-redefinitions-are-alternatives
  (with-source {"a.cr" "macro f; 1; end\ndef g; 3; end\n"
                "b.cr" "macro f; 2; end\ndef g; 4; end\n"
                "left.cr" "require \"./a\"\nrequire \"./b\"\nputs f, g\n"
                "right.cr" "require \"./b\"\nrequire \"./a\"\nputs f, g\n"}
    (fn [root]
      (oracle root "left.cr" "2\n4\n")
      (oracle root "right.cr" "1\n3\n")
      (doseq [id ["a/f" "b/f" "a/g" "b/g"]]
        (is (= {"left.cr" 0.55 "right.cr" 0.55} (into {} (map (juxt :file :confidence)) (uses root id))) id)))))

(deftest plain-require-does-not-load-a-project-file
  (with-source {"caller.cr" "require \"json\"\ndef run; JSON.parse(\"1\").as_i; end\nputs run\n"
                "json.cr" "module JSON; def self.parse(x : String); 7; end; end\n"}
    (fn [root]
      (oracle root "caller.cr" "1\n")
      (is (= [0.5] (mapv :confidence (uses root "json/JSON.parse"))))
      (is (some #(= ["caller/run" "json/JSON.parse" :unconnected-files 0.5]
                    ((juxt :from :to :rule :confidence) %)) (:edges (index/index-module root {})))))))

(deftest enum-generated-spellings-are-disclosed
  (with-source {"main.cr" (str "@[Flags]\nenum E\n  A\n  Forward\n  NoValue\n  HTTP2Mode\nend\n"
                              "def accept(e : E); e; end\n"
                              "def unclear(x); x.forward?; end\n"
                              "puts E::A.a?, E::Forward.forward?, E::NoValue.no_value?, E::HTTP2Mode.http2_mode?\n"
                              "puts accept(:forward), accept(:no_value), E::None.none?, E::All\n"
                              "puts unclear(E::Forward)\n")}
    (fn [root]
      (oracle root "main.cr" "true\ntrue\ntrue\ntrue\nForward\nNoValue\ntrue\nAll\ntrue\n")
      (doseq [[name predicates symbols] [["A" ["a?"] []] ["Forward" ["forward?" "forward?"] ["forward"]]
                                        ["NoValue" ["no_value?"] ["no_value"]] ["HTTP2Mode" ["http2_mode?"] []]]]
        (let [{:keys [sites indirect-sites errors]} (refs/refs root (str "main/E::" name) {})
              grouped (group-by :rule indirect-sites)]
          (is (every? #(= name (:text %)) sites))
          (is (= predicates (mapv :text (grouped :enum-predicate))))
          (is (= symbols (mapv :text (grouped :enum-symbol))))
          (is (every? #(< (:confidence %) 0.6) indirect-sites))
          (is (some #(str/includes? % "indirect reference") errors)))))))

(deftest generated-apis-and-annotation-names
  (with-source {"main.cr" (str "annotation Mark; end\n@[Mark]\nclass A\n"
                              "  property? status : Int32?\n  class_getter number : Int32 = 3\nend\n"
                              "record R, item : Int32\na = R.new(item: 1)\nputs a.item, a.copy_with(item: 4).item\n"
                              "@[Flags]\nenum E; A; end\nputs E::None.none?, E::All\n"
                              "puts A.number, A.new.status?.nil?\n")}
    (fn [root]
      (oracle root "main.cr" "1\n4\ntrue\nA\n3\ntrue\n")
      (is (= [2] (mapv :line (uses root "main/Mark"))))
      (is (= [13] (mapv :line (uses root "main/A.number"))))
      (is (= [13] (mapv :line (uses root "main/A#status?"))))
      (doseq [id ["main/R" "main/E"]]
        (let [renames (refs/refs root id {})]
          (is (= (if (= id "main/R") [:implicit-constructor] [])
                 (mapv :rule (:indirect-sites renames)))))))))

(deftest macro-strings-and-comments-are-disclosed-conservatively
  (with-source {"main.cr" (str "def f; 42; end\nmacro m\n"
                              "  puts \"text f #{f} / #{\"nested #{f}\"} / #{({f, 1})[0]}\"\n"
                              "  # f\n  puts \"not executable f \\#{f}\"\n"
                              "end\nm\n")}
    (fn [root]
      (oracle root "main.cr" "text f 42 / nested 42 / 42\nnot executable f #{f}\n")
      (let [{:keys [sites indirect-sites errors]} (refs/refs root "main/f" {})]
        (is (= [:def] (mapv :kind sites)))
        (is (= [3 3 3 3 4 5 5] (mapv :line (filter #(= :macro-text (:rule %)) indirect-sites))))
        (is (some #(str/includes? % "7 indirect reference") errors))))))

(deftest chopped-macro-literals-disclose-uses-after-interpolation-and-heredoc
  (doseq [[template output lines]
          [["macro m(x)\n  puts \"a {{x.id}}\"\n  puts f\n  puts \"b {{x.id}} #{f}\"\nend\nm(z)\n" "a z\n1\nb z 1\n" [4 5]]
           ["macro m\n  puts <<-TEXT\n  don't\n  TEXT\n  puts f\nend\nm\n" "don't\n1\n" [6]]]]
    (with-source {"main.cr" (str "def f; 1; end\n" template)}
      (fn [root]
        (oracle root "main.cr" output)
        (let [answer (refs/refs root "main/f" {})]
          (is (= lines (mapv :line (filter #(= :macro-text (:rule %)) (:indirect-sites answer)))))
          (is (seq (:errors answer))))))))

(deftest percent-template-literals-disclose-code-and-text
  (with-source {"main.cr" (str "def f; 7; end\nmacro m\n"
                              "  puts %Q(plain f #{f})\n  puts %q(plain f #{f})\n"
                              "  puts %(#{f})\n  puts %w[plain f].join(\",\")\n"
                              "  puts %r|a#{f}|.source\nend\nm\n")}
    (fn [root]
      (oracle root "main.cr" "plain f 7\nplain f #{f}\n7\nplain,f\na7\n")
      (is (= [3 3 4 4 5 6 7] (mapv :line (:indirect-sites (refs/refs root "main/f" {}))))))))

(deftest long-and-deep-template-text-is-stack-safe
  (let [literal (apply str (repeat 1000000 "x"))
        depth 10000
        nested (str (apply str (repeat depth "\"#{")) "f" (apply str (repeat depth "}\"")))]
    (with-source {"main.cr" (str "def f; 1; end\nmacro m\n  puts \"" literal "\"\n  f\nend\n")}
      (fn [root]
        (is (= 1 (get-in (index/index-module root {}) [:stats :files])))
        (is (= [4] (mapv :line (:indirect-sites (refs/refs root "main/f" {})))))))
    (is (= [{:site [1 (inc (* depth 3)) (+ 2 (* depth 3))] :syntax :macro-literal :rule :macro-text}]
           ((requiring-resolve 'hive-shape-crystal.calc.occurrences/written-occurrences)
            "f" [nested] {:t :macro-literal :value nested :span [1 1]})))))

(deftest aliases-in-ancestor-positions-do-not-create-editable-accessors
  (let [unstyled (str "class P(T); macro getter(name); puts 99; end; end\n"
                      "alias Q = P\nalias QQ = Q(Int32)\nclass A < QQ\n  getter x\nend\n"
                      "module M; macro getter(name); puts 88; end; end\nalias N = M\n"
                      "class B\n  include N\n  getter y\nend\n")
        source (:ok (crystal/run (crystal/resolution) ["tool" "format" "-"] {:input unstyled}))]
    (is (string? source))
    (with-source {"main.cr" source}
      (fn [root]
        (oracle root "main.cr" "99\n88\n")
        (is (not-any? #{"main/A#x" "main/B#y"} (map :id (:nodes (index/index-module root {})))))
        (is (not-any? #{"x" "y"} (map :name (:decls (parse/parse source)))))
        (let [calls (keep-indexed (fn [i text] (when (#{"getter x" "getter y"} (str/trim text)) (inc i)))
                                  (str/split-lines source))]
          (is (= 2 (count calls)))
          (doseq [line calls]
            (is (= :inside-declaration (:error (edit/delete-decl source line))))))))))

(deftest aliases-in-reopenings-and-receivers
  (let [source (str "module M; class A; end; def f; 8; end; end\nalias N = M\n"
                    "class N::A; def self.run; 4; end; end\n"
                    "alias Q = M::A\nclass Q; def self.extra; 3; end; end\n"
                    "class C; extend N; end\ndef run; M::A.run + N::A.run + Q.extra + C.f; end\nputs run\n")]
    (with-source {"main.cr" source}
      (fn [root]
        (oracle root "main.cr" "19\n")
        (let [answer (index/index-module root {})
              edges (set (map (juxt :from :to :rel) (:edges answer)))]
          (doseq [id ["main/M::A.run" "main/M::A.extra" "main/M#f"]]
            (is (contains? edges ["main/run" id :calls]) id))
          (is (some #(= "Q" (:text %)) (uses root "main/Q"))))))))

(deftest cyclic-aliases-are-not-dispatch-targets
  (with-source {"main.cr" "alias Q = R\nalias R = Q\nclass A < Q; end\ndef run; Q.new; end\n"}
    (fn [root]
      (let [compiler (crystal/run (crystal/resolution) ["build" "--no-codegen" "main.cr"] {:dir root})
            result (index/index-module root {})]
        (is (= :crystal/non-zero (:error compiler)))
        (is (str/includes? (:reason compiler) "recursive definition of alias"))
        (is (not (:error result)))
        (is (not-any? #(= :calls (:rel %)) (:edges result)))))))

(deftest long-shard-scalars-do-not-overflow
  (let [text (apply str (repeat 1000000 "x"))
        read-shard (requiring-resolve 'hive-shape-crystal.calc.shard/read-shard)]
    (is (= text (get-in (read-shard (str "\"name\": \"" text "\" # comment\n")) [:ok :name])))
    (is (= text (get-in (read-shard (str "'name': '" text "'\n")) [:ok :name])))
    (is (= :crystal/shard (:error (read-shard (str "name: \"" text "\n")))))))

(deftest deeply-nested-ast-is-refused-by-name
  (let [source (str "def f; nil" (apply str (repeat 2400 ".foo")) "; end\n")
        within-limit (str "def alive; nil" (apply str (repeat 157 ".foo")) "; end\n")
        answer (promise)
        run (fn []
              (try
                (with-source {"deep.cr" source "good.cr" within-limit}
                  (fn [root]
                    (let [parsed (parse/parse source)
                          indexed (index/index-module root {})
                          referenced (refs/refs root "good/alive" {})]
                      (deliver answer [(:error parsed) (mapv :id (:nodes indexed))
                                       (:errors indexed) (:errors referenced) (:name referenced)]))))
                (catch StackOverflowError _ (deliver answer :stack-overflow))
                (catch Exception ex (deliver answer (ex-message ex)))))
        thread (Thread. nil ^Runnable run "crystal-small-stack" (* 512 1024))]
    (.setDaemon thread true)
    (.start thread)
    (let [result (deref answer 90000 :timeout)]
      (is (vector? result) (pr-str result))
      (when (vector? result)
        (let [[parsed ids index-errors ref-errors ref-name] result]
          (is (= :crystal/ast-depth parsed))
          (is (= ["good/alive"] ids))
          (is (= 1 (count index-errors)))
          (is (str/includes? (first index-errors) "deep.cr"))
          (is (= index-errors ref-errors))
          (is (= "alive" ref-name)))))))
