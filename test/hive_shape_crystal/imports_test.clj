;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1
(ns hive-shape-crystal.imports-test
  (:require [clojure.test :refer [deftest is]]
            [hive-shape-crystal.imports :as imports]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]))

(deftest no-op-and-malformed
  (let [source "# header\nrequire \"json\"\n"]
    (doseq [ops [{} {:add [] :remove []} {:add ["json"]} {:remove ["absent"]}]]
      (is (= {:ok source} (imports/edit-imports source ops))))
    (doseq [ops [nil [] {:add "json"} {:add [""]} {:remove [nil]} {:bogus ["json"]}]]
      (is (= :invalid-import-ops (:error (imports/edit-imports source ops))))))
  (is (= :crystal/source (:error (imports/edit-imports 0 {}))))
  (is (= :crystal/syntax (:error (imports/edit-imports "require \"" {:add ["foo"]})))))

(deftest anchored-import-edits
  (let [header "#!/usr/bin/env crystal\n# -*- mode: crystal -*-\n"
        macro "{% if flag?(:feature) %}\n  require \"hidden\"\n{% end %}\n"
        source (str header "require \"outer\"\nrequire \"other\" # keep this\n" macro)]
    (is (= {:ok (str header "require \"other\" # keep this\nrequire \"outer\"\nrequire \"new\"\n" macro)}
           (imports/edit-imports source {:remove ["outer" "hidden"] :add ["outer" "new" "new" "other"]})))
    (is (= {:ok (str header "require \"visible\"\n\n" macro)}
           (imports/edit-imports (str header "\n" macro) {:add ["visible"]})))
    (is (= {:ok (str header "# keep this\n" macro)}
           (imports/edit-imports source {:remove ["outer" "other" "hidden"]}))))
  (is (= {:ok "require \"new\"\n"} (imports/edit-imports "" {:add ["new"]})))
  (is (= {:ok "require \"a\"; require \"b\"; puts 1\n"}
         (imports/edit-imports "require \"a\"; puts 1\n" {:add ["b"]})))
  (is (= {:ok "puts 1\n"} (imports/edit-imports "require \"a\"; require \"b\"; puts 1\n"
                                                {:remove ["a" "b"]})))
  (is (= {:ok "require \"b\"\n"}
         (imports/edit-imports "require \\\n  \"a\"\nrequire \"b\"\n" {:remove ["a"]}))))

(deftest literal-import-paths
  (let [path "a/😀\"\\#{interpolate}\t"
        {:keys [ok] :as answer} (imports/edit-imports "" {:add [path]})]
    (is (string? ok) (pr-str answer))
    (is (= path (get-in (port/ast-of crystalast/default-port ok) [:ok :string])))))
