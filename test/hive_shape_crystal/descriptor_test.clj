;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.descriptor-test
  (:require [clojure.test :refer [deftest is]]
            [hive-shape-crystal.descriptor :refer [descriptor]]
            [hive-shape.lang.schema :as schema]))

(deftest descriptor-is-a-complete-lang-tier
  (is (schema/valid-tier? descriptor) (pr-str (schema/explain-tier descriptor)))
  (is (= {:language :crystal
          :extensions #{"cr"}
          :comment {:line "#"}
          :formatter {:command "crystal" :role :oracle}}
         (select-keys descriptor [:language :extensions :comment :formatter])))
  (is (every? symbol? (map #(get-in descriptor %)
                           [[:parse] [:index] [:refs] [:check] [:pattern] [:imports]
                            [:evidence :contract] [:evidence :lower] [:edit :delete-decl]])))
  (is (= 17 (count (schema/entry-symbols descriptor)))))
