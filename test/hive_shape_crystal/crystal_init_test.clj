;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.crystal-init-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.test :refer [deftest is testing use-fixtures]]
            [hive-addon.mount.schema :as mount]
            [hive-addon.protocol :as addon]
            [hive-shape-crystal.crystal-init :as init]
            [hive-shape-crystal.descriptor :refer [descriptor]]
            [hive-shape.lang.registry :as registry]
            [hive-shape.lang.toolchain.config :as config]))

(defn- preserve-registration
  "Isolate tests for :crystal through the registry's public operations."
  [test-fn]
  (let [before (registry/unregister! :crystal)]
    (try
      (test-fn)
      (finally
        (registry/unregister! :crystal)
        (when before (registry/register! before))))))

(use-fixtures :each preserve-registration)

(deftest manifest-matches-the-addon
  (let [manifest (-> "META-INF/hive-addons/hive-shape-crystal.edn" io/resource slurp edn/read-string)
        ctor (requiring-resolve (symbol (:addon/init-ns manifest) (:addon/init-fn manifest)))
        instance (ctor {})]
    (is (mount/validate mount/MountSpec manifest) (pr-str (mount/explain mount/MountSpec manifest)))
    (is (= (:addon/id manifest) (addon/addon-id instance)))
    (is (= (:addon/type manifest) (addon/addon-type instance)))
    (is (= #{:shape/lang-tier :health-reporting} (:addon/capabilities manifest)
           (addon/capabilities instance)))
    (is (= #:addon{:requires-capabilities #{:shape/lang-tiers}
                   :kind :addon :maturity :experimental :trust-class :foss
                   :license "LicenseRef-MITNC-1.1"}
           (select-keys manifest [:addon/requires-capabilities :addon/kind :addon/maturity
                                  :addon/trust-class :addon/license])))))

(deftest initialization-and-shutdown-are-idempotent
  (let [instance (init/addon-ctor {})
        peer (init/addon-ctor {})]
    (is (:success? (addon/initialize! instance {})))
    (is (= descriptor (registry/tier-for-path "src/example.cr")))
    (let [registered (registry/tier :crystal)]
      (is (:already-initialized? (addon/initialize! instance {})))
      (is (:success? (addon/initialize! peer {})))
      (is (nil? (addon/shutdown! peer)))
      (is (identical? registered (registry/tier :crystal))))
    (is (nil? (addon/shutdown! instance)))
    (is (nil? (addon/shutdown! instance)))
    (is (nil? (registry/tier :crystal)))))

(deftest shutdown-preserves-unowned-registrations
  (let [instance (init/addon-ctor {})
        foreign (assoc descriptor :extensions #{"foreign-cr"})]
    (testing "a pre-existing different tier refuses initialization"
      (registry/register! foreign)
      (let [result (addon/initialize! instance {})]
        (is (false? (:success? result)))
        (is (seq (:errors result))))
      (addon/shutdown! instance)
      (is (identical? foreign (registry/tier :crystal))))
    (testing "a pre-existing identical descriptor also belongs to someone else"
      (registry/register! descriptor {:replace? true})
      (is (:success? (addon/initialize! instance {})))
      (addon/shutdown! instance)
      (is (identical? descriptor (registry/tier :crystal))))
    (testing "a later replacement belongs to someone else"
      (registry/unregister! :crystal)
      (is (:success? (addon/initialize! instance {})))
      (registry/register! foreign {:replace? true})
      (addon/shutdown! instance)
      (is (identical? foreign (registry/tier :crystal))))))

(deftest health-reports-an-unavailable-executable
  (let [instance (init/addon-ctor {})
        missing (str (.getAbsolutePath (io/file "test/golden/crmod/shard.yml")) "/crystal")]
    (binding [config/*config* (config/in-memory {:formatters {:crystal {:binary missing}}})]
      (is (:success? (addon/initialize! instance {})))
      (is (= {:status :down
              :details {:binary missing :source :config :crystal-found? false
                        :reason "Crystal executable not found"}}
             (addon/health instance)))
      (addon/shutdown! instance))))
