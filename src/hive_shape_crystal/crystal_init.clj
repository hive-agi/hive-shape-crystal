;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.crystal-init
  "Register the Crystal tier in a hive-addon host."
  (:require [hive-addon.protocol :as addon]
            [hive-shape-crystal.descriptor :as crystal]
            [hive-shape.lang.registry :as registry]
            [hive-shape-crystal.crystalcmd :as crystalcmd]))

(defonce ^:private lifecycle-lock (Object.))

(defn- initialize-tier!
  "Register the descriptor if absent and return an IAddon InitResult."
  [registration]
  (locking lifecycle-lock
    (try
      (let [current (registry/tier :crystal)
            prior @registration
            owned (cond
                    (nil? current) (registry/register! (with-meta crystal/descriptor {}))
                    (not= current crystal/descriptor) (throw (ex-info "A different Crystal tier is already registered"
                                                                       {:language :crystal}))
                    (identical? current (:owned prior)) current)]
        (reset! registration {:owned owned})
        (cond-> {:success? true :errors [] :metadata {:language :crystal}}
          (and current prior) (assoc :already-initialized? true)))
      (catch Exception e
        {:success? false :errors [(or (ex-message e) "Crystal tier registration failed")]
         :metadata (merge (ex-data e) {:language :crystal})}))))

(defn- shutdown-tier!
  "Remove only this instance's current registration. Returns nil."
  [registration]
  (locking lifecycle-lock
    (let [{:keys [owned]} @registration]
      (when (and owned (identical? owned (registry/tier :crystal)))
        (registry/unregister! :crystal))
      (reset! registration nil)))
  nil)

(defn- tier-health
  "Report Crystal executable discovery without starting a process."
  [registration]
  (let [{:keys [binary source executable?]} (crystalcmd/resolution)
        active? (and @registration (= crystal/descriptor (registry/tier :crystal)))]
    {:status (if (and active? executable?) :ok :down)
     :details (cond-> {:crystal-found? executable? :binary binary :source source}
                (not active?) (assoc :reason "Crystal tier is not active")
                (and active? (not executable?)) (assoc :reason "Crystal executable not found"))}))

(defrecord CrystalAddon [registration]
  addon/IAddon
  (addon-id [_] "hive.shape.crystal")
  (addon-type [_] :native)
  (capabilities [_] #{:shape/lang-tier :health-reporting})
  (initialize! [_ _config] (initialize-tier! registration))
  (shutdown! [_] (shutdown-tier! registration))
  (tools [_] [])
  (schema-extensions [_] {})
  (health [_] (tier-health registration))
  (excluded-tools [_] #{})
  (hooks [_] {}))

(defn addon-ctor
  "Construct an uninitialized IAddon from the host config."
  [_config]
  (->CrystalAddon (atom nil)))
