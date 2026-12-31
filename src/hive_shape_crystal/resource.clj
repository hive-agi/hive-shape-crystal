;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.resource
  "The files shipped with this library, readable from any thread.

   A host can add the library to a process that is already running. Only some
   threads then have a context class loader that reaches the library's files."
  (:require [clojure.java.io :as io]))

(defonce ^{:private true :tag ClassLoader
           :doc "The loader that loaded this namespace. It is kept over a reload,
   because a reloader can work on a thread that does not reach the files."}
  own-loader
  (.getClassLoader (class (fn []))))

(defn text
  "Return the UTF-8 text of one library file, or throw naming the missing path."
  [path]
  (if-let [url (or (io/resource path own-loader) (io/resource path))]
    (slurp url :encoding "UTF-8")
    (throw (ex-info (str "Library file not found: " path) {:path path}))))
