;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.resource-test
  "The library finds its own files on threads that cannot see its classpath,
   as in a host that added the library to a running process."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [hive-shape-crystal.parse.crystalast :as crystalast]
            [hive-shape-crystal.parse.port :as port]
            [hive-shape-crystal.schema :as schema])
  (:import (clojure.lang Compiler)
           (java.io StringReader)))

(defn- without-library-files
  "Call f on a new thread whose context loader hides this library's files."
  [f]
  (let [parent (.getContextClassLoader (Thread/currentThread))
        hiding (proxy [ClassLoader] [parent]
                 (getResource [path]
                   (when-not (str/starts-with? path "crystalast/")
                     (.getResource ^ClassLoader parent path))))
        answer (promise)]
    (doto (Thread. (fn [] (deliver answer (try {:value (f)} (catch Throwable ex {:thrown ex})))))
      (.setContextClassLoader hiding)
      (.start))
    (let [{:keys [value thrown]} (deref answer 60000 {:thrown (ex-info "No answer in time" {})})]
      (when thrown (throw thrown))
      value)))

(defn- load-source!
  "Evaluate a namespace from its text, as a reloader does."
  [path source]
  (Compiler/load (StringReader. source) path (.getName (io/file path))))

(deftest hiding-loader-hides-only-library-files
  (is (= [nil true]
         (without-library-files
          #(vector (io/resource "crystalast/main.cr")
                   (some? (io/resource "hive_shape_crystal/schema.clj")))))))

(deftest parser-helper-is-prepared-on-any-thread
  (let [source "def one\n  1\nend\n"
        answer (without-library-files #(port/ast-of (crystalast/adapter) source))]
    (is (nil? (:error answer)) (pr-str answer))
    (is (= answer (port/ast-of (crystalast/adapter) source)))))

(deftest vocabulary-reloads-on-any-thread
  (let [path "hive_shape_crystal/schema.clj"
        source (slurp (io/resource path) :encoding "UTF-8")
        before schema/vocabulary]
    (without-library-files #(load-source! path source))
    (is (= before @(resolve 'hive-shape-crystal.schema/vocabulary)))))
