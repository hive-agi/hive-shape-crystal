;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.descriptor
  "The Crystal tier's public descriptor, without loading its entry points."
  (:require [hive-shape.lang.schema :as schema]))

(def descriptor
  "A LangTier value; a host resolves each entry symbol when calling it."
  (let [tier {:language :crystal
              :extensions #{"cr"}
              :comment {:line "#"}
              :formatter {:command "crystal" :role :oracle}
              :render {:file 'hive-shape-crystal.render/render-file
                       :node 'hive-shape-crystal.render/render}
              :extent 'hive-shape-crystal.edit/decl-extent
              :edit {:replace-decl 'hive-shape-crystal.edit/replace-decl
                     :replace-decl-with 'hive-shape-crystal.edit/replace-decl-with
                     :insert-decl-after 'hive-shape-crystal.edit/insert-decl-after
                     :delete-decl 'hive-shape-crystal.edit/delete-decl}
              :verify 'hive-shape-crystal.edit/verify
              :validate 'hive-shape-crystal.schema/node?
              :parse 'hive-shape-crystal.parse/parse
              :index 'hive-shape-crystal.index/index-module
              :refs 'hive-shape-crystal.refs/refs
              :check 'hive-shape-crystal.edit/check-module
              :pattern 'hive-shape-crystal.rewrite/pattern
              :imports 'hive-shape-crystal.imports/edit-imports
              :evidence {:contract 'hive-shape-crystal.evidence/contract
                         :lower 'hive-shape-crystal.evidence/lower}}]
    (when-not (schema/valid-tier? tier)
      (throw (ex-info "Invalid Crystal tier descriptor" (schema/explain-tier tier))))
    tier))
