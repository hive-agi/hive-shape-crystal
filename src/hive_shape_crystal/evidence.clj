;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.evidence
  "Crystal entry points for signature contracts and conservative kernel lowering."
  (:require [hive-shape-crystal.calc.body :as body]
            [hive-shape-crystal.calc.signature :as sig]))

(defn contract
  "Return a single function schema for the given def, or nil for non-defs."
  ([decl] (contract decl nil))
  ([decl _opts] (sig/contract decl)))

(defn lower
  "Return the kernel form of a def, or a refusal naming the unsupported construct."
  ([decl] (lower decl nil))
  ([decl _opts] (body/lower decl)))
