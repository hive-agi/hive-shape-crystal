;; Copyright (c) 2026 hive-agi
;; SPDX-License-Identifier: LicenseRef-MITNC-1.1

(ns hive-shape-crystal.parse.port
  "The boundary between Crystal source text and the compiler's syntax tree.")

(defprotocol AstSource
  "A Crystal syntax provider; refusals carry :error and :reason."
  (available? [port] "Cheap toolchain presence check; never builds the helper.")
  (ast-of [port source] "One source string -> {:ok ast} or a refusal.")
  (asts-of-files [port paths] "Paths -> one answer per path, in order, or a transport refusal.")
  (format-of [port source] "One source string -> {:ok formatted-text} or a refusal."))
