;;;; package.lisp --- the NODECODE-SEMGREP package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; SEMGREP is a nickname so an eval form reads
;;;; (semgrep:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and SEMGREP-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; built at all.

(defpackage #:nodecode-semgrep
  (:use #:cl)
  (:nicknames #:semgrep)
  (:export #:semgrep-error))

(in-package #:nodecode-semgrep)

(nlk:define-peripheral semgrep :not-running t)
