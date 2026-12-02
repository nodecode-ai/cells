;;;; package.lisp --- the NODECODE-PLAYWRIGHT package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; PLAYWRIGHT is a nickname so an eval form reads
;;;; (playwright:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and PLAYWRIGHT-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-playwright
  (:use #:cl)
  (:nicknames #:playwright)
  (:export #:playwright-error))

(in-package #:nodecode-playwright)

(nlk:define-peripheral playwright :not-running t)
