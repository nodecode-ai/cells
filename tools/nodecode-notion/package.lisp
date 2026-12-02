;;;; package.lisp --- the NODECODE-NOTION package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; NOTION is a nickname so an eval form reads
;;;; (notion:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and NOTION-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-notion
  (:use #:cl)
  (:nicknames #:notion)
  (:export #:notion-error))

(in-package #:nodecode-notion)

(nlk:define-peripheral notion :not-running t)
