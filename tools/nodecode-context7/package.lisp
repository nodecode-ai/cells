;;;; package.lisp --- the NODECODE-CONTEXT7 package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; CONTEXT7 is a nickname so an eval form reads
;;;; (context7:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and CONTEXT7-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-context7
  (:use #:cl)
  (:nicknames #:context7)
  (:export #:context7-error))

(in-package #:nodecode-context7)

(nlk:define-peripheral context7 :not-running t)
