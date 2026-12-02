;;;; package.lisp --- the NODECODE-ZAP package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; ZAP is a nickname so an eval form reads
;;;; (zap:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and ZAP-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-zap
  (:use #:cl)
  (:nicknames #:zap)
  (:export #:zap-error))

(in-package #:nodecode-zap)

(nlk:define-peripheral zap :not-running t)
