;;;; package.lisp --- the NODECODE-SUBFINDER package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; SUBFINDER is a nickname so an eval form reads
;;;; (subfinder:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and SUBFINDER-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; built at all.

(defpackage #:nodecode-subfinder
  (:use #:cl)
  (:nicknames #:subfinder)
  (:export #:subfinder-error))

(in-package #:nodecode-subfinder)

(nlk:define-peripheral subfinder :not-running t)
