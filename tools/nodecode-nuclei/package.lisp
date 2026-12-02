;;;; package.lisp --- the NODECODE-NUCLEI package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; NUCLEI is a nickname so an eval form reads
;;;; (nuclei:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and NUCLEI-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; built at all.

(defpackage #:nodecode-nuclei
  (:use #:cl)
  (:nicknames #:nuclei)
  (:export #:nuclei-error))

(in-package #:nodecode-nuclei)

(nlk:define-peripheral nuclei :not-running t)
