;;;; package.lisp --- the NODECODE-POSTGRES package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; POSTGRES is a nickname so an eval form reads
;;;; (postgres:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and POSTGRES-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-postgres
  (:use #:cl)
  (:nicknames #:postgres)
  (:export #:postgres-error))

(in-package #:nodecode-postgres)

(nlk:define-peripheral postgres :not-running t)
