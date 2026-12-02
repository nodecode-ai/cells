;;;; package.lisp --- the NODECODE-TRIVY package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; TRIVY is a nickname so an eval form reads
;;;; (trivy:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and TRIVY-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; built at all.

(defpackage #:nodecode-trivy
  (:use #:cl)
  (:nicknames #:trivy)
  (:export #:trivy-error))

(in-package #:nodecode-trivy)

(nlk:define-peripheral trivy :not-running t)
