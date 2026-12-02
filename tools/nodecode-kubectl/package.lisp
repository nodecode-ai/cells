;;;; package.lisp --- the NODECODE-KUBECTL package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; KUBECTL is a nickname so an eval form reads
;;;; (kubectl:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and KUBECTL-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; built at all.

(defpackage #:nodecode-kubectl
  (:use #:cl)
  (:nicknames #:kubectl)
  (:export #:kubectl-error))

(in-package #:nodecode-kubectl)

(nlk:define-peripheral kubectl :not-running t)
