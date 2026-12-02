;;;; package.lisp --- the NODECODE-EXA package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; EXA is a nickname so an eval form reads
;;;; (exa:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and EXA-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-exa
  (:use #:cl)
  (:nicknames #:exa)
  (:export #:exa-error))

(in-package #:nodecode-exa)

(nlk:define-peripheral exa :not-running t)
