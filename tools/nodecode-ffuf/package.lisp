;;;; package.lisp --- the NODECODE-FFUF package: the cell's tool and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; FFUF is a nickname so an eval form reads
;;;; (ffuf:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and FFUF-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; built at all.

(defpackage #:nodecode-ffuf
  (:use #:cl)
  (:nicknames #:ffuf)
  (:export #:ffuf-error))

(in-package #:nodecode-ffuf)

(nlk:define-peripheral ffuf :not-running t)
