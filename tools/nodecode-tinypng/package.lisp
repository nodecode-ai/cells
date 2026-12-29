;;;; package.lisp --- the NODECODE-TINYPNG package: the cell's tool and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it. SETTING comes from the NLE:DEFINE-CELL
;;;; declaration in cell.lisp, which loads last. FAIL and TINYPNG-ERROR come
;;;; from NLK:DEFINE-PERIPHERAL, and are what the tool says when its call
;;;; cannot be made at all.

(defpackage #:nodecode-tinypng
  (:use #:cl)
  (:export #:tinypng-error))

(in-package #:nodecode-tinypng)

(nlk:define-peripheral tinypng :not-running t)
