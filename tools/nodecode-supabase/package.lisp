;;;; package.lisp --- the NODECODE-SUPABASE package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; SUPABASE is a nickname so an eval form reads
;;;; (supabase:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and SUPABASE-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-supabase
  (:use #:cl)
  (:nicknames #:supabase)
  (:export #:supabase-error))

(in-package #:nodecode-supabase)

(nlk:define-peripheral supabase :not-running t)
