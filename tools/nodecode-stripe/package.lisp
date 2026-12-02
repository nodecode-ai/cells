;;;; package.lisp --- the NODECODE-STRIPE package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it. It takes no STRIPE nickname: Quicklisp carries a
;;;; Stripe client whose package is STRIPE, and the two must load side by
;;;; side. SETTING comes from the NLE:DEFINE-CELL declaration in cell.lisp,
;;;; which loads last. FAIL and STRIPE-ERROR come from NLK:DEFINE-PERIPHERAL,
;;;; and are what a tool says when its call cannot be made at all.

(defpackage #:nodecode-stripe
  (:use #:cl)
  (:export #:stripe-error))

(in-package #:nodecode-stripe)

(nlk:define-peripheral stripe :not-running t)
