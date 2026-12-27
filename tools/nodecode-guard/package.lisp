;;;; package.lisp --- the guard's package and its running settings.
;;;;
;;;; SPDX-License-Identifier: MIT

(defpackage #:nodecode-guard
  (:use #:cl)
  (:export #:writing))

(in-package #:nodecode-guard)

(nlk:define-peripheral guard :not-running t)
