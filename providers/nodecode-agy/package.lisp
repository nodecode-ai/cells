;;;; package.lisp --- the nodecode-agy cell package.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; One package, named after the system, which is how the folder loader finds
;;;; START-CELL. NLK:DEFINE-PERIPHERAL gives the package its condition, FAIL,
;;;; the settings variable *AGY* and RUNNING-SETTINGS.

(defpackage #:nodecode-agy
  (:use #:cl))

(in-package #:nodecode-agy)

(nlk:define-peripheral agy :not-running t)
