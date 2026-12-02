;;;; package.lisp --- the NODECODE-DOCKER package: the cell's tools and its condition.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The package is named after the system, which is how the folder loader
;;;; finds START-CELL in it; DOCKER is a nickname so an eval form reads
;;;; (docker:...). SETTING comes from the NLE:DEFINE-CELL declaration in
;;;; cell.lisp, which loads last. FAIL and DOCKER-ERROR come from
;;;; NLK:DEFINE-PERIPHERAL, and are what a tool says when its call cannot be
;;;; made at all.

(defpackage #:nodecode-docker
  (:use #:cl)
  (:nicknames #:docker)
  (:export #:docker-error))

(in-package #:nodecode-docker)

(nlk:define-peripheral docker :not-running t)
