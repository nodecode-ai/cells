;;;; package.lisp --- package and peripheral scaffold for nodecode-honcho.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Note: NLE:DEFINE-CELL in cell.lisp defines SETTING, START-CELL, and
;;;; STOP-CELL in this package and exports START-CELL at load time.

(defpackage #:nodecode-honcho
  (:use #:cl)
  (:export #:honcho-error
           #:honcho-error-detail
           #:honcho-config
           #:honcho-status
           #:honcho-search
           #:honcho-chat
           #:honcho-remember
           #:honcho-context
           #:honcho-card
           #:honcho-flush
           #:honcho-pause
           #:honcho-resume))

(in-package #:nodecode-honcho)

(nlk:define-peripheral honcho :not-running t :lock "honcho")
