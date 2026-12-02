;;;; nodecode-ffuf.asd --- web fuzzing with ffuf, as a tool the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `ffuf' section, registers ffuf_fuzz and puts the workflow on
;;;; the manual as (help :ffuf).
;;;;
;;;; Written for Nodecode from ffuf's documented command line and JSON
;;;; lines; no code of ffuf's is in here. ffuf itself is the operator's
;;;; install, run as a child process.

(defsystem "nodecode-ffuf"
  :description "Web content discovery and fuzzing with ffuf, inside an operator-set scope, as a tool the model calls"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "cli")
               (:file "scope")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-ffuf/test"))))

(defsystem "nodecode-ffuf/test"
  :description "ffuf cell tests. Registered into the shared nodecode.test registry; RUN-FFUF-TESTS filters by the FFUF-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-ffuf" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-ffuf-tests)))
