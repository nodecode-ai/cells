;;;; nodecode-trivy.asd --- Trivy vulnerability, secret and misconfiguration scans as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `trivy' section, registers the six scan tools cell.lisp lists
;;;; and puts the workflow on the manual as (help :trivy).
;;;;
;;;; Written for Nodecode from Trivy's documented command line and JSON
;;;; report; no code of Trivy's is in here. Trivy itself is the operator's
;;;; install, run as a child process.

(defsystem "nodecode-trivy"
  :description "Trivy scans of filesystems, container images, repositories, IaC and SBOMs, as tools the model calls"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "cli")
               (:file "report")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-trivy/test"))))

(defsystem "nodecode-trivy/test"
  :description "Trivy cell tests. Registered into the shared nodecode.test registry; RUN-TRIVY-TESTS filters by the TRIVY-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-trivy" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-trivy-tests)))
