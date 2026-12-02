;;;; nodecode-semgrep.asd --- Semgrep static analysis as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `semgrep' section, registers the tools cell.lisp lists and puts
;;;; the workflow on the manual as (help :semgrep).
;;;;
;;;; Written for Nodecode from Semgrep's documented command line, JSON and
;;;; SARIF output; no code of Semgrep's is in here, and the CLI is not
;;;; vendored: the operator installs it.

(defsystem "nodecode-semgrep"
  :description "Semgrep static analysis of local code with registry or local rules; findings by rule, severity and line, matched code never shown"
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
  :in-order-to ((test-op (test-op "nodecode-semgrep/test"))))

(defsystem "nodecode-semgrep/test"
  :description "Semgrep cell tests. Registered into the shared nodecode.test registry; RUN-SEMGREP-TESTS filters by the SEMGREP-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-semgrep" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-semgrep-tests)))
