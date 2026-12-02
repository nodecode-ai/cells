;;;; nodecode-nuclei.asd --- template-based vulnerability scans with Nuclei, as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `nuclei' section, registers the two tools cell.lisp lists and
;;;; puts the workflow on the manual as (help :nuclei).
;;;;
;;;; Written for Nodecode from Nuclei's documented command line and JSON
;;;; lines; no code or template of Nuclei's is in here. Nuclei and its
;;;; templates are the operator's install, run as a child process.

(defsystem "nodecode-nuclei"
  :description "Template-based vulnerability scans with ProjectDiscovery's Nuclei, inside an operator-set scope, as tools the model calls"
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
  :in-order-to ((test-op (test-op "nodecode-nuclei/test"))))

(defsystem "nodecode-nuclei/test"
  :description "Nuclei cell tests. Registered into the shared nodecode.test registry; RUN-NUCLEI-TESTS filters by the NUCLEI-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-nuclei" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-nuclei-tests)))
