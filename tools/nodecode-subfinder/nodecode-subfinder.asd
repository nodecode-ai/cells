;;;; nodecode-subfinder.asd --- passive subdomain discovery with subfinder, as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `subfinder' section, registers the two tools cell.lisp lists
;;;; and puts the workflow on the manual as (help :subfinder).
;;;;
;;;; Written for Nodecode from subfinder's documented command line and JSON
;;;; lines; no code of subfinder's is in here. subfinder itself is the
;;;; operator's install, run as a child process.

(defsystem "nodecode-subfinder"
  :description "Passive subdomain discovery with ProjectDiscovery's subfinder, as tools the model calls"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "cli")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-subfinder/test"))))

(defsystem "nodecode-subfinder/test"
  :description "subfinder cell tests. Registered into the shared nodecode.test registry; RUN-SUBFINDER-TESTS filters by the SUBFINDER-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-subfinder" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-subfinder-tests)))
