;;;; nodecode-zap.asd --- OWASP ZAP's REST API as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `zap' section, registers the tools cell.lisp lists and puts the
;;;; workflow on the manual as (help :zap).
;;;;
;;;; Written for Nodecode from ZAP's documented API; no code of ZAP's is in
;;;; here. ZAP itself is the operator's install, running as a daemon this
;;;; cell talks to over HTTP.

(defsystem "nodecode-zap"
  :description "OWASP ZAP spidering, active scans, alerts and reports through its REST API, inside an operator-set scope"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "scope")
               (:file "wire")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-zap/test"))))

(defsystem "nodecode-zap/test"
  :description "ZAP cell tests. Registered into the shared nodecode.test registry; RUN-ZAP-TESTS filters by the ZAP-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-zap" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-zap-tests)))
