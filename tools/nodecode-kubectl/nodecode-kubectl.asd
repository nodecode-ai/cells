;;;; nodecode-kubectl.asd --- read-only kubectl: get, describe, logs, events and top as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `kubectl' section, registers the six tools cell.lisp lists and
;;;; puts the workflow on the manual as (help :kubectl).
;;;;
;;;; Written for Nodecode from kubectl's documented command line; no code of
;;;; Kubernetes' is in here. kubectl itself is the operator's install, run as
;;;; a child process against the operator's own kubeconfig.

(defsystem "nodecode-kubectl"
  :description "Read-only Kubernetes through kubectl: get, describe, logs, events and top, Secrets always refused and env values redacted"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "cli")
               (:file "redact")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-kubectl/test"))))

(defsystem "nodecode-kubectl/test"
  :description "kubectl cell tests. Registered into the shared nodecode.test registry; RUN-KUBECTL-TESTS filters by the KUBECTL-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-kubectl" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-kubectl-tests)))
