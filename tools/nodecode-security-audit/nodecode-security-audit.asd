;;;; nodecode-security-audit.asd --- a knowledge cell: Cloudflare's security-audit
;;;; skill, read by the index and never loaded.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; One prose define-skill, security-audit.lisp, which the index lists and
;;;; (help 'security-audit) reads; skill/ beside it is Cloudflare's
;;;; skills/security-audit folder, unchanged, whose guides, schema and
;;;; validators that skill names. Nothing here is compiled or run at boot.

(eval-when (:load-toplevel :execute)
  (unless (find-package "NODECODE.KERNEL")
    (defpackage "NODECODE.KERNEL" (:use #:cl) (:export #:layer))))

(defsystem "nodecode-security-audit"
  :description "Cloudflare's security-audit skill: multi-phase security audits with independently verified, machine-readable findings"
  :license "MIT"
  :version "0.1.0"
  :class nodecode.kernel:layer
  :depends-on ("nodecode")
  :defsystem-depends-on ("nodecode")
  :properties ((:knowledge . t))
  :components ()
  :in-order-to ((test-op (test-op "nodecode-security-audit/test"))))

(defsystem "nodecode-security-audit/test"
  :description "Security audit knowledge cell tests: folder contract, skill index entry, and companion guides."
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode-security-audit" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-security-audit-tests)))
