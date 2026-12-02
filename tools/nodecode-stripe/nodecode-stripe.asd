;;;; nodecode-stripe.asd --- Stripe's customers, invoices, subscriptions, charges and payments as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `stripe' section, registers the tools cell.lisp lists and puts
;;;; the workflow on the manual as (help :stripe).
;;;;
;;;; Written for Nodecode from Stripe's documented REST API; no code of
;;;; Stripe's is in here.

(defsystem "nodecode-stripe"
  :description "Stripe balance, customers, invoices, subscriptions, charges and payments through its REST API; read-only unless the operator allows writes, live or test mode on every answer"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "wire")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-stripe/test"))))

(defsystem "nodecode-stripe/test"
  :description "Stripe cell tests. Registered into the shared nodecode.test registry; RUN-STRIPE-TESTS filters by the STRIPE-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-stripe" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-stripe-tests)))
