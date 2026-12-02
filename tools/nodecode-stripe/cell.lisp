;;;; cell.lisp --- the primer, the section, the key, the /stripe command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "stripe": {"api_key_env": "STRIPE_API_KEY", "allow_writes": false,
;;;;              "allow_live_writes": false, "max_results": 10}
;;;; A vetoed section ("enabled": false) installs nothing. The key is read
;;;; from the environment variable api_key_env names (or, second, the
;;;; section's api_key) and sent only in the Authorization header.

(in-package #:nodecode-stripe)

(defparameter +primer+
  "Stripe is available through the nodecode-stripe cell: the operator's Stripe account, read
through its API. Every answer opens with the mode the key works in: [Stripe LIVE mode] is real
customers and real money, [Stripe test mode] is not.
  stripe_balance          the balance, available and pending, per currency.
  stripe_list             customers, invoices, subscriptions, charges or payment_intents,
                          newest first; filter by created date, customer, status; page with
                          starting_after.
  stripe_get              one object by id (cus_, in_, sub_, ch_/py_, pi_), with metadata
                          and an invoice's lines.
  stripe_search           Stripe's search language: email:'ann@example.com',
                          status:'past_due', metadata['order_id']:'6735', AND / OR.
  stripe_create_customer  writes: only when the operator allowed writes
  stripe_update           (allow_writes, and allow_live_writes for a live key). update sets
  stripe_refund           description or metadata and nothing else; refund sends money back.
How to work: amounts read in currency units with their code (10.50 USD); a refund's amount
is sent in the smallest unit (1050 for 10.50 USD) - say the amount back before refunding, and
refund only what the person asked for. A write that may not have landed is repeated with the
idempotency_key its answer named, so Stripe applies it once. The key and every client_secret
are never shown. The operator checks the connection with /stripe."
  "What (help :stripe) answers while the cell runs.")

(defun read-settings (values table)
  "The declared VALUES, plus the key: the environment variable api_key_env
names first, a literal api_key second, NIL when neither holds one."
  (declare (ignore table))
  (let* ((env (nlk:trimmed (or (getf values :api-key-env) "")))
         (literal (nlk:trimmed (or (getf values :api-key) "")))
         (from-env (and (plusp (length env))
                        (let ((value (nle::credential-env env)))
                          (and value (plusp (length (nlk:trimmed value)))
                               (nlk:trimmed value))))))
    (list* :api-key (or from-env (and (plusp (length literal)) literal))
           values)))

(defun run-command (args session-id)
  "One /stripe invocation: one balance read, which proves the key and shows
its mode."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (let ((*secrets* nil))
        (handler-case
            (let ((object (call-api :get "balance")))
              (scrub (format nil "~a~%Stripe at ~a accepted the ~:[secret~;restricted~] key from api_key_env; API version ~a; writes ~a~%~a"
                             (mode-line object) (base-url) (uiop:string-prefix-p "rk_" (api-key))
                             (or (stripe-version) "the account's default")
                             (cond ((not (setting :allow-writes)) "off")
                                   ((or (eq (key-mode) :test) (setting :allow-live-writes)) "on")
                                   (t "on in test mode only (allow_live_writes is off)"))
                             (balance-text object))))
          (stripe-error (condition) (scrub (labelled (stripe-error-detail condition))))))
      (format nil "/stripe takes nothing, and checks the connection and the key with one balance read; it read ~s" args)))

(nle:define-cell stripe
  (:section ("stripe")
    (:guide "create a restricted key at https://dashboard.stripe.com/apikeys (a test-mode one first) with read access to what the model may see, and put it in the environment variable api_key_env names (STRIPE_API_KEY)")
    ("base_url" :string :default "https://api.stripe.com"
     :doc "where Stripe's API answers: https://, or http:// on this machine (a local stripe-mock)")
    ("api_key_env" :env :default "STRIPE_API_KEY"
     :doc "the environment variable holding the Stripe key; a restricted key (rk_) is the safest")
    ("api_key" :secret
     :doc "a key written here instead of named in api_key_env; the environment variable wins")
    ("stripe_version" :string :default "2026-11-18.endive"
     :doc "the Stripe-Version header every call sends, so answers keep the shape this cell reads; account sends none and the account's default version answers")
    ("allow_writes" :boolean :default nil
     :doc "let the model call stripe_create_customer, stripe_update and stripe_refund; off, they are refused before any request")
    ("allow_live_writes" :boolean :default nil
     :doc "with allow_writes, let those writes run with a live key (sk_live_, rk_live_, or one whose mode is unknown) too; off, writes run in test mode only")
    ("timeout" :integer :default 30 :min 1
     :doc "how long one API call may take, in seconds")
    ("max_results" :integer :default 10 :min 1
     :doc "the most objects one list or search asks for, and the default; Stripe's own ceiling is 100")
    ("max_chars" :integer :default 20000 :min 1000
     :doc "how many characters one answer carries"))
  (:settings #'read-settings)
  (:help :stripe
         "stripe: Stripe balance, customers, invoices, subscriptions, charges and payments - (help :stripe)"
         +primer+)
  (:tool "stripe_balance"
         (no-arguments "The Stripe account's balance per currency, available and pending, in currency units.")
         #'balance)
  (:tool "stripe_list" (nlk:contract 'list-objects) #'list-objects)
  (:tool "stripe_get" (nlk:contract 'get-object) #'get-object)
  (:tool "stripe_search" (nlk:contract 'search-objects) #'search-objects)
  (:tool "stripe_create_customer" (nlk:contract 'create-customer) #'create-customer)
  (:tool "stripe_update" (nlk:contract 'update-object) #'update-object)
  (:tool "stripe_refund" (nlk:contract 'refund) #'refund)
  (:command "stripe" 'run-command
            :description "Stripe: check the connection, the key and its mode with one balance read"
            :session nil))
