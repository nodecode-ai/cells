;;;; cell-test.lisp --- the stripe cell against a stubbed Stripe API.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test touches the network: NLK:HTTP is stubbed to answer by method and
;;;; URL, and records every request with its headers and body. Under test:
;;;; the request each tool sends and how its values are encoded, that the key
;;;; rides only its header and never reaches an answer, that client_secret
;;;; never does either, the mode line on every answer, the write switches,
;;;; how Stripe's refusals read, and how amounts and objects are shown.

(in-package #:nodecode.test)

(define-test-slice "stripe" "STRIPE-CELL-" :start nodecode-stripe:start-cell)

(define-cell-lifecycle-tests "stripe"
  (:help :stripe)
  (:command "stripe")
  (:running
   (is (equal "https://api.stripe.com" (nodecode-stripe::setting :base-url)) "Stripe's API by default")
   (is (equal "2026-11-18.endive" (nodecode-stripe::setting :stripe-version)) "a pinned API version")
   (is (null (nodecode-stripe::setting :allow-writes)) "writes are off by default")
   (is (null (nodecode-stripe::setting :allow-live-writes)) "and live writes too")
   (is (nle::find-tool "stripe_balance") "the tools are registered")
   (is (nle::find-tool "stripe_refund") "all seven"))
  (:stopped
   (is (null (nle::find-tool "stripe_list")) "and stop takes them back"))
  (:refused ("timeout" 0)
            ("max_results" 0)
            ("max_chars" 10)))

;; Fake keys, short of the shape secret scanners match on purpose.
(defparameter +stripe-test-key+ "sk_test_nodecode_fake_1"
  "A test-mode key the tests start the cell with.")

(defparameter +stripe-live-key+ "rk_live_nodecode_fake_2"
  "A live-mode restricted key.")

(defvar *stripe-requests* nil
  "(METHOD URL HEADERS CONTENT) of every request the stub saw, newest first.")

(defmacro with-stripe ((&key (start `(stripe-start "api_key" +stripe-test-key+))) routes &body body)
  "BODY with the cell started by START and NLK:HTTP answering by method and
URL: ROUTES are (METHOD FRAGMENT FORM), tried in order, FORM answering
(values TEXT STATUS)."
  `(let ((*stripe-requests* nil))
     (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                 (push (list method url (getf options :headers) (getf options :content))
                                       *stripe-requests*)
                                 (cond ,@(loop for (verb fragment form) in routes
                                               collect `((and (eq ,verb method) (search ,fragment url)) ,form))
                                       (t (values "{\"error\":{\"type\":\"api_error\",\"message\":\"unexpected\"}}" 500))))
       (with-cell-stop (,start)
         ,@body))))

(defun stripe-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "stripe-call" name arguments)))

(defun stripe-json (text)
  "TEXT with ' for \", so a fixture reads as JSON."
  (substitute #\" #\' text))

(defun stripe-header (name)
  "Header NAME of the newest request."
  (cdr (assoc name (third (first *stripe-requests*)) :test #'string-equal)))

(defun stripe-url ()
  "The newest request's URL."
  (second (first *stripe-requests*)))

(defun stripe-body ()
  "The newest request's form body."
  (fourth (first *stripe-requests*)))

(defun stripe-unix (year month day)
  "YEAR-MONTH-DAY 00:00 UTC as Unix seconds."
  (- (encode-universal-time 0 0 0 day month year 0) (encode-universal-time 0 0 0 1 1 1970 0)))

(defparameter *stripe-balance*
  (stripe-json "{'object':'balance','livemode':false,'available':[{'amount':12050,'currency':'usd'},{'amount':500,'currency':'jpy'}],'pending':[{'amount':-300,'currency':'usd'}]}")
  "A test-mode balance in two currencies, one pending amount negative.")

(defparameter *stripe-customers*
  (stripe-json "{'object':'list','url':'/v1/customers','has_more':true,'data':[
 {'id':'cus_1','object':'customer','name':'Ann Lee','email':'ann@example.com','created':1764633600,'livemode':false,'balance':-500,'currency':'usd','metadata':{'tier':'gold'}},
 {'id':'cus_2','object':'customer','name':null,'email':null,'created':1764547200,'livemode':false,'delinquent':true,'metadata':{}}]}")
  "Two customers and more after them.")

(defparameter +stripe-client-secret+ "pi_3Abc_secret_Zq81Lm"
  "The client_secret the payment intent fixture carries.")

(defparameter *stripe-intent*
  (stripe-json (format nil "{'id':'pi_3Abc','object':'payment_intent','amount':2000,'amount_received':0,'currency':'eur','status':'requires_action','customer':'cus_1','description':'pay at https://hooks.example/pay?payment_intent_client_secret=~a','created':1764633600,'livemode':false,'client_secret':'~a','next_action':{'type':'redirect_to_url','redirect_to_url':{'url':'https://hooks.example/redirect?payment_intent_client_secret=~a'}},'metadata':{'order':'6735'}}"
                       +stripe-client-secret+ +stripe-client-secret+ +stripe-client-secret+))
  "A payment intent waiting on the customer, its client_secret in two places.")

(defparameter *stripe-invoice*
  (stripe-json "{'id':'in_9','object':'invoice','number':'ABC-0007','status':'open','currency':'usd','total':4999,'amount_paid':0,'amount_remaining':4999,'customer':'cus_1','created':1764633600,'due_date':1765238400,'livemode':false,'hosted_invoice_url':'https://invoice.example/i/9','parent':{'type':'subscription_details','subscription_details':{'subscription':'sub_5'}},'lines':{'object':'list','data':[{'description':'Pro plan','amount':4999,'currency':'usd','quantity':1}]},'metadata':{}}")
  "An open invoice of a subscription, in the shape API versions since 2025 answer.")

(defparameter *stripe-subscription*
  (stripe-json "{'id':'sub_5','object':'subscription','status':'active','customer':'cus_1','created':1764633600,'cancel_at_period_end':true,'livemode':false,'items':{'object':'list','data':[{'id':'si_1','quantity':2,'current_period_end':1767225600,'price':{'id':'price_7','unit_amount':2000,'currency':'usd','recurring':{'interval':'month','interval_count':1}}}]}}")
  "An active subscription of two seats that cancels at period end.")

(defparameter *stripe-refund*
  (stripe-json "{'id':'re_1','object':'refund','amount':1050,'currency':'usd','status':'succeeded','charge':'ch_1','payment_intent':'pi_3Abc','reason':'requested_by_customer','created':1764633600}")
  "A refund that went through.")

(defun stripe-unmarked (text)
  "TEXT without its [redacted] marks, so what is left can be searched for a leak."
  (let ((text (or text "")))
    (loop for at = (search "[redacted]" text)
          while at
          do (setf text (concatenate 'string (subseq text 0 at) (subseq text (+ at 10)))))
    text))

;;; --- the key ---------------------------------------------------------------

(deftest stripe-cell-the-key-rides-its-header-only ()
  (with-stripe () ((:get "/v1/balance" (values *stripe-balance* 200)))
    (let ((answer (stripe-call "stripe_balance" "{}")))
      (is (equal "https://api.stripe.com/v1/balance" (stripe-url)) "GET /v1/balance")
      (is (equal (format nil "Bearer ~a" +stripe-test-key+) (stripe-header "Authorization")) "the key rides Authorization")
      (is (equal "2026-11-18.endive" (stripe-header "Stripe-Version")) "with the pinned version")
      (is (null (search +stripe-test-key+ (stripe-url))) "never the URL")
      (is (null (search +stripe-test-key+ answer)) "and never the answer")
      (is (search "[Stripe test mode]" answer) "the answer opens with its mode")
      (is (search "available: 120.50 USD, 500 JPY" answer) "amounts in currency units, a zero-decimal one whole")
      (is (search "pending: -3.00 USD" answer) "a negative amount keeps its sign"))))

(deftest stripe-cell-no-key-is-refused-before-a-request ()
  (with-stripe (:start (stripe-start)) ()
    (let ((answer (stripe-call "stripe_balance" "{}")))
      (is (search "no Stripe API key" answer) "the missing key is said")
      (is (search "STRIPE_API_KEY" answer) "with where it goes")
      (is (null *stripe-requests*) "before any request"))))

(deftest stripe-cell-a-key-that-cannot-be-one-is-refused ()
  (with-stripe (:start (stripe-start "api_key" (format nil "sk_test_abc~c~cX-Evil: 1" #\Return #\Newline))) ()
    (let ((answer (stripe-call "stripe_balance" "{}")))
      (is (search "is not a Stripe key" answer) "a key holding a line break is refused")
      (is (null *stripe-requests*) "so it never reaches a header")))
  (with-stripe (:start (stripe-start "api_key" "red")) ()
    (let ((answer (stripe-call "stripe_balance" "{}")))
      (is (search "is not a Stripe key" answer) "a key of three letters is refused")
      (is (null *stripe-requests*) "before any request"))))

(deftest stripe-cell-scrub-never-loops-on-a-secret-inside-its-mark ()
  (with-stripe (:start (stripe-start "api_key" "redact")) ()
    (let ((scrubbed (nodecode-stripe::scrub "[redacted] key=redact; redacted again")))
      (is (stringp scrubbed) "a key that [redacted] contains scrubs and returns")
      (is (null (search "redact" (stripe-unmarked scrubbed))) "and leaves none of it behind"))
    (let ((answer (stripe-call "stripe_balance" "{}")))
      (is (search "is not a Stripe key" answer) "the tool refuses it, and ends")))
  (with-stripe (:start (stripe-start "api_key" "red")) ()
    (is (equal "a red [redacted] line" (nodecode-stripe::scrub "a red [redacted] line")) "a three-letter key is below the scrub floor, and the text comes back as it was"))
  (with-stripe () ()
    (let ((nodecode-stripe::*secrets* (list "redact")))
      (is (null (search "redact" (stripe-unmarked (nodecode-stripe::scrub "[redacted] redact")))) "a seen secret of redact is scrubbed too, without a loop")))
  (with-stripe () ()
    (let ((nodecode-stripe::*secrets* (list "red")))
      (is (equal "[redacted] red" (nodecode-stripe::scrub "[redacted] red")) "a seen secret of three letters is below the floor and ends"))))

;;; --- base_url ---------------------------------------------------------------

(deftest stripe-cell-base-url-must-be-plain ()
  (dolist (bad '("https://evil.test\\@api.stripe.com" "https://user@api.stripe.com" "https://api.stripe.com?x=1"
                 "https://api.stripe.com#frag" "http://api.stripe.com" "https://api.stripe.com:99999" "ftp://api.stripe.com"))
    (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "base_url" bad)) ()
      (let ((answer (stripe-call "stripe_balance" "{}")))
        (is (search "base_url" answer) (format nil "~a is refused" bad))
        (is (null *stripe-requests*) (format nil "and ~a gets no request" bad)))))
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "base_url" "HTTP://127.0.0.1:12111/")) ((:get "/v1/balance" (values *stripe-balance* 200)))
    (stripe-call "stripe_balance" "{}")
    (is (equal "http://127.0.0.1:12111/v1/balance" (stripe-url)) "http to this machine is allowed, its scheme read without case")))

(deftest stripe-cell-stripe-version-pins-or-defers ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "stripe_version" "Account")) ((:get "/v1/balance" (values *stripe-balance* 200)))
    (stripe-call "stripe_balance" "{}")
    (is (null (stripe-header "Stripe-Version")) "account sends no Stripe-Version, so the account's default answers"))
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "stripe_version" "2025-01-01 X")) ()
    (is (search "is not an API version" (stripe-call "stripe_balance" "{}")) "a version with a blank is refused")
    (is (null *stripe-requests*) "before any request")))

;;; --- stripe_list --------------------------------------------------------------

(deftest stripe-cell-list-encodes-every-value ()
  (with-stripe () ((:get "/v1/customers" (values *stripe-customers* 200)))
    (let ((answer (stripe-call "stripe_list" "{\"resource\": \"customers\", \"email\": \"ann@example.com&limit=100\", \"created_after\": \"2026-11-01\"}")))
      (is (search "email=ann%40example.com%26limit%3D100" (stripe-url)) "a value is percent-encoded and adds no parameter")
      (is (= 1 (count-matches "limit=" (stripe-url))) "so limit is sent once")
      (is (search "limit=10" (stripe-url)) "max_results by default")
      (is (search (format nil "created%5Bgte%5D=~d" (stripe-unix 2026 11 1)) (stripe-url)) "a date becomes created[gte] in Unix seconds")
      (is (search "1. cus_1 - Ann Lee <ann@example.com> - created 2025-12-02 00:00 UTC - balance -5.00 USD" answer) "a customer on one line")
      (is (search "2. cus_2 - (no name or email)" answer) "one with neither")
      (is (search "delinquent" answer) "a delinquent one says so")
      (is (search "more: starting_after=cus_2" answer) "the next page is named"))))

(defun count-matches (needle haystack)
  "How many times NEEDLE occurs in HAYSTACK."
  (loop with start = 0
        for at = (search needle haystack :start2 start)
        while at
        count t
        do (setf start (1+ at))))

(deftest stripe-cell-list-refuses-what-does-not-apply ()
  (with-stripe () ()
    (is (search "status filters invoices and subscriptions only" (stripe-call "stripe_list" "{\"resource\": \"customers\", \"status\": \"paid\"}")) "status on customers is refused")
    (is (search "email filters customers only" (stripe-call "stripe_list" "{\"resource\": \"invoices\", \"email\": \"a@b.c\"}")) "email on invoices is refused")
    (is (search "status for invoices is one of" (stripe-call "stripe_list" "{\"resource\": \"invoices\", \"status\": \"late\"}")) "an unknown status is refused")
    (is (search "must be a Stripe id starting with cus_" (stripe-call "stripe_list" "{\"resource\": \"invoices\", \"customer\": \"cus_1/../refunds\"}")) "an id that would leave its path is refused")
    (is (search "starting with sub_" (stripe-call "stripe_list" "{\"resource\": \"subscriptions\", \"starting_after\": \"cus_1\"}")) "starting_after must be of the listed kind")
    (is (search "limit is 1 to 10" (stripe-call "stripe_list" "{\"resource\": \"charges\", \"limit\": 11}")) "a limit past max_results is refused")
    (is (search "created_after is a UTC date" (stripe-call "stripe_list" "{\"resource\": \"charges\", \"created_after\": \"2026-13-01\"}")) "a date that is none is refused")
    (is (search "created_before is a UTC date" (stripe-call "stripe_list" "{\"resource\": \"charges\", \"created_before\": \"yesterday\"}")) "and words are not a date")
    (is (null *stripe-requests*) "and none of them made a request")))

(deftest stripe-cell-list-reads-dates-and-times ()
  (with-stripe () ((:get "/v1/charges" (values "{\"object\":\"list\",\"has_more\":false,\"data\":[]}" 200)))
    (let ((answer (stripe-call "stripe_list" "{\"resource\": \"charges\", \"created_before\": \"2026-11-01T09:30:00Z\", \"payment_intent\": \"pi_3Abc\"}")))
      (is (search (format nil "created%5Blte%5D=~d" (+ (stripe-unix 2026 11 1) (* 9 3600) (* 30 60))) (stripe-url)) "a date-time is read in UTC")
      (is (search "payment_intent=pi_3Abc" (stripe-url)) "charges filter by payment intent")
      (is (search "Stripe charges: 0 shown" answer) "an empty page says so")
      (is (search "(none)" answer) "with nothing under it"))))

;;; --- stripe_get ---------------------------------------------------------------

(deftest stripe-cell-get-checks-the-id-prefix ()
  (with-stripe () ()
    (is (search "starting with cus_" (stripe-call "stripe_get" "{\"resource\": \"customers\", \"id\": \"ch_1\"}")) "a charge id is not a customer's")
    (is (search "starting with in_" (stripe-call "stripe_get" "{\"resource\": \"invoices\", \"id\": \"in_1?expand[]=customer\"}")) "and nothing but the id reaches the path")
    (is (null *stripe-requests*) "before any request")))

(deftest stripe-cell-client-secrets-never-reach-an-answer ()
  (with-stripe () ((:get "/v1/payment_intents/pi_3Abc" (values *stripe-intent* 200)))
    (let ((answer (stripe-call "stripe_get" "{\"resource\": \"payment_intents\", \"id\": \"pi_3Abc\"}")))
      (is (equal "https://api.stripe.com/v1/payment_intents/pi_3Abc" (stripe-url)) "GET the intent by id")
      (is (search "pi_3Abc - 20.00 EUR - requires_action - customer cus_1" answer) "the intent on one line")
      (is (search "metadata: order=6735" answer) "with its metadata")
      (is (null (search +stripe-client-secret+ answer)) "the client_secret is in no answer")
      (is (null (search "_secret_" answer)) "not even inside a URL"))))

(deftest stripe-cell-get-shows-an-invoice-and-a-subscription ()
  (with-stripe () ((:get "/v1/invoices/in_9" (values *stripe-invoice* 200))
                   (:get "/v1/subscriptions/sub_5" (values *stripe-subscription* 200)))
    (let ((answer (stripe-call "stripe_get" "{\"resource\": \"invoices\", \"id\": \"in_9\"}")))
      (is (search "in_9 - ABC-0007 - open - total 49.99 USD, paid 0.00 USD, remaining 49.99 USD - customer cus_1 - subscription sub_5" answer) "an invoice, its subscription read from parent")
      (is (search "line: Pro plan - 49.99 USD x1" answer) "with its lines")
      (is (search "hosted invoice page: https://invoice.example/i/9" answer) "and its hosted page"))
    (let ((answer (stripe-call "stripe_get" "{\"resource\": \"subscriptions\", \"id\": \"sub_5\"}")))
      (is (search "sub_5 - active - customer cus_1 - items: price_7 20.00 USD/month x2" answer) "a subscription with its priced items")
      (is (search "period ends 2026-01-01 00:00 UTC" answer) "the period end read from its items")
      (is (search "cancels at period end" answer) "and that it ends there"))))

;;; --- stripe_search ------------------------------------------------------------

(deftest stripe-cell-search-sends-the-query-and-pages ()
  (with-stripe () ((:get "/v1/customers/search" (values (stripe-json "{'object':'search_result','has_more':true,'next_page':'WzE3NjQ2MzM2MDBd','total_count':3,'data':[{'id':'cus_1','object':'customer','email':'ann@example.com','livemode':false}]}") 200)))
    (let ((answer (stripe-call "stripe_search" "{\"resource\": \"customers\", \"query\": \"email:'ann@example.com'\", \"limit\": 1}")))
      (is (search "/v1/customers/search?query=email%3A%27ann%40example.com%27&limit=1" (stripe-url)) "the query is encoded whole")
      (is (search "1 shown of 3" answer) "the count and the total")
      (is (search "more: page=WzE3NjQ2MzM2MDBd" answer) "and the token for the next page"))
    (is (search "one line of text" (stripe-call "stripe_search" (format nil "{\"resource\": \"charges\", \"query\": \"a\\nb\"}"))) "a query of two lines is refused")))

;;; --- the mode -------------------------------------------------------------------

(deftest stripe-cell-every-answer-names-its-mode ()
  (with-stripe (:start (stripe-start "api_key" +stripe-live-key+)) ((:get "/v1/balance" (values (stripe-json "{'object':'balance','livemode':true,'available':[],'pending':[]}") 200)))
    (is (search "[Stripe LIVE mode: real customers and real money]" (stripe-call "stripe_balance" "{}")) "a live key's answer says LIVE")
    (is (search "[Stripe LIVE mode" (stripe-call "stripe_get" "{\"resource\": \"customers\", \"id\": \"ch_1\"}")) "and so does its refusal"))
  (with-stripe (:start (stripe-start "api_key" "ok_nodecode_fake_3")) ((:get "/v1/balance" (values (stripe-json "{'object':'balance','livemode':true,'available':[],'pending':[]}") 200)))
    (is (search "[Stripe LIVE mode" (stripe-call "stripe_balance" "{}")) "a key of no known kind is live when the answer says livemode"))
  (with-stripe (:start (stripe-start "api_key" "ok_nodecode_fake_3")) ()
    (is (search "[Stripe mode unknown" (stripe-call "stripe_get" "{\"resource\": \"customers\", \"id\": \"ch_1\"}")) "and unknown, treated as live, when nothing says")))

;;; --- writes ---------------------------------------------------------------------

(deftest stripe-cell-writes-are-off-by-default ()
  (with-stripe () ()
    (dolist (call '(("stripe_create_customer" "{\"email\": \"ann@example.com\"}")
                    ("stripe_update" "{\"resource\": \"customers\", \"id\": \"cus_1\", \"description\": \"x\"}")
                    ("stripe_refund" "{\"charge\": \"ch_1\"}")))
      (is (search "allow_writes is off" (stripe-call (first call) (second call))) (format nil "~a is refused" (first call))))
    (is (null *stripe-requests*) "before any request")))

(deftest stripe-cell-create-customer-posts-a-form-with-an-idempotency-key ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "allow_writes" t))
      ((:post "/v1/customers" (values (stripe-json "{'id':'cus_new','object':'customer','name':'Ann','email':'ann@example.com','livemode':false,'metadata':{'account_id':'42'}}") 200)))
    (let ((answer (stripe-call "stripe_create_customer" "{\"email\": \"ann@example.com\", \"name\": \"Ann\", \"metadata\": {\"account_id\": 42}}")))
      (is (eq :post (first (first *stripe-requests*))) "a POST")
      (is (equal "https://api.stripe.com/v1/customers" (stripe-url)) "to /v1/customers, nothing in the query")
      (is (equal "application/x-www-form-urlencoded" (stripe-header "content-type")) "form-encoded")
      (is (equal "email=ann%40example.com&name=Ann&metadata%5Baccount_id%5D=42" (stripe-body)) "metadata nested as metadata[key]")
      (is (uiop:string-prefix-p "nodecode-" (stripe-header "Idempotency-Key")) "with a fresh Idempotency-Key")
      (is (search (stripe-header "Idempotency-Key") answer) "which the answer names for a retry")
      (is (search "created customer" answer) "the customer is made")
      (is (search "[Stripe test mode]" answer) "in test mode"))))

(deftest stripe-cell-live-writes-need-their-own-switch ()
  (with-stripe (:start (stripe-start "api_key" +stripe-live-key+ "allow_writes" t)) ()
    (let ((answer (stripe-call "stripe_refund" "{\"charge\": \"ch_1\"}")))
      (is (search "allow_live_writes is off" answer) "a live key's write is refused")
      (is (search "LIVE mode" answer) "naming the mode")
      (is (null *stripe-requests*) "before any request")))
  (with-stripe (:start (stripe-start "api_key" "ok_nodecode_fake_3" "allow_writes" t)) ()
    (is (search "unknown mode, treated as live" (stripe-call "stripe_refund" "{\"charge\": \"ch_1\"}")) "so is a key whose mode is unknown"))
  (with-stripe (:start (stripe-start "api_key" +stripe-live-key+ "allow_writes" t "allow_live_writes" t))
      ((:post "/v1/refunds" (values (stripe-json "{'id':'re_1','object':'refund','amount':1050,'currency':'usd','status':'succeeded','charge':'ch_1','livemode':true}") 200)))
    (is (search "refund made" (stripe-call "stripe_refund" "{\"charge\": \"ch_1\"}")) "with both switches on it runs")))

(deftest stripe-cell-refund-checks-its-call ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "allow_writes" t))
      ((:post "/v1/refunds" (values *stripe-refund* 200)))
    (is (search "exactly one of charge and payment_intent" (stripe-call "stripe_refund" "{\"charge\": \"ch_1\", \"payment_intent\": \"pi_1\"}")) "not both")
    (is (search "exactly one of charge and payment_intent" (stripe-call "stripe_refund" "{}")) "and not neither")
    (is (search "positive whole number" (stripe-call "stripe_refund" "{\"charge\": \"ch_1\", \"amount\": -5}")) "a negative amount is refused")
    (is (search "idempotency_key is letters" (stripe-call "stripe_refund" "{\"charge\": \"ch_1\", \"idempotency_key\": \"a b\"}")) "so is a malformed idempotency key")
    (is (null *stripe-requests*) "none of them sent")
    (let ((answer (stripe-call "stripe_refund" "{\"charge\": \"ch_1\", \"amount\": 1050, \"reason\": \"requested_by_customer\", \"idempotency_key\": \"retry-1\"}")))
      (is (equal "charge=ch_1&amount=1050&reason=requested_by_customer" (stripe-body)) "the refund's form")
      (is (equal "retry-1" (stripe-header "Idempotency-Key")) "the given key is the one sent")
      (is (search "re_1 - 10.50 USD - succeeded - charge ch_1" answer) "and the refund reads back in currency units"))))

(deftest stripe-cell-update-sets-description-and-metadata-only ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "allow_writes" t))
      ((:post "/v1/subscriptions/sub_5" (values *stripe-subscription* 200)))
    (is (search "sets description or metadata" (stripe-call "stripe_update" "{\"resource\": \"subscriptions\", \"id\": \"sub_5\"}")) "a call with neither is refused")
    (is (search "a metadata key is 1 to 40 characters" (stripe-call "stripe_update" "{\"resource\": \"subscriptions\", \"id\": \"sub_5\", \"metadata\": {\"a[b]\": \"x\"}}")) "a key with brackets is refused")
    (is (null *stripe-requests*) "before any request")
    (stripe-call "stripe_update" "{\"resource\": \"subscriptions\", \"id\": \"sub_5\", \"description\": \"\", \"metadata\": {\"tier\": \"gold\", \"old\": \"\"}}")
    (is (equal "description=&metadata%5Bold%5D=&metadata%5Btier%5D=gold" (stripe-body)) "an empty string clears, the rest is set")))

;;; --- refusals ---------------------------------------------------------------------

(deftest stripe-cell-refusals-are-words-without-the-key ()
  (with-stripe () ((:get "/v1/balance" (values (stripe-json (format nil "{'error':{'type':'invalid_request_error','message':'Invalid API Key provided: ~a'}}" +stripe-test-key+)) 401))
                   (:get "/v1/charges" (values (stripe-json "{'error':{'type':'invalid_request_error','code':'secret_key_required','message':'This key lacks rak_charge_read.'}}") 403))
                   (:get "/v1/customers/cus_404" (values (stripe-json "{'error':{'type':'invalid_request_error','code':'resource_missing','param':'id','message':'No such customer: cus_404'}}") 404))
                   (:get "/v1/invoices" (values (stripe-json "{'error':{'type':'invalid_request_error','message':'Too many requests'}}") 429)))
    (let ((answer (stripe-call "stripe_balance" "{}")))
      (is (search "Stripe refused the API key (HTTP 401)" answer) "a bad key is said")
      (is (search "STRIPE_API_KEY" answer) "with where the key lives")
      (is (null (search +stripe-test-key+ answer)) "and the key Stripe echoed is scrubbed"))
    (is (search "restricted key (rk_) needs the permission" (stripe-call "stripe_list" "{\"resource\": \"charges\"}")) "a missing permission is said")
    (is (search "Stripe has no such object (HTTP 404, resource_missing): No such customer: cus_404" (stripe-call "stripe_get" "{\"resource\": \"customers\", \"id\": \"cus_404\"}")) "a missing object is said")
    (is (search "rate-limiting" (stripe-call "stripe_list" "{\"resource\": \"invoices\"}")) "and so is a rate limit")))

(deftest stripe-cell-an-unreachable-api-is-words ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "allow_writes" t)) ()
    (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                (error "connection reset talking with key ~a" +stripe-test-key+))
      (let ((answer (stripe-call "stripe_balance" "{}")))
        (is (search "did not answer" answer) "an unreachable API is said")
        (is (null (search +stripe-test-key+ answer)) "without the key the error carried"))
      (let ((answer (stripe-call "stripe_refund" "{\"charge\": \"ch_1\", \"idempotency_key\": \"retry-2\"}")))
        (is (search "repeat the call with idempotency_key \"retry-2\"" answer) "a write that may not have landed names its key for the retry")))))

;;; --- amounts, the command and the clip ------------------------------------------

(deftest stripe-cell-money-follows-the-currency ()
  (is (equal "10.50 USD" (nodecode-stripe::money 1050 "usd")) "two decimals by default")
  (is (equal "0.05 USD" (nodecode-stripe::money 5 "usd")) "small amounts keep their zeros")
  (is (equal "500 JPY" (nodecode-stripe::money 500 "jpy")) "zero-decimal currencies are whole")
  (is (equal "1.500 KWD" (nodecode-stripe::money 1500 "kwd")) "three-decimal currencies in thousandths")
  (is (equal "5.00 ISK" (nodecode-stripe::money 500 "isk")) "ISK as Stripe writes it, with two decimals")
  (is (equal "-3.00 USD" (nodecode-stripe::money -300 "usd")) "a negative amount")
  (is (null (nodecode-stripe::money nil "usd")) "and no amount is none"))

(deftest stripe-cell-the-command-proves-the-key ()
  (with-stripe () ((:get "/v1/balance" (values *stripe-balance* 200)))
    (let ((answer (nodecode-stripe::run-command "" nil)))
      (is (search "[Stripe test mode]" answer) "the command names the mode")
      (is (search "accepted the secret key" answer) "and the kind of key")
      (is (search "writes off" answer) "and whether writes run")
      (is (null (search +stripe-test-key+ answer)) "never the key itself")))
  (with-stripe (:start (stripe-start)) ()
    (is (search "no Stripe API key" (nodecode-stripe::run-command "" nil)) "with no key it says where one goes")))

(deftest stripe-cell-answers-are-clipped ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "max_chars" 1000 "max_results" 100))
      ((:get "/v1/customers" (values (format nil "{\"object\":\"list\",\"has_more\":false,\"data\":[~{~a~^,~}]}"
                                             (loop for n from 1 to 60
                                                   collect (format nil "{\"id\":\"cus_~d\",\"object\":\"customer\",\"name\":\"Customer number ~d\",\"livemode\":false}" n n)))
                                     200)))
    (let ((answer (stripe-call "stripe_list" "{\"resource\": \"customers\", \"limit\": 60}")))
      (is (search "[clipped at 1000 of" answer) "a long answer is clipped at max_chars, and says so"))))

;;; --- review fixes: redirects, error bodies, the cut, metadata booleans ----------

(defparameter +stripe-error-secret+ "pi_9Zz_secret_Kq77Wm"
  "The client_secret an error body carries.")

(deftest stripe-cell-no-redirect-is-followed-with-the-key ()
  (with-stripe () ()
    (let ((seen nil))
      (with-stubbed-fdefinition (nlk:http (method url &rest options &key max-redirects &allow-other-keys)
                                  (push (list method url max-redirects (getf options :headers)) seen)
                                  (values "" 302))
        (let ((answer (stripe-call "stripe_balance" "{}")))
          (is (eql 0 (third (first seen))) "a client that takes max-redirects is handed 0")
          (is (search "Stripe answered a redirect (HTTP 302)" answer) "a 3xx comes back as words")
          (is (search "base_url" answer) "naming where to look")
          (is (null (search +stripe-test-key+ answer)) "without the key"))))
    (let ((seen nil))
      (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                  (push (list method url options) seen)
                                  (values *stripe-balance* 200))
        (stripe-call "stripe_balance" "{}")
        (is (eq :absent (getf (third (first seen)) :max-redirects :absent)) "an older client that takes none is not handed the keyword")))))

(deftest stripe-cell-an-error-body-never-shows-a-client-secret ()
  (let* ((head "{\"error\":{\"type\":\"invalid_request_error\",\"pad\":\"")
         (tail "\",\"payment_intent\":{\"object\":\"payment_intent\",\"client_secret\":\"")
         ;; the secret opens ten characters before the 300-character cut of a raw body
         (pad (make-string (- 290 (length head) (length tail)) :initial-element #\x))
         (raw (format nil "~a~a~a~a\"}}}" head pad tail +stripe-error-secret+)))
    (with-stripe () ((:get "/v1/balance" (values (stripe-json (format nil "{'error':{'type':'card_error','code':'card_declined','message':'Your card was declined (~a).','payment_intent':{'id':'pi_9Zz','object':'payment_intent','client_secret':'~a'}}}" +stripe-error-secret+ +stripe-error-secret+)) 402))
                     (:get "/v1/charges" (values raw 400)))
      (let ((answer (stripe-call "stripe_balance" "{}")))
        (is (search "HTTP 402, card_declined" answer) "a card error is said")
        (is (null (search +stripe-error-secret+ answer)) "and the client_secret its message quoted is scrubbed, taken from the error's own body"))
      (let ((answer (stripe-call "stripe_list" "{\"resource\": \"charges\"}")))
        (is (search "HTTP 400" answer) "an error without a message shows its raw body")
        (is (null (search "pi_9Zz" answer)) "scrubbed before the cut, so not even the secret's head shows")))))

(deftest stripe-cell-answers-are-scrubbed-before-the-cut ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "max_chars" 1000)) ()
    (let ((cut (nodecode-stripe::whole (format nil "~a~a tail" (make-string 995 :initial-element #\x) +stripe-test-key+))))
      (is (search "[clipped at 1000 of" cut) "the text is cut")
      (is (null (search "sk_te" cut)) "after the key was scrubbed, so no part of it shows"))))

(deftest stripe-cell-scrub-is-one-pass ()
  (with-stripe () ()
    (let ((nodecode-stripe::*secrets* (list "hunter2hunter2" "edac")))
      (is (equal "x [redacted] y" (nodecode-stripe::scrub "x hunter2hunter2 y")) "one pass: a replacement is never searched again"))))

(deftest stripe-cell-metadata-booleans-are-words-and-only-null-unsets ()
  (with-stripe (:start (stripe-start "api_key" +stripe-test-key+ "allow_writes" t))
      ((:post "/v1/customers/cus_1" (values (stripe-json "{'id':'cus_1','object':'customer','livemode':false,'metadata':{'active':'false','vip':'true'}}") 200)))
    (stripe-call "stripe_update" "{\"resource\": \"customers\", \"id\": \"cus_1\", \"metadata\": {\"active\": false, \"vip\": true, \"old\": null}}")
    (is (equal "metadata%5Bactive%5D=false&metadata%5Bold%5D=&metadata%5Bvip%5D=true" (stripe-body)) "false and true are sent as words, only null unsets")
    (is (search "is text, a whole number, true or false" (stripe-call "stripe_update" "{\"resource\": \"customers\", \"id\": \"cus_1\", \"metadata\": {\"n\": 1.5}}")) "a fraction is refused with words")))
