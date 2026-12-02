;;;; tools.lisp --- the Stripe tools: balance, list, get, search, and three guarded writes.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Each tool checks what the call carries, makes one request, and reads the
;;;; answer down to one line an object: its id, amount in currency units with
;;;; the currency code, status, customer and dates. Every answer opens with
;;;; the mode the key works in, live or test, and is clipped to max_chars and
;;;; scrubbed of the key and every client_secret. The three writes run only
;;;; when the operator turned allow_writes on, in live mode only when
;;;; allow_live_writes is on too, and each carries an Idempotency-Key.

(in-package #:nodecode-stripe)

(defun mode-of (object)
  "The mode an answer OBJECT says it is in: :LIVE or :TEST from its
livemode member, or its first data item's for a list; NIL when it says
nothing."
  (flet ((livemode (item)
           (when (hash-table-p item)
             (multiple-value-bind (value present) (gethash "livemode" item)
               (and present (if (eq value t) :live :test))))))
    (or (livemode object)
        (and (hash-table-p object)
             (let ((data (gethash "data" object)))
               (and (vectorp data) (not (stringp data)) (plusp (length data))
                    (livemode (aref data 0))))))))

(defun mode-line (&optional object)
  "The line every answer opens with: the mode the key works in, or the
answer OBJECT says it is in; live when either says live, NIL with no key."
  (let ((key (key-mode))
        (said (mode-of object)))
    (cond ((or (eq key :live) (eq said :live))
           "[Stripe LIVE mode: real customers and real money]")
          ((or (eq key :test) (eq said :test))
           "[Stripe test mode]")
          ((eq key :unknown)
           "[Stripe mode unknown: the key is not sk_/rk_ test_ or live_, so it is treated as live]")
          (t nil))))

(defun whole (text)
  "TEXT scrubbed, then cut at the section's max_chars, saying so when it is:
scrubbed first, so a secret the cut would split is gone before the cut."
  (let ((limit (setting :max-chars))
        (text (scrub text)))
    (if (> (length text) limit)
        (format nil "~a~%[clipped at ~d of ~d characters: narrow the call, or ask for fewer]" (subseq text 0 limit) limit (length text))
        text)))

(defun answer (object text)
  "The tool's answer: the mode line for OBJECT, then TEXT, clipped."
  (whole (format nil "~@[~a~%~]~a" (mode-line object) text)))

(defun labelled (detail)
  "DETAIL, a refusal, under the mode line when there is a key."
  (let ((line (ignore-errors (mode-line))))
    (if line (format nil "~a~%~a" line detail) detail)))

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, opens with the mode line and
has the key and every client_secret the call saw scrubbed."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (let ((*secrets* nil))
         (handler-case (scrub (progn ,@body))
           (stripe-error (condition)
             (error 'stripe-error :detail (scrub (labelled (stripe-error-detail condition))))))))))

;;; --- reading answers ---------------------------------------------------------

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun text (object &rest keys)
  "The value at KEYS as a one-line string, or NIL when there is none."
  (let ((found (apply #'field object keys)))
    (cond ((and (stringp found) (plusp (length (nlk:trimmed found)))) (nlk:one-line found))
          ((realp found) (princ-to-string found))
          (t nil))))

(defun items (object &rest keys)
  "The JSON array at KEYS as a list, empty when there is none."
  (let ((found (apply #'field object keys)))
    (if (and (vectorp found) (not (stringp found))) (coerce found 'list) '())))

(defun id-of (object &rest keys)
  "The id at KEYS: the string itself, or the id of an expanded object."
  (let ((found (apply #'field object keys)))
    (cond ((stringp found) (and (plusp (length found)) found))
          ((hash-table-p found) (text found "id"))
          (t nil))))

(defparameter +zero-decimal+
  '("bif" "clp" "djf" "gnf" "jpy" "kmf" "krw" "mga" "pyg" "rwf" "vnd" "vuv" "xaf" "xof" "xpf")
  "Currencies Stripe counts in whole units. ISK and UGX are not among them:
Stripe still writes those two with two decimals, always 00.")

(defparameter +three-decimal+ '("bhd" "jod" "kwd" "omr" "tnd")
  "Currencies Stripe counts in thousandths.")

(defun money (amount currency)
  "AMOUNT, in CURRENCY's smallest unit as Stripe counts it, in currency
units with the currency code: 1050 usd => 10.50 USD, 500 jpy => 500 JPY."
  (let* ((code (string-downcase (or currency "")))
         (digits (cond ((member code +zero-decimal+ :test #'string=) 0)
                       ((member code +three-decimal+ :test #'string=) 3)
                       (t 2)))
         (label (if (string= code "") "(no currency)" (string-upcase code))))
    (cond ((not (integerp amount)) nil)
          ((zerop digits) (format nil "~d ~a" amount label))
          (t (multiple-value-bind (units part) (truncate (abs amount) (expt 10 digits))
               (format nil "~:[~;-~]~d.~v,'0d ~a" (minusp amount) units digits part label))))))

(defparameter +unix-epoch+ (encode-universal-time 0 0 0 1 1 1970 0)
  "1970-01-01T00:00:00Z as a universal time.")

(defun stamp (seconds)
  "Unix SECONDS as YYYY-MM-DD HH:MM UTC, or NIL."
  (when (and (realp seconds) (plusp seconds))
    (multiple-value-bind (s minute hour day month year) (decode-universal-time (+ (floor seconds) +unix-epoch+) 0)
      (declare (ignore s))
      (format nil "~4,'0d-~2,'0d-~2,'0d ~2,'0d:~2,'0d UTC" year month day hour minute))))

(defun joined (&rest parts)
  "PARTS that are not NIL, joined with \" - \"."
  (format nil "~{~a~^ - ~}" (remove nil parts)))

(defun when-at (label object key)
  "LABEL and the date at KEY of OBJECT, or NIL."
  (let ((at (stamp (field object key))))
    (and at (format nil "~a ~a" label at))))

(defun metadata-line (object)
  "OBJECT's metadata as key=value pairs on a line, or NIL."
  (let ((metadata (field object "metadata")))
    (when (and (hash-table-p metadata) (plusp (hash-table-count metadata)))
      (format nil "metadata: ~{~a~^, ~}"
              (sort (loop for key being the hash-keys of metadata using (hash-value value)
                          collect (format nil "~a=~a" key (if (stringp value) (nlk:one-line value) value)))
                    #'string<)))))

;;; --- one line an object -------------------------------------------------------

(defun customer-line (o)
  "A customer O on one line."
  (let ((name (text o "name")) (email (text o "email"))
        (balance (field o "balance")))
    (joined (or (text o "id") "?")
            (cond ((and name email) (format nil "~a <~a>" name email))
                  (name name)
                  (email (format nil "<~a>" email))
                  (t "(no name or email)"))
            (when-at "created" o "created")
            (text o "description")
            (and (integerp balance) (/= 0 balance)
                 (format nil "balance ~a" (money balance (text o "currency"))))
            (and (eq t (field o "delinquent")) "delinquent")
            (and (eq t (field o "deleted")) "deleted"))))

(defun invoice-line (o)
  "An invoice O on one line."
  (let ((currency (text o "currency")))
    (joined (or (text o "id") "?")
            (text o "number")
            (or (text o "status") "?")
            (format nil "total ~a, paid ~a, remaining ~a"
                    (or (money (field o "total") currency) "?")
                    (or (money (field o "amount_paid") currency) "?")
                    (or (money (field o "amount_remaining") currency) "?"))
            (let ((customer (id-of o "customer"))) (and customer (format nil "customer ~a" customer)))
            (let ((subscription (or (id-of o "parent" "subscription_details" "subscription")
                                    (id-of o "subscription"))))
              (and subscription (format nil "subscription ~a" subscription)))
            (when-at "created" o "created")
            (when-at "due" o "due_date"))))

(defun price-words (item)
  "A subscription ITEM's price as price_id AMOUNT/interval xQUANTITY."
  (let* ((price (field item "price"))
         (amount (money (field price "unit_amount") (text price "currency")))
         (interval (text price "recurring" "interval"))
         (count (field price "recurring" "interval_count")))
    (format nil "~a~@[ ~a~]~@[/~a~] x~a"
            (or (text price "id") "?") amount
            (and interval (if (and (integerp count) (> count 1)) (format nil "~d ~as" count interval) interval))
            (or (text item "quantity") 1))))

(defun subscription-line (o)
  "A subscription O on one line."
  (let* ((items (items o "items" "data"))
         (renews (or (field o "current_period_end")
                     (let ((ends (remove-if-not #'integerp (mapcar (lambda (item) (field item "current_period_end")) items))))
                       (and ends (reduce #'min ends))))))
    (joined (or (text o "id") "?")
            (or (text o "status") "?")
            (let ((customer (id-of o "customer"))) (and customer (format nil "customer ~a" customer)))
            (and items (format nil "items: ~{~a~^, ~}" (mapcar #'price-words items)))
            (when-at "created" o "created")
            (and (stamp renews) (not (field o "ended_at")) (format nil "period ends ~a" (stamp renews)))
            (when-at "trial ends" o "trial_end")
            (and (eq t (field o "cancel_at_period_end")) "cancels at period end")
            (when-at "cancels" o "cancel_at")
            (when-at "ended" o "ended_at"))))

(defun charge-line (o)
  "A charge O on one line."
  (let ((currency (text o "currency"))
        (refunded (field o "amount_refunded"))
        (card (field o "payment_method_details" "card")))
    (joined (or (text o "id") "?")
            (or (money (field o "amount") currency) "?")
            (or (text o "status") "?")
            (and (integerp refunded) (plusp refunded) (format nil "refunded ~a" (money refunded currency)))
            (and (eq t (field o "disputed")) "disputed")
            (let ((customer (id-of o "customer"))) (and customer (format nil "customer ~a" customer)))
            (id-of o "payment_intent")
            (when-at "created" o "created")
            (text o "description")
            (and (hash-table-p card)
                 (format nil "card ~a~@[ ending ~a~]" (or (text card "brand") "?") (text card "last4")))
            (let ((failure (text o "failure_message"))) (and failure (format nil "failed: ~a" failure))))))

(defun payment-intent-line (o)
  "A payment intent O on one line."
  (let ((currency (text o "currency"))
        (received (field o "amount_received")))
    (joined (or (text o "id") "?")
            (or (money (field o "amount") currency) "?")
            (or (text o "status") "?")
            (and (integerp received) (plusp received) (/= received (or (field o "amount") 0))
                 (format nil "received ~a" (money received currency)))
            (let ((customer (id-of o "customer"))) (and customer (format nil "customer ~a" customer)))
            (when-at "created" o "created")
            (text o "description")
            (let ((charge (id-of o "latest_charge"))) (and charge (format nil "charge ~a" charge)))
            (let ((problem (text o "last_payment_error" "message"))) (and problem (format nil "last error: ~a" problem))))))

(defun refund-line (o)
  "A refund O on one line."
  (joined (or (text o "id") "?")
          (or (money (field o "amount") (text o "currency")) "?")
          (or (text o "status") "?")
          (let ((charge (id-of o "charge"))) (and charge (format nil "charge ~a" charge)))
          (let ((intent (id-of o "payment_intent"))) (and intent (format nil "payment_intent ~a" intent)))
          (text o "reason")
          (when-at "created" o "created")))

(defun object-line (o)
  "One line for a Stripe object O, by its kind."
  (let ((kind (text o "object")))
    (cond ((equal kind "customer") (customer-line o))
          ((equal kind "invoice") (invoice-line o))
          ((equal kind "subscription") (subscription-line o))
          ((equal kind "charge") (charge-line o))
          ((equal kind "payment_intent") (payment-intent-line o))
          ((equal kind "refund") (refund-line o))
          (t (format nil "~a (~a)" (or (text o "id") "?") (or kind "object"))))))

(defun object-detail (o)
  "Everything one object is shown with: its line, its metadata, and for an
invoice its lines and hosted page."
  (format nil "~a~@[~%~a~]~@[~%phone: ~a~]~@[~%hosted invoice page: ~a~]~{~%  ~a~}"
          (object-line o) (metadata-line o) (text o "phone") (text o "hosted_invoice_url")
          (and (equal (text o "object") "invoice")
               (loop for line in (items o "lines" "data")
                     for n from 1 to 50
                     collect (format nil "line: ~a - ~a~@[ x~a~]"
                                     (or (text line "description") "(no description)")
                                     (or (money (field line "amount") (text line "currency")) "?")
                                     (text line "quantity"))))))

;;; --- what a call carries -----------------------------------------------------

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defparameter +resources+
  '(("customers" "cus_") ("invoices" "in_") ("subscriptions" "sub_")
    ("charges" "ch_" "py_") ("payment_intents" "pi_"))
  "The resources the tools read, each with the id prefixes it answers to.")

(defun resource (value)
  "VALUE as one of +RESOURCES+, refused otherwise."
  (let ((name (and (stringp value) (string-downcase (nlk:trimmed value)))))
    (unless (assoc name +resources+ :test #'equal)
      (fail "resource is one of ~{~a~^, ~}; got ~s" (mapcar #'first +resources+) value))
    name))

(defun stripe-id (value what &rest prefixes)
  "VALUE trimmed, refused unless it is a Stripe id opening with one of
PREFIXES, then letters, digits and underscores alone: nothing else can reach
the path it goes into."
  (let ((id (and (stringp value) (nlk:trimmed value))))
    (unless (and id
                 (some (lambda (prefix) (uiop:string-prefix-p prefix id)) prefixes)
                 (< (length (find-if (lambda (prefix) (uiop:string-prefix-p prefix id)) prefixes)) (length id) 256)
                 (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (char= c #\_))) id))
      (fail "~a must be a Stripe id starting with ~{~a~^ or ~} (letters, digits and _ after it), got ~s" what prefixes value))
    id))

(defun resource-id (resource value what)
  "VALUE as an id of RESOURCE, by its prefixes."
  (apply #'stripe-id value what (rest (assoc resource +resources+ :test #'equal))))

(defun one-line-text (value what limit)
  "VALUE trimmed when it is a non-empty string of one line under LIMIT
characters, NIL when the call left it out, refused otherwise."
  (cond ((null value) nil)
        ((not (stringp value)) (fail "~a is text, got ~s" what value))
        ((blank-p value) nil)
        ((find-if (lambda (c) (< (char-code c) 32)) value)
         (fail "~a is one line of text, without line breaks or control characters" what))
        ((> (length (nlk:trimmed value)) limit)
         (fail "~a is at most ~d characters, got ~d" what limit (length (nlk:trimmed value))))
        (t (nlk:trimmed value))))

(defun email (value)
  "VALUE as an email address, NIL when the call left it out."
  (let ((text (one-line-text value "email" 512)))
    (when (and text (or (find #\Space text) (not (find #\@ text))))
      (fail "email must be an address like name@example.com, got ~s" value))
    text))

(defun result-count (value)
  "VALUE as how many objects to ask for: the section's max_results when the
call left it out, refused outside 1 to max_results (and Stripe's 100)."
  (let ((limit (min 100 (setting :max-results))))
    (cond ((null value) limit)
          ((and (integerp value) (<= 1 value limit)) value)
          (t (fail "limit is 1 to ~d (the stripe section's max_results, at most Stripe's 100), got ~s" limit value)))))

(defun digits-p (text start end)
  "True when TEXT holds only digits from START to END."
  (and (<= end (length text)) (every #'digit-char-p (subseq text start end))))

(defun instant (value what)
  "VALUE as Unix seconds: an ISO date (2026-11-01), a date-time in UTC
(2026-11-01T09:30:00Z, seconds and Z optional), or Unix seconds as digits;
NIL when the call left it out."
  (when (or (integerp value) (not (blank-p value)))
    (let ((text (if (integerp value) (princ-to-string value) (nlk:trimmed value))))
      (flet ((bad () (fail "~a is a UTC date like 2026-11-01, a date-time like 2026-11-01T09:30:00Z, or Unix seconds; got ~s" what value))
             (n (start end) (parse-integer text :start start :end end)))
        (cond ((and (plusp (length text)) (every #'digit-char-p text))
               (parse-integer text))
              (t (let ((body (string-right-trim "Zz" text)))
                   (unless (and (>= (length body) 10)
                                (digits-p body 0 4) (char= #\- (char body 4)) (digits-p body 5 7)
                                (char= #\- (char body 7)) (digits-p body 8 10)
                                (member (length body) '(10 16 19))
                                (or (= (length body) 10)
                                    (and (find (char body 10) "Tt ") (digits-p body 11 13) (char= #\: (char body 13))
                                         (digits-p body 14 16)
                                         (or (= (length body) 16)
                                             (and (char= #\: (char body 16)) (digits-p body 17 19))))))
                     (bad))
                   (let ((year (n 0 4)) (month (n 5 7)) (day (n 8 10))
                         (hour (if (> (length body) 10) (n 11 13) 0))
                         (minute (if (> (length body) 10) (n 14 16) 0))
                         (second (if (= (length body) 19) (n 17 19) 0)))
                     (handler-case (- (encode-universal-time second minute hour day month year 0) +unix-epoch+)
                       (error () (bad)))))))))))

(defun metadata (value)
  "VALUE, an object of string keys and string values, as one to send: at
most 50 keys, each 1 to 40 characters without [ or ], each value at most 500
characters (a whole number is sent as its digits, true and false as those
words; an empty string or null unsets the key); NIL when the call left it
out."
  (cond ((null value) nil)
        ((not (hash-table-p value))
         (fail "metadata is an object of string keys and values, e.g. {\"order_id\": \"6735\"}; got ~s" value))
        ((> (hash-table-count value) 50)
         (fail "metadata holds at most 50 keys, got ~d" (hash-table-count value)))
        (t (let ((sent (nlk:json-object)))
             (maphash (lambda (key item)
                        (unless (and (stringp key) (<= 1 (length key) 40)
                                     (notany (lambda (c) (or (find c "[]") (< (char-code c) 32))) key))
                          (fail "a metadata key is 1 to 40 characters without [ ] or control characters, got ~s" key))
                        ;; JSON null decodes to :NULL and false to NIL: only null
                        ;; unsets a key; true and false are sent as the words
                        (let ((text (cond ((eq item :null) "")
                                          ((eq item t) "true")
                                          ((null item) "false")
                                          ((stringp item) item)
                                          ((integerp item) (princ-to-string item))
                                          (t (fail "metadata value for ~s is text, a whole number, true or false, got ~s" key item)))))
                          (when (> (length text) 500)
                            (fail "metadata value for ~s is at most 500 characters, got ~d" key (length text)))
                          (setf (gethash key sent) text)))
                      value)
             sent))))

(defun idempotency (value)
  "VALUE as the Idempotency-Key to send: the one the call gave (letters,
digits, - and _, at most 255), else a fresh one."
  (cond ((blank-p value) (fresh-idempotency-key))
        ((let ((key (nlk:trimmed value)))
           (and (<= (length key) 255)
                (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "-_"))) key)))
         (nlk:trimmed value))
        (t (fail "idempotency_key is letters, digits, - and _, at most 255 of them; got ~s" value))))

(defun writable (tool)
  "Refuse TOOL, a write, unless the operator allows it: allow_writes on, and
for a live key (or one whose mode is unknown) allow_live_writes on too."
  (unless (setting :allow-writes)
    (fail "~a writes to Stripe, and the stripe section's allow_writes is off (the default); the operator turns it on in the config to let the model write" tool))
  (let ((mode (key-mode (usable-key))))
    (unless (or (eq mode :test) (setting :allow-live-writes))
      (fail "~a would write to Stripe in ~a, and the stripe section's allow_live_writes is off (the default); use a test-mode key, or the operator turns allow_live_writes on"
            tool (if (eq mode :live) "LIVE mode" "an unknown mode, treated as live")))))

;;; --- answers ------------------------------------------------------------------

(defun numbered (objects)
  "OBJECTS as numbered lines."
  (loop for object in objects
        for n from 1
        collect (format nil "~d. ~a" n (object-line object))))

;;; --- stripe_balance ------------------------------------------------------------

(defun no-arguments (description)
  "The schema a tool that takes no arguments registers."
  (list :description description
        :parameters (nlk:json-object "type" "object"
                                      "properties" (nlk:json-object))))

(defun balance-words (entries)
  "Balance ENTRIES as AMOUNT CODE, comma-joined, or none."
  (if entries
      (format nil "~{~a~^, ~}" (mapcar (lambda (entry) (or (money (field entry "amount") (text entry "currency")) "?")) entries))
      "none"))

(defun balance-text (object)
  "The balance OBJECT as lines."
  (format nil "available: ~a~%pending: ~a~@[~%instant available: ~a~]~@[~%connect reserved: ~a~]"
          (balance-words (items object "available"))
          (balance-words (items object "pending"))
          (and (items object "instant_available") (balance-words (items object "instant_available")))
          (and (items object "connect_reserved") (balance-words (items object "connect_reserved")))))

(define-tool balance (arguments)
  "stripe_balance: the account's balance."
  (declare (ignore arguments))
  (let ((object (call-api :get "balance")))
    (answer object (format nil "Stripe balance~%~a" (balance-text object)))))

;;; --- stripe_list ----------------------------------------------------------------

(nlk:define-contract list-objects
  (:doc "List Stripe customers, invoices, subscriptions, charges or payment intents, newest first, one line each with amounts in currency units. Filter by creation date, customer and status; page with starting_after.")
  ("resource" :string :required t :options '("customers" "invoices" "subscriptions" "charges" "payment_intents") :doc "what to list")
  ("limit" :integer :doc "how many, 1 to the section's max_results (its default)")
  ("starting_after" :string :doc "the last id of the previous page, to read the page after it")
  ("created_after" :string :doc "only objects created on or after this UTC date (2026-11-01), date-time (2026-11-01T09:30:00Z) or Unix seconds")
  ("created_before" :string :doc "only objects created on or before this")
  ("customer" :string :doc "a cus_ id: only this customer's (not for customers)")
  ("email" :string :doc "customers only: the exact email address")
  ("status" :string :doc "invoices: draft, open, paid, uncollectible or void; subscriptions: active, past_due, unpaid, canceled, incomplete, incomplete_expired, trialing, paused, ended or all (Stripe leaves canceled ones out unless asked)")
  ("subscription" :string :doc "invoices only: a sub_ id")
  ("payment_intent" :string :doc "charges only: a pi_ id"))

(defparameter +statuses+
  '(("invoices" "draft" "open" "paid" "uncollectible" "void")
    ("subscriptions" "active" "past_due" "unpaid" "canceled" "incomplete" "incomplete_expired" "trialing" "paused" "ended" "all"))
  "The status filters Stripe takes, by resource.")

(defun only-for (value what resource resources)
  "Refuse VALUE, the filter WHAT, unless RESOURCE is among RESOURCES."
  (when (and (not (blank-p value)) (not (member resource resources :test #'equal)))
    (fail "~a filters ~{~a~^ and ~} only, not ~a" what resources resource)))

(define-tool list-objects (call)
  "stripe_list: one resource's objects, newest first."
  (let* ((resource (resource (list-objects-resource call)))
         (customer (list-objects-customer call))
         (email (list-objects-email call))
         (status (list-objects-status call))
         (subscription (list-objects-subscription call))
         (intent (list-objects-payment-intent call))
         (after (instant (list-objects-created-after call) "created_after"))
         (before (instant (list-objects-created-before call) "created_before"))
         (created (and (or after before)
                       (let ((range (nlk:json-object)))
                         (when after (setf (gethash "gte" range) after))
                         (when before (setf (gethash "lte" range) before))
                         range))))
    (only-for customer "customer" resource '("invoices" "subscriptions" "charges" "payment_intents"))
    (only-for email "email" resource '("customers"))
    (only-for status "status" resource '("invoices" "subscriptions"))
    (only-for subscription "subscription" resource '("invoices"))
    (only-for intent "payment_intent" resource '("charges"))
    (when (and (not (blank-p status))
               (not (member (string-downcase (nlk:trimmed status)) (rest (assoc resource +statuses+ :test #'equal)) :test #'equal)))
      (fail "status for ~a is one of ~{~a~^, ~}; got ~s" resource (rest (assoc resource +statuses+ :test #'equal)) status))
    (let* ((object (call-api :get resource
                             :params (list "limit" (result-count (list-objects-limit call))
                                           "starting_after" (and (not (blank-p (list-objects-starting-after call)))
                                                                 (resource-id resource (list-objects-starting-after call) "starting_after"))
                                           "created" created
                                           "customer" (and (not (blank-p customer)) (stripe-id customer "customer" "cus_"))
                                           "email" (email email)
                                           "status" (and (not (blank-p status)) (string-downcase (nlk:trimmed status)))
                                           "subscription" (and (not (blank-p subscription)) (stripe-id subscription "subscription" "sub_"))
                                           "payment_intent" (and (not (blank-p intent)) (stripe-id intent "payment_intent" "pi_")))))
           (data (items object "data"))
           (final (and data (text (car (last data)) "id"))))
      (answer object
              (format nil "Stripe ~a: ~d shown, newest first~@[; more: starting_after=~a~]~%~{~a~^~%~}"
                      resource (length data) (and (eq t (field object "has_more")) final)
                      (or (numbered data) (list "(none)")))))))

;;; --- stripe_get -------------------------------------------------------------------

(nlk:define-contract get-object
  (:doc "Read one Stripe customer, invoice (with its lines), subscription, charge or payment intent by id, with its metadata.")
  ("resource" :string :required t :options '("customers" "invoices" "subscriptions" "charges" "payment_intents") :doc "what the id names")
  ("id" :string :required t :doc "its id: cus_, in_, sub_, ch_ (or py_), or pi_"))

(define-tool get-object (call)
  "stripe_get: one object by id."
  (let* ((resource (resource (get-object-resource call)))
         (id (resource-id resource (get-object-id call) "id"))
         (object (call-api :get (format nil "~a/~a" resource id))))
    (answer object (object-detail object))))

;;; --- stripe_search ----------------------------------------------------------------

(nlk:define-contract search-objects
  (:doc "Search Stripe customers, invoices, subscriptions, charges or payment intents with Stripe's search query language, e.g. email:'ann@example.com', status:'past_due', amount>1000, metadata['order_id']:'6735', joined with AND or OR. Newly written objects can take up to a minute to show.")
  ("resource" :string :required t :options '("customers" "invoices" "subscriptions" "charges" "payment_intents") :doc "what to search")
  ("query" :text :required t :doc "the search query, in Stripe's query language")
  ("limit" :integer :doc "how many, 1 to the section's max_results (its default)")
  ("page" :string :doc "the next_page token a previous search answered, to read the page after it"))

(define-tool search-objects (call)
  "stripe_search: objects matching a query."
  (let* ((resource (resource (search-objects-resource call)))
         (query (or (one-line-text (search-objects-query call) "query" 1000) (fail "query is empty")))
         (page (search-objects-page call))
         (page (and (not (blank-p page))
                    (let ((token (nlk:trimmed page)))
                      (unless (and (<= (length token) 1000) (every (lambda (c) (< 32 (char-code c) 127)) token))
                        (fail "page is the next_page token a previous search answered, got ~s" page))
                      token)))
         (object (call-api :get (format nil "~a/search" resource)
                           :params (list "query" query
                                         "limit" (result-count (search-objects-limit call))
                                         "page" page)))
         (data (items object "data"))
         (next (and (eq t (field object "has_more")) (text object "next_page"))))
    (answer object
            (format nil "Stripe search of ~a for ~a: ~d shown~@[ of ~a~]~@[; more: page=~a~]~%~{~a~^~%~}"
                    resource query (length data) (text object "total_count") next
                    (or (numbered data) (list "(none)"))))))

;;; --- stripe_create_customer -------------------------------------------------------

(nlk:define-contract create-customer
  (:doc "Create a Stripe customer. A write: runs only when the operator set allow_writes (and allow_live_writes for a live key).")
  ("email" :string :doc "the customer's email address")
  ("name" :string :doc "the customer's full name or business name")
  ("description" :string :doc "a note shown in the Dashboard")
  ("metadata" :object :doc "your own key-value pairs, e.g. {\"account_id\": \"42\"}")
  ("idempotency_key" :string :doc "repeat a call that may not have landed with the key its answer named, and Stripe creates the customer at most once"))

(define-tool create-customer (call)
  "stripe_create_customer: a new customer."
  (writable "stripe_create_customer")
  (let ((email (email (create-customer-email call)))
        (name (one-line-text (create-customer-name call) "name" 256))
        (description (one-line-text (create-customer-description call) "description" 350))
        (metadata (metadata (create-customer-metadata call)))
        (key (idempotency (create-customer-idempotency-key call))))
    (unless (or email name)
      (fail "stripe_create_customer needs an email or a name"))
    (let ((object (call-api :post "customers"
                            :params (list "email" email "name" name "description" description "metadata" metadata)
                            :idempotency-key key)))
      (answer object (format nil "created customer (idempotency_key ~a)~%~a" key (object-detail object))))))

;;; --- stripe_update -----------------------------------------------------------------

(nlk:define-contract update-object
  (:doc "Set the description or metadata of one Stripe customer, invoice, subscription, charge or payment intent; nothing else about it changes. A write: runs only when the operator set allow_writes (and allow_live_writes for a live key).")
  ("resource" :string :required t :options '("customers" "invoices" "subscriptions" "charges" "payment_intents") :doc "what the id names")
  ("id" :string :required t :doc "its id: cus_, in_, sub_, ch_ (or py_), or pi_")
  ("description" :string :doc "the new description; an empty string clears it")
  ("metadata" :object :doc "keys to set, e.g. {\"tier\": \"gold\"}; a key with an empty string or null unsets it, true and false are sent as those words, keys left out stay")
  ("idempotency_key" :string :doc "repeat a call that may not have landed with the key its answer named"))

(define-tool update-object (call)
  "stripe_update: description and metadata of one object."
  (writable "stripe_update")
  (let* ((resource (resource (update-object-resource call)))
         (id (resource-id resource (update-object-id call) "id"))
         (given (update-object-description call))
         (description (cond ((null given) nil)
                            ((and (stringp given) (blank-p given)) "")
                            (t (one-line-text given "description" 350))))
         (metadata (metadata (update-object-metadata call)))
         (key (idempotency (update-object-idempotency-key call))))
    (unless (or description metadata)
      (fail "stripe_update sets description or metadata; the call gave neither"))
    (let ((object (call-api :post (format nil "~a/~a" resource id)
                            :params (list "description" description "metadata" metadata)
                            :idempotency-key key)))
      (answer object (format nil "updated ~a (idempotency_key ~a)~%~a" id key (object-detail object))))))

;;; --- stripe_refund -----------------------------------------------------------------

(nlk:define-contract refund
  (:doc "Refund a charge or a payment intent, in full or in part. Money goes back to the customer and cannot be taken back: confirm the amount first. A write: runs only when the operator set allow_writes (and allow_live_writes for a live key).")
  ("charge" :string :doc "the ch_ (or py_) id to refund; give this or payment_intent")
  ("payment_intent" :string :doc "the pi_ id to refund")
  ("amount" :integer :doc "how much, in the currency's smallest unit as Stripe counts it (1050 is 10.50 USD; 500 is 500 JPY); leave it out to refund all that is left")
  ("reason" :string :options '("duplicate" "fraudulent" "requested_by_customer") :doc "why, as Stripe records it")
  ("metadata" :object :doc "your own key-value pairs on the refund")
  ("idempotency_key" :string :doc "repeat a refund that may not have landed with the key its answer named, and Stripe refunds at most once"))

(define-tool refund (call)
  "stripe_refund: money back on a charge or payment intent."
  (writable "stripe_refund")
  (let* ((charge (refund-charge call))
         (intent (refund-payment-intent call))
         (amount (refund-amount call))
         (reason (refund-reason call))
         (key (idempotency (refund-idempotency-key call))))
    (when (eq (blank-p charge) (blank-p intent))
      (fail "stripe_refund takes exactly one of charge and payment_intent"))
    (when (and amount (not (and (integerp amount) (plusp amount))))
      (fail "amount is a positive whole number in the currency's smallest unit (1050 is 10.50 USD), got ~s" amount))
    (when (and (not (blank-p reason)) (not (member reason '("duplicate" "fraudulent" "requested_by_customer") :test #'equal)))
      (fail "reason is duplicate, fraudulent or requested_by_customer, got ~s" reason))
    (let ((object (call-api :post "refunds"
                            :params (list "charge" (and (not (blank-p charge)) (stripe-id charge "charge" "ch_" "py_"))
                                          "payment_intent" (and (not (blank-p intent)) (stripe-id intent "payment_intent" "pi_"))
                                          "amount" amount
                                          "reason" (and (not (blank-p reason)) reason)
                                          "metadata" (metadata (refund-metadata call)))
                            :idempotency-key key)))
      (answer object (format nil "refund made (idempotency_key ~a)~%~a" key (object-detail object))))))
