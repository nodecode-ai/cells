;;;; wire.lisp --- one call to Stripe's API, the key that rides it, and the mode it is in.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Stripe answers {base_url}/v1/... with JSON, and reads its parameters
;;;; form-encoded (application/x-www-form-urlencoded): in the query string of
;;;; a GET, in the body of a POST, a nested one as name[key]=value. The key
;;;; rides the Authorization header only, never the URL or the body, and is
;;;; sent only over https, or to a loopback address (a local stripe-mock).
;;;; Every string this cell answers has the key scrubbed out, and with it
;;;; every client_secret an answer carried: those are taken out of the
;;;; decoded answer before anything reads it. Every value a call carries is
;;;; percent-encoded, so no value can add a parameter of its own, and every
;;;; id that goes into a path is checked against its prefix first.

(in-package #:nodecode-stripe)

(defvar *secrets* nil
  "The secrets the call under way has seen besides the key: every
client_secret Stripe answered, taken out of what the call shows and scrubbed
from every string it answers.")

(defun api-key ()
  "The key: the environment variable api_key_env names, else the section's
api_key, else NIL."
  (setting :api-key))

(defun key-mode (&optional (key (api-key)))
  "The mode KEY works in, read off its prefix: :LIVE for sk_live_ and
rk_live_, :TEST for sk_test_ and rk_test_, :UNKNOWN for any other key, NIL
for none."
  (flet ((prefixed (&rest prefixes) (some (lambda (prefix) (uiop:string-prefix-p prefix key)) prefixes)))
    (cond ((not (stringp key)) nil)
          ((prefixed "sk_live_" "rk_live_") :live)
          ((prefixed "sk_test_" "rk_test_") :test)
          (t :unknown))))

(defun scrub (text)
  "TEXT with the key and every secret of *SECRETS* (four characters or more)
replaced by [redacted], in one pass: at each step the earliest match, the
longest at a tie, is replaced and the search resumes past it, so a
replacement is never searched again, and a secret that [redacted] itself
contains can neither loop nor mangle an earlier mark."
  (let ((text (or text ""))
        (secrets (sort (remove-duplicates
                        (remove-if-not (lambda (secret) (and (stringp secret) (>= (length secret) 4)))
                                       (cons (api-key) (copy-list *secrets*)))
                        :test #'string=)
                       #'> :key #'length)))
    (if (null secrets)
        text
        (with-output-to-string (stream)
          (loop with start = 0
                for (at . secret) = (let ((best nil))
                                      (dolist (secret secrets best)
                                        (let ((at (search secret text :start2 start)))
                                          (when (and at (or (null best) (< at (car best))))
                                            (setf best (cons at secret))))))
                do (write-string text stream :start start :end (or at (length text)))
                while at
                do (write-string "[redacted]" stream)
                   (setf start (+ at (length secret))))))))

(defun usable-key ()
  "The key, refused with words when there is none, or when it cannot be a
Stripe key: under eight characters, or holding a blank or a character
outside printable ASCII, which could break the header it rides."
  (let ((key (api-key)))
    (cond ((null key)
           (fail "no Stripe API key: create a restricted key (rk_test_... first) at https://dashboard.stripe.com/apikeys with read access to what the model may see, and put it in the environment variable the stripe section's api_key_env names (STRIPE_API_KEY)"))
          ((or (< (length key) 8)
               (notevery (lambda (c) (< 32 (char-code c) 127)) key))
           (fail "the Stripe API key from the stripe section's api_key_env (STRIPE_API_KEY) is not a Stripe key: one reads sk_ or rk_, then test_ or live_, then a long run of letters and digits, with no blanks"))
          (t key))))

(defun url-host (url)
  "The host URL names, lowered and without brackets, or NIL unless URL is a
plain scheme://host[:port][/path] address: userinfo (user@), a backslash, a
blank or control character, a query, a fragment or a malformed port anywhere
all answer NIL, so the host checked is the host a request reaches."
  (let ((mark (search "://" url)))
    (when (and mark
               (not (find-if (lambda (c) (or (find c "\\@?#") (<= (char-code c) 32) (= (char-code c) 127))) url)))
      (let* ((rest (subseq url (+ 3 mark)))
             (authority (subseq rest 0 (or (position #\/ rest) (length rest))))
             (colon (position #\: authority :from-end t)))
        (multiple-value-bind (host port)
            (cond ((zerop (length authority)) (values nil nil))
                  ((char= #\[ (char authority 0))
                   (let ((close (position #\] authority)))
                     (cond ((null close) (values nil nil))
                           ((= close (1- (length authority))) (values (subseq authority 1 close) nil))
                           ((char= #\: (char authority (1+ close)))
                            (values (subseq authority 1 close) (subseq authority (+ 2 close))))
                           (t (values nil nil)))))
                  ((find #\: authority :end colon) (values nil nil))
                  (colon (values (subseq authority 0 colon) (subseq authority (1+ colon))))
                  (t (values authority nil)))
          (and host (plusp (length host))
               (or (null port)
                   (and (<= 1 (length port) 5) (every #'digit-char-p port)
                        (<= 1 (parse-integer port) 65535)))
               (string-downcase host)))))))

(defun loopback-p (host)
  "True when HOST is this machine: localhost, ::1 or an address in 127.0.0.0/8."
  (or (string= host "localhost")
      (string= host "::1")
      (let ((parts (uiop:split-string host :separator '(#\.))))
        (and (= 4 (length parts))
             (every (lambda (part) (and (<= 1 (length part) 3) (every #'digit-char-p part)
                                        (<= (parse-integer part) 255)))
                    parts)
             (string= "127" (first parts))))))

(defun base-url ()
  "The section's base_url without a trailing slash and with its scheme
lowered; refused unless it is a plain https://host[:port] address, or
http:// on this machine, so the key goes only to the host it names and never
in clear past this machine."
  (let* ((raw (string-right-trim "/" (nlk:trimmed (or (setting :base-url) ""))))
         (mark (search "://" raw))
         (scheme (and mark (string-downcase (subseq raw 0 mark))))
         (url (if mark (concatenate 'string scheme (subseq raw mark)) raw))
         (host (url-host url)))
    (cond ((or (null host) (not (member scheme '("http" "https") :test #'equal)))
           (fail "the stripe section's base_url ~s is not a plain http(s)://host[:port] address: userinfo (user@), backslashes, blanks, a query and a fragment are refused, so the host checked is the host the key goes to"
                 raw))
          ((string= scheme "https") url)
          ((loopback-p host) url)
          (t (fail "the stripe section's base_url ~s must be https://, or http:// on this machine (localhost, 127.0.0.1, ::1): the key is never sent in clear past it"
                   raw)))))

(defun stripe-version ()
  "The Stripe-Version header the section pins, or NIL when stripe_version is
account (or empty) and the account's default version answers."
  (let ((version (nlk:trimmed (or (setting :stripe-version) ""))))
    (cond ((or (string= version "") (string-equal version "account")) nil)
          ((every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "-._"))) version)
           version)
          (t (fail "the stripe section's stripe_version ~s is not an API version like 2026-11-18.endive" version)))))

;;; --- form encoding ---------------------------------------------------------

(defun percent-encoded (text)
  "TEXT as UTF-8 with every byte but ASCII letters, digits and -._~ written
%XX, so it reads back as itself and nothing else."
  (with-output-to-string (stream)
    (loop for byte across (sb-ext:string-to-octets text :external-format :utf-8)
          do (if (or (<= 48 byte 57) (<= 65 byte 90) (<= 97 byte 122) (member byte '(45 46 95 126)))
                 (write-char (code-char byte) stream)
                 (format stream "%~2,'0X" byte)))))

(defun form-pairs (name value)
  "VALUE under NAME as (NAME . TEXT) pairs, nested the way Stripe reads them:
an object's members as NAME[key], a list's items as NAME[i]. NIL is left
out; an empty string is sent, which Stripe reads as unset."
  (cond ((null value) '())
        ((eq value t) (list (cons name "true")))
        ((stringp value) (list (cons name value)))
        ((integerp value) (list (cons name (princ-to-string value))))
        ((hash-table-p value)
         (loop for key in (sort (loop for key being the hash-keys of value collect key) #'string<)
               append (form-pairs (format nil "~a[~a]" name key) (gethash key value))))
        ((listp value)
         (loop for item in value
               for i from 0
               append (form-pairs (format nil "~a[~d]" name i) item)))
        (t (list (cons name (princ-to-string value))))))

(defun form (params)
  "PARAMS, (name value ...), form-encoded, every name and value
percent-encoded; a NIL value is left out."
  (format nil "~{~a~^&~}"
          (loop for (name value) on params by #'cddr
                append (loop for (key . text) in (form-pairs name value)
                             collect (format nil "~a=~a" (percent-encoded key) (percent-encoded text))))))

(defun fresh-idempotency-key ()
  "A new Idempotency-Key: nodecode- and 32 hex digits from /dev/urandom."
  (let ((bytes (make-array 16 :element-type '(unsigned-byte 8))))
    (handler-case (with-open-file (in "/dev/urandom" :element-type '(unsigned-byte 8))
                    (read-sequence bytes in))
      (error ()
        (let ((state (make-random-state t)))
          (dotimes (i 16) (setf (aref bytes i) (random 256 state))))))
    (format nil "nodecode-~{~(~2,'0x~)~}" (coerce bytes 'list))))

;;; --- secrets in what Stripe answers -----------------------------------------

(defun secret-key-p (name)
  "True for a member NAME that holds a secret: client_secret, secret, or any
name ending in _secret."
  (and (stringp name)
       (or (string= name "secret") (uiop:string-suffix-p name "_secret"))))

(defun without-secrets (value)
  "VALUE, a decoded answer, with every secret member (SECRET-KEY-P) removed
and its string pushed on *SECRETS*, at any depth."
  (cond ((hash-table-p value)
         (loop for key in (loop for key being the hash-keys of value collect key)
               do (if (secret-key-p key)
                      (let ((secret (gethash key value)))
                        (when (stringp secret) (push secret *secrets*))
                        (remhash key value))
                      (without-secrets (gethash key value))))
         value)
        ((and (vectorp value) (not (stringp value)))
         (loop for item across value do (without-secrets item))
         value)
        (t value)))

;;; --- one call ----------------------------------------------------------------

(defun text-at (object &rest keys)
  "The string at KEYS down OBJECT, NIL when there is none."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (and (stringp object) (plusp (length object)) object))

(defun refusal (status body)
  "Words for Stripe's answer STATUS with BODY when it is not a success. An
error's body can carry the object it failed on (a card_error carries the
payment intent, client_secret and all), so its secrets are taken out and
kept for SCRUB first, and a body shown raw is scrubbed before it is cut,
so no secret the cut would split can show a part of itself."
  (let* ((object (without-secrets (handler-case (nlk:decode-json body) (error () nil))))
         (type (text-at object "error" "type"))
         (code (text-at object "error" "code"))
         (param (text-at object "error" "param"))
         (message (or (text-at object "error" "message")
                      (nlk:clip (scrub (nlk:one-line (or body ""))) 300)))
         (tag (or code type)))
    (when (<= 300 status 399)
      (return-from refusal
        (format nil "Stripe answered a redirect (HTTP ~d), which this cell does not follow with a key: check the stripe section's base_url" status)))
    (case status
      (401 (format nil "Stripe refused the API key (HTTP 401): ~a. Check the key in the environment variable the stripe section's api_key_env names (STRIPE_API_KEY)" message))
      (403 (format nil "Stripe refused this call for the key (HTTP 403~@[, ~a~]): ~a. A restricted key (rk_) needs the permission for this resource, granted at https://dashboard.stripe.com/apikeys" tag message))
      (404 (format nil "Stripe has no such object (HTTP 404~@[, ~a~]): ~a" tag message))
      (429 (format nil "Stripe is rate-limiting these calls (HTTP 429): ~a. Wait and retry" message))
      (t (format nil "Stripe refused the request (HTTP ~d~@[, ~a~]~@[, parameter ~a~]): ~a" status tag param message)))))

(defun redirect-options ()
  "(:max-redirects 0) when this Nodecode's NLK:HTTP takes that keyword, so no
redirect is followed with the key and a 3xx comes back as words; NIL on an
older Nodecode, whose client takes none."
  (let ((lambda-list (ignore-errors (sb-kernel:%fun-lambda-list (fdefinition 'nlk:http)))))
    (and (listp lambda-list)
         (find "MAX-REDIRECTS" lambda-list
               :key (lambda (item)
                      (let ((name (if (consp item) (first item) item)))
                        (when (consp name) (setf name (second name)))
                        (and (symbolp name) (symbol-name name))))
               :test #'equal)
         (list :max-redirects 0))))

(defun call-api (method path &key params idempotency-key)
  "METHOD (:get or :post) to Stripe's /v1/PATH with PARAMS, (name value
...), in the query of a GET or the form body of a POST => the decoded answer
with its secrets taken out (WITHOUT-SECRETS). A missing or malformed key, a
base_url that is not plain, an unreachable API or a refusal is words, the key
scrubbed; a POST that may not have reached Stripe names its Idempotency-Key,
so the same call can be repeated safely."
  (let* ((key (usable-key))
         (base (base-url))
         (version (stripe-version))
         (encoded (form params))
         (url (format nil "~a/v1/~a~@[?~a~]" base path
                      (and (eq method :get) (plusp (length encoded)) encoded)))
         (retry (and idempotency-key
                     (format nil "; the write may or may not have been applied: repeat the call with idempotency_key ~s and Stripe applies it at most once"
                             idempotency-key))))
    (multiple-value-bind (text status)
        (handler-case
            (apply #'nlk:http method url
                   :headers (append (list (cons "accept" "application/json")
                                          (cons "Authorization" (format nil "Bearer ~a" key)))
                                    (and version (list (cons "Stripe-Version" version)))
                                    (and (eq method :post)
                                         (list (cons "content-type" "application/x-www-form-urlencoded")))
                                    (and idempotency-key (list (cons "Idempotency-Key" idempotency-key))))
                   :content (and (eq method :post) encoded)
                   :timeout (setting :timeout)
                   :connect-timeout (min 10 (setting :timeout))
                   (redirect-options))
          (error (condition)
            (fail "Stripe at ~a did not answer within the stripe section's timeout (~d s) or at all: ~a~@[~a~]"
                  base (setting :timeout) (scrub (nlk:one-line (princ-to-string condition))) retry)))
      (let ((text (if (stringp text) text ""))
            (status (if (integerp status) status 0)))
        (unless (<= 200 status 299)
          (fail "~a~@[~a~]" (scrub (refusal status text)) (and (>= status 500) retry)))
        (let ((object (handler-case (nlk:decode-json text) (error () nil))))
          (unless (hash-table-p object)
            (fail "Stripe answered /v1/~a with no JSON: ~a" path (nlk:clip (scrub (nlk:one-line text)) 300)))
          (without-secrets object))))))
