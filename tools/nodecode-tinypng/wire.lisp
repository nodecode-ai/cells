;;;; wire.lisp --- the calls to the Tinify API, and the key that rides them.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Two calls make one image: POST {base_url}/shrink with the file's bytes
;;;; answers 201 and a Location, and that address answers the compressed
;;;; image, to a GET as it is, to a POST with JSON resized, converted or with
;;;; metadata kept. The key rides HTTP Basic auth as the password of the user
;;;; `api', in the Authorization header only. It is sent only over https, or
;;;; to a loopback address (a stand-in for tests), and only to base_url's own
;;;; host: a Location that names another address is refused, and no redirect
;;;; is followed. Every answer has the key scrubbed out.

(in-package #:nodecode-tinypng)

(define-condition account-stop (tinypng-error) ()
  (:documentation "A refusal that holds for every image: the key, or the month's limit."))

(defun api-key ()
  "The key: the environment variable api_key_env names, else the section's
api_key, else NIL."
  (setting :api-key))

(defun basic-credentials (key)
  "KEY as Tinify reads it: base64 of api:KEY."
  (cl-base64:string-to-base64-string (format nil "api:~a" key)))

(defun scrub (text)
  "TEXT with the key, and the form it takes in the header, replaced by [redacted]."
  (let ((text (or text ""))
        (key (api-key)))
    (if (and (stringp key) (>= (length key) 4))
        (reduce (lambda (text secret)
                  (format nil "~{~a~^[redacted]~}"
                          (loop with start = 0
                                for at = (search secret text :start2 start)
                                collect (subseq text start (or at (length text)))
                                while at
                                do (setf start (+ at (length secret))))))
                (list (basic-credentials key) key)
                :initial-value text)
        text)))

(defun usable-key ()
  "The key, refused with words when there is none, or when it holds a blank or
a character outside printable ASCII, which no Tinify key does."
  (let ((key (api-key)))
    (cond ((null key)
           (fail "no TinyPNG API key: get a free one at https://tinypng.com/developers and put it in the environment variable the tinypng section's api_key_env names (TINIFY_API_KEY)"))
          ((or (< (length key) 8) (notevery (lambda (c) (< 32 (char-code c) 127)) key))
           (fail "the key in the environment variable the tinypng section's api_key_env names (TINIFY_API_KEY) is not a TinyPNG API key: it is one run of letters and digits"))
          (t key))))

(defun loopback-host-p (host)
  "True when HOST is this machine by name or address."
  (member host '("localhost" "127.0.0.1" "[::1]") :test #'string-equal))

(defun base-url ()
  "The section's base_url without a trailing slash, refused unless it is
https://host[:port], or http:// on this machine, so the key never travels in
clear and never to a host hidden behind a user@ part."
  (let* ((url (string-right-trim "/" (nlk:trimmed (or (setting :base-url) ""))))
         (mark (search "://" url))
         (scheme (and mark (string-downcase (subseq url 0 mark))))
         (authority (and mark (subseq url (+ 3 mark))))
         (host (and authority (subseq authority 0 (or (position #\: authority :from-end t :start (or (position #\] authority) 0))
                                                      (length authority))))))
    (cond ((or (null authority) (zerop (length host))
               (find-if (lambda (c) (or (find c "\\@/?#") (<= (char-code c) 32) (>= (char-code c) 127))) authority))
           (fail "the tinypng section's base_url ~s is not a plain https://host[:port] address" url))
          ((string= scheme "https") url)
          ((and (string= scheme "http") (loopback-host-p host)) url)
          (t (fail "the tinypng section's base_url ~s must be https://, or http:// on this machine: the key is never sent in clear" url)))))

(defun header (headers name)
  "Header NAME of an answer's HEADERS, as a string, or NIL."
  (let ((value (and (hash-table-p headers) (gethash name headers))))
    (and value (princ-to-string value))))

(defun answer-text (body)
  "BODY, octets or a string, as text."
  (cond ((stringp body) body)
        ((vectorp body) (nlk:decode-octets (coerce body '(simple-array (unsigned-byte 8) (*))) "application/json; charset=utf-8"))
        (t "")))

(defun json-object (body)
  "BODY decoded, or NIL when it is no JSON object."
  (let ((object (ignore-errors (nlk:decode-json (answer-text body)))))
    (and (hash-table-p object) object)))

(defun refusal (status body)
  "Signal the words for Tinify's answer STATUS with BODY when it is no success:
ACCOUNT-STOP for the key and the month's limit, which hold for every image,
TINYPNG-ERROR for one image's trouble."
  (let* ((object (json-object body))
         (message (string-right-trim ". " (scrub (nlk:one-line (or (and object (stringp (gethash "message" object)) (gethash "message" object))
                                                                   (nlk:clip (answer-text body) 200)))))))
    (flet ((stop (control &rest arguments)
             (error 'account-stop :detail (apply #'format nil control arguments))))
      (case status
        (401 (stop "TinyPNG refused the API key (HTTP 401): ~a. Check the environment variable the tinypng section's api_key_env names (TINIFY_API_KEY)" message))
        (429 (stop "TinyPNG's limit for this key is reached (HTTP 429): ~a" message))
        (t (if (<= 300 status 399)
               (stop "TinyPNG answered a redirect (HTTP ~d), which is not followed with a key: check the tinypng section's base_url" status)
               (fail "TinyPNG refused it (HTTP ~d): ~a" status message)))))))

(defun call-api (method url &key content (content-type "application/json"))
  "METHOD to URL with CONTENT => (values OCTETS STATUS HEADERS), whatever the
status; an exchange that never answered is words, the key scrubbed."
  (let ((key (usable-key)))
    (handler-case
        (nlk:http method url
                  :headers (append (list (cons "Authorization" (format nil "Basic ~a" (basic-credentials key))))
                                   (and content (list (cons "Content-Type" content-type))))
                  :content content :binary t :max-redirects 0
                  :timeout (setting :timeout) :connect-timeout (min 10 (setting :timeout)))
      (error (condition)
        (fail "TinyPNG at ~a did not answer within the tinypng section's timeout (~d s) or at all: ~a"
              (base-url) (setting :timeout) (scrub (nlk:one-line (princ-to-string condition))))))))

(defun month-count (headers)
  "The compressions this key has made this month, as HEADERS say, or NIL."
  (let ((value (header headers "compression-count")))
    (and value (parse-integer value :junk-allowed t))))

(defun upload (octets)
  "Send OCTETS to be compressed => (values ADDRESS OUTPUT COUNT): where the
result waits, Tinify's own description of it, and the month's count."
  (let ((base (base-url)))
    (multiple-value-bind (body status headers)
        (call-api :post (format nil "~a/shrink" base) :content octets :content-type "application/octet-stream")
      (unless (eql status 201) (refusal status body))
      (let ((address (header headers "location"))
            (object (json-object body)))
        ;; The key goes to this address next: it must be under the base_url
        ;; the operator set, not wherever an answer points.
        (unless (and address (uiop:string-prefix-p (format nil "~a/output/" base) address)
                     (notany (lambda (c) (or (find c "\\@") (<= (char-code c) 32))) address))
          (fail "TinyPNG's answer names no result under ~a/output/" base))
        (values address (and object (gethash "output" object)) (month-count headers))))))

(defun download (address request)
  "The image at ADDRESS, made to REQUEST (a hash table of resize, convert,
transform, preserve) when there is one => (values OCTETS MEDIA-TYPE WIDTH
HEIGHT COUNT). Asked twice when the first try gets no answer or a 5xx: the
upload is already counted, and Tinify keeps the result for hours."
  (flet ((ask ()
           (if request
               (call-api :post address :content (nlk:encode-json-object request))
               ;; An empty body, not none: every request goes out with a
               ;; Content-Length, Tinify answers 415 to one that has it and no
               ;; type, and the HTTP client drops the type of a request without
               ;; content.
               (call-api :get address :content (make-array 0 :element-type '(unsigned-byte 8))))))
    (multiple-value-bind (body status headers)
        (handler-case (ask) (tinypng-error () (ask)))
      (when (<= 500 status 599)
        (multiple-value-setq (body status headers) (ask)))
      (unless (eql status 200) (refusal status body))
      (values body
              (let ((type (header headers "content-type")))
                (and type (string-downcase (nlk:trimmed (subseq type 0 (or (position #\; type) (length type)))))))
              (header headers "image-width") (header headers "image-height") (month-count headers)))))

(defun check-account ()
  "The month's count, read by an upload of nothing, which Tinify refuses
without counting it; a refused key or a reached limit signals ACCOUNT-STOP."
  (multiple-value-bind (body status headers) (call-api :post (format nil "~a/shrink" (base-url)))
    (let* ((object (json-object body))
           (code (and object (gethash "error" object))))
      (unless (or (eql status 201) (and (<= 400 status 499) (equal code "InputMissing")))
        (refusal status body))
      (month-count headers))))
