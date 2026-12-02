;;;; wire.lisp --- one call to ZAP's API, and the key that rides it.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; ZAP answers GET {base_url}/JSON/{component}/{view|action}/{name}/?params
;;;; with a JSON object, and /OTHER/... with a document (a report). The API
;;;; key rides the X-ZAP-API-Key header only, never the URL, and every
;;;; string this cell answers has the key scrubbed out of it first: an error
;;;; ZAP or the network echoes back cannot carry it into the conversation.
;;;; The key is sent in clear only to a loopback ZAP; any other base_url
;;;; must be https.

(in-package #:nodecode-zap)

(defun api-key ()
  "The key: the environment variable api_key_env names, else the section's
api_key, else NIL."
  (setting :api-key))

(defun scrub (text)
  "TEXT with the API key, wherever it appears, replaced by [redacted]."
  (let ((key (api-key))
        (text (or text "")))
    (if (and (stringp key) (>= (length key) 4))
        (loop for at = (search key text)
              while at
              do (setf text (concatenate 'string (subseq text 0 at) "[redacted]"
                                         (subseq text (+ at (length key)))))
              finally (return text))
        text)))

(defun base-url ()
  "The section's base_url without a trailing slash, refused when it would
carry the key in clear past this machine."
  (let* ((url (string-right-trim "/" (nlk:trimmed (or (setting :base-url) ""))))
         (host (url-host url)))
    (cond ((uiop:string-prefix-p "https://" url) url)
          ((and (uiop:string-prefix-p "http://" url)
                (or (string= host "localhost") (string= host "::1")
                    (let ((v4 (ipv4 host))) (and v4 (in-block-p v4 (ipv4 "127.0.0.0") 8)))))
           url)
          (t (fail "the zap section's base_url ~s must be https://, or http:// on a loopback address (127.0.0.1, localhost, ::1): the API key is never sent in clear past this machine; reach a remote ZAP over https or an SSH tunnel"
                   url)))))

(defun url-encode (text)
  "TEXT percent-encoded as a query value: UTF-8, every byte but the
unreserved characters escaped."
  (with-output-to-string (stream)
    (loop for byte across (sb-ext:string-to-octets (princ-to-string text) :external-format :utf-8)
          for c = (code-char byte)
          do (if (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "-._~"))
                 (write-char c stream)
                 (format stream "%~2,'0X" byte)))))

(defun api-url (format path params)
  "The URL of ZAP's API PATH under FORMAT (JSON or OTHER) with PARAMS, a
plist of (name value) where a NIL value is left out."
  (format nil "~a/~a/~a/~@[?~a~]" (base-url) format path
          (let ((pairs (loop for (name value) on params by #'cddr
                             when value
                               collect (format nil "~a=~a" name (url-encode value)))))
            (and pairs (format nil "~{~a~^&~}" pairs)))))

(defun exchange (format path params)
  "One GET to ZAP => (values BODY STATUS), refused with words (key
scrubbed) when ZAP cannot be reached."
  (let ((url (api-url format path params))
        (key (api-key)))
    (handler-case
        (multiple-value-bind (body status)
            (nlk:http :get url
                      :headers (append (list (cons "accept" "application/json"))
                                       (and key (list (cons "X-ZAP-API-Key" key))))
                      :timeout (setting :timeout)
                      :connect-timeout (min 10 (setting :timeout)))
          (values (if (stringp body) body "") (if (integerp status) status 0)))
      (error (condition)
        (fail "ZAP at ~a did not answer: ~a. Check that ZAP runs as a daemon (zap.sh -daemon -port 8080), that the zap section's base_url is its address, and that ~:[no API key is set: put the key ZAP was started with (-config api.key=...) in the environment variable api_key_env names~;the key in api_key_env is the one ZAP was started with~] - ZAP drops a request with a wrong or missing key without answering"
              (base-url) (scrub (princ-to-string condition)) key)))))

(defun call-api (path &rest params)
  "GET ZAP's JSON API PATH (e.g. \"spider/action/scan\") with PARAMS => the
decoded object. A refusal ZAP answers is words with its code and message."
  (multiple-value-bind (body status) (exchange "JSON" path params)
    (let ((object (handler-case (nlk:decode-json body) (error () nil))))
      (cond ((and (<= 200 status 299) (hash-table-p object)) object)
            ((hash-table-p object)
             (fail "ZAP refused ~a (HTTP ~d): ~a~@[ - ~a~]~a"
                   path status (or (gethash "code" object) "error")
                   (let ((message (gethash "message" object))) (and (stringp message) (scrub message)))
                   (if (member (gethash "code" object) '("bad_api_key" "missing_api_key") :test #'equal)
                       ". Set the key ZAP was started with (-config api.key=...) in the environment variable api_key_env names"
                       "")))
            (t (fail "ZAP answered ~a with HTTP ~d and no JSON: ~a"
                     path status (nlk:clip (scrub (nlk:one-line body)) 300)))))))

(defun fetch-document (path)
  "GET ZAP's OTHER API PATH (a report) => its text."
  (multiple-value-bind (body status) (exchange "OTHER" path '())
    (unless (<= 200 status 299)
      (fail "ZAP refused ~a (HTTP ~d): ~a" path status (nlk:clip (scrub (nlk:one-line body)) 300)))
    body))
