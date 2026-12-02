;;;; wire.lisp --- one call to Context7's API, and the key that may ride it.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Context7 answers GET {base_url}/api/v2/libs/search and
;;;; /api/v2/context. A key is optional: without one Context7 serves at a
;;;; lower rate limit. When the operator sets one it rides the Authorization
;;;; header only, never the URL, and every string this cell answers has it
;;;; scrubbed out first, so an error that echoes it cannot carry it into the
;;;; conversation. The key is sent only over https, or to a loopback address.

(in-package #:nodecode-context7)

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

(defun url-host (url)
  "The host part of URL, lowercased, without port or brackets."
  (let* ((rest (subseq url (+ 3 (or (search "://" url) -3))))
         (end (or (position-if (lambda (c) (find c "/?#")) rest) (length rest)))
         (authority (subseq rest 0 end))
         (authority (subseq authority (1+ (or (position #\@ authority :from-end t) -1)))))
    (string-downcase
     (if (and (plusp (length authority)) (char= #\[ (char authority 0)))
         (subseq authority 1 (or (position #\] authority) (length authority)))
         (subseq authority 0 (or (position #\: authority) (length authority)))))))

(defun base-url ()
  "The section's base_url without a trailing slash, refused unless it is
https, or http on this machine."
  (let ((url (string-right-trim "/" (nlk:trimmed (or (setting :base-url) "")))))
    (cond ((uiop:string-prefix-p "https://" url) url)
          ((and (uiop:string-prefix-p "http://" url)
                (member (url-host url) '("localhost" "127.0.0.1" "::1") :test #'string=))
           url)
          (t (fail "the context7 section's base_url ~s must be https://, or http:// on this machine (localhost, 127.0.0.1, ::1)" url)))))

(defun url-encode (text)
  "TEXT percent-encoded as a query value: UTF-8, every byte but the
unreserved characters escaped."
  (with-output-to-string (stream)
    (loop for byte across (sb-ext:string-to-octets (princ-to-string text) :external-format :utf-8)
          for c = (code-char byte)
          do (if (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "-._~"))
                 (write-char c stream)
                 (format stream "%~2,'0X" byte)))))

(defun api-url (path params)
  "The URL of Context7's PATH with PARAMS, a plist of (name value) where a
NIL value is left out."
  (format nil "~a/api/v2/~a~@[?~a~]" (base-url) path
          (let ((pairs (loop for (name value) on params by #'cddr
                             when value
                               collect (format nil "~a=~a" name (url-encode value)))))
            (and pairs (format nil "~{~a~^&~}" pairs)))))

(defun refusal (status body)
  "Words for Context7's answer STATUS with BODY when it is not a success."
  (let* ((object (handler-case (nlk:decode-json body) (error () nil)))
         (code (and (hash-table-p object) (gethash "error" object)))
         (message (or (and (hash-table-p object) (stringp (gethash "message" object))
                           (gethash "message" object))
                      (nlk:clip (nlk:one-line (or body "")) 300))))
    (cond ((member status '(401 403))
           (format nil "Context7 refused the API key (HTTP ~d~@[, ~a~]): ~a Check the key in the environment variable the context7 section's api_key_env names (CONTEXT7_API_KEY), or unset it to use Context7 without a key"
                   status code message))
          ((= status 429)
           (format nil "Context7 is rate-limiting these calls (HTTP 429): ~a ~:[A free key from https://context7.com/dashboard in CONTEXT7_API_KEY raises the limit~;Wait and retry~]"
                   message (api-key)))
          ((equal code "library_not_found")
           (format nil "Context7 has no library by that id: ~a Find the id with context7_resolve first" message))
          (t (format nil "Context7 answered HTTP ~d~@[ (~a)~]: ~a" status code message)))))

(defun call-api (path &rest params)
  "GET Context7's PATH with PARAMS => the body text of a success; anything
else is refused with words, the key scrubbed."
  (let ((url (api-url path params))
        (key (api-key)))
    (multiple-value-bind (body status)
        (handler-case
            (nlk:http :get url
                      :headers (append (list (cons "accept" "application/json, text/plain"))
                                       (and key (list (cons "Authorization" (format nil "Bearer ~a" key)))))
                      :timeout (setting :timeout)
                      :connect-timeout (min 10 (setting :timeout)))
          (error (condition)
            (fail "Context7 at ~a did not answer: ~a" (base-url) (scrub (princ-to-string condition)))))
      (let ((body (if (stringp body) body ""))
            (status (if (integerp status) status 0)))
        (unless (<= 200 status 299)
          (fail "~a" (scrub (refusal status body))))
        body))))
