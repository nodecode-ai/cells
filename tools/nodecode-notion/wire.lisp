;;;; wire.lisp --- one call to Notion's API, the token that rides it, and ids.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Notion answers {base_url}/v1/... with JSON, its version pinned by the
;;;; Notion-Version header the section's notion_version sets. The integration
;;;; token rides the Authorization header only, never a URL or a body, and
;;;; every string this cell answers has it scrubbed out first. An id is read
;;;; out of whatever the model was given (a page URL, a dashed or bare UUID)
;;;; down to its 32 hex digits, so nothing but an id ever reaches a path.

(in-package #:nodecode-notion)

(defun token ()
  "The integration token: the environment variable token_env names, else the
section's token, else NIL."
  (setting :token))

(defun scrub (text)
  "TEXT with the token, wherever it appears, replaced by [redacted]."
  (let ((key (token))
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
          (t (fail "the notion section's base_url ~s must be https://, or http:// on this machine (localhost, 127.0.0.1, ::1): the token is never sent in clear" url)))))

(defun notion-id (value what)
  "The Notion id VALUE carries, as a dashed UUID: VALUE may be a page URL, a
dashed UUID or 32 bare hex digits. The last run of 32 hex digits wins, which
is where Notion puts the id in a URL."
  (let* ((written (nlk:trimmed (if (stringp value) value "")))
         (path (subseq written 0 (or (position-if (lambda (c) (find c "?#")) written) (length written))))
         (hex (remove #\- path))
         (run-end nil) (run 0))
    (loop for i from 0 below (length hex)
          do (if (digit-char-p (char hex i) 16)
                 (progn (incf run) (when (>= run 32) (setf run-end (1+ i))))
                 (setf run 0)))
    (unless run-end
      (fail "~a is a Notion id or URL (32 hex digits, dashed or not), got ~s" what value))
    (let ((id (string-downcase (subseq hex (- run-end 32) run-end))))
      (format nil "~a-~a-~a-~a-~a" (subseq id 0 8) (subseq id 8 12) (subseq id 12 16)
              (subseq id 16 20) (subseq id 20 32)))))

(defun refusal (status body path)
  "Words for Notion's answer STATUS with BODY to PATH when it is not a success."
  (let* ((object (handler-case (nlk:decode-json body) (error () nil)))
         (code (and (hash-table-p object) (stringp (gethash "code" object)) (gethash "code" object)))
         (message (or (and (hash-table-p object) (stringp (gethash "message" object)) (gethash "message" object))
                      (nlk:clip (nlk:one-line (or body "")) 300))))
    (cond ((= status 401)
           (format nil "Notion refused the token (HTTP 401~@[, ~a~]): ~a Check the integration token in the environment variable the notion section's token_env names (NOTION_TOKEN)"
                   code message))
          ((or (equal code "object_not_found") (= status 404))
           (format nil "Notion cannot see that (HTTP 404~@[, ~a~]): ~a Share the page or database with the integration (its ... menu, Connections), or check the id"
                   code message))
          ((or (equal code "restricted_resource") (= status 403))
           (format nil "Notion refused ~a (HTTP 403~@[, ~a~]): ~a The integration lacks that capability; the operator grants it in the integration's settings"
                   path code message))
          ((= status 429)
           (format nil "Notion is rate-limiting these calls (HTTP 429): ~a Wait and retry" message))
          (t (format nil "Notion refused ~a (HTTP ~d~@[, ~a~]): ~a" path status code message)))))

(defun call-api (method path &optional body)
  "One call: METHOD (:get :post :patch) to Notion's /v1/PATH with BODY, a
JSON object => the decoded answer. A missing token, an unreachable API or a
refusal is words, the token scrubbed."
  (multiple-value-bind (object status text) (exchange method path body)
    (unless (<= 200 status 299)
      (fail "~a" (scrub (refusal status text path))))
    (unless (hash-table-p object)
      (fail "Notion answered ~a with no JSON: ~a" path (nlk:clip (scrub (nlk:one-line text)) 300)))
    object))

(defun exchange (method path body)
  "One call => (values DECODED-OR-NIL STATUS TEXT), whatever the status; a
missing token or an unreachable API is refused with words."
  (let ((key (token))
        (url (format nil "~a/v1/~a" (base-url) path)))
    (unless key
      (fail "no Notion token: create an internal integration at https://www.notion.so/profile/integrations, share the pages it may use with it, and put its token in the environment variable the notion section's token_env names (NOTION_TOKEN)"))
    (multiple-value-bind (text status)
        (handler-case
            (nlk:http method url
                      :headers (list* (cons "accept" "application/json")
                                      (cons "Authorization" (format nil "Bearer ~a" key))
                                      (cons "Notion-Version" (setting :notion-version))
                                      (and body (list (cons "content-type" "application/json"))))
                      :content (and body (nlk:encode-json-object body))
                      :timeout (setting :timeout)
                      :connect-timeout (min 10 (setting :timeout)))
          (error (condition)
            (fail "Notion at ~a did not answer: ~a" (base-url) (scrub (princ-to-string condition)))))
      (let ((text (if (stringp text) text ""))
            (status (if (integerp status) status 0)))
        (values (handler-case (nlk:decode-json text) (error () nil)) status text)))))
