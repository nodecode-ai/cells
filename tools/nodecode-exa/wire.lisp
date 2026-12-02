;;;; wire.lisp --- one call to Exa's API, and the key that rides it.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Exa answers POST {base_url}/{search,contents,findSimilar,answer} with a
;;;; JSON object. The key rides the x-api-key header only, never the URL or
;;;; the body, and every string this cell answers has it scrubbed out first,
;;;; so an error that echoes it cannot carry it into the conversation. The
;;;; key is sent only over https, or to a loopback address.

(in-package #:nodecode-exa)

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
          (t (fail "the exa section's base_url ~s must be https://, or http:// on this machine (localhost, 127.0.0.1, ::1): the API key is never sent in clear" url)))))

(defun refusal (status body)
  "Words for Exa's answer STATUS with BODY when it is not a success."
  (let* ((object (handler-case (nlk:decode-json body) (error () nil)))
         (tag (and (hash-table-p object) (stringp (gethash "tag" object)) (gethash "tag" object)))
         (message (or (and (hash-table-p object) (stringp (gethash "error" object)) (gethash "error" object))
                      (nlk:clip (nlk:one-line (or body "")) 300))))
    (case status
      ((401 403)
       (format nil "Exa refused the API key (HTTP ~d~@[, ~a~]): ~a. Check the key in the environment variable the exa section's api_key_env names (EXA_API_KEY)"
               status tag message))
      (402 (format nil "Exa refused the call for lack of credits (HTTP 402): ~a. Top up at https://dashboard.exa.ai" message))
      (429 (format nil "Exa is rate-limiting these calls (HTTP 429): ~a. Wait and retry" message))
      (t (format nil "Exa answered HTTP ~d~@[ (~a)~]: ~a" status tag message)))))

(defun call-api (path body)
  "POST BODY, a JSON object, to Exa's PATH => the decoded answer; a missing
key, an unreachable API or a refusal is words, the key scrubbed."
  (let ((key (api-key))
        (url (format nil "~a/~a" (base-url) path)))
    (unless key
      (fail "no Exa API key: put one from https://dashboard.exa.ai/api-keys in the environment variable the exa section's api_key_env names (EXA_API_KEY)"))
    (multiple-value-bind (text status)
        (handler-case
            (nlk:http :post url
                      :headers (list (cons "accept" "application/json")
                                     (cons "content-type" "application/json")
                                     (cons "x-api-key" key))
                      :content (nlk:encode-json-object body)
                      :timeout (setting :timeout)
                      :connect-timeout (min 10 (setting :timeout)))
          (error (condition)
            (fail "Exa at ~a did not answer: ~a" (base-url) (scrub (princ-to-string condition)))))
      (let ((text (if (stringp text) text ""))
            (status (if (integerp status) status 0)))
        (unless (<= 200 status 299)
          (fail "~a" (scrub (refusal status text))))
        (let ((object (handler-case (nlk:decode-json text) (error () nil))))
          (unless (hash-table-p object)
            (fail "Exa answered ~a with no JSON: ~a" path (nlk:clip (scrub (nlk:one-line text)) 300)))
          object)))))
