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
  "TEXT with the API key, wherever it appears, replaced by [redacted]. The
search resumes past each replacement, so a API key that [redacted] itself
contains cannot loop."
  (let ((key (api-key))
        (text (or text "")))
    (if (and (stringp key) (>= (length key) 4))
        (with-output-to-string (stream)
          (loop with start = 0
                for at = (search key text :start2 start)
                do (write-string text stream :start start :end (or at (length text)))
                while at
                do (write-string "[redacted]" stream)
                   (setf start (+ at (length key)))))
        text)))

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
http:// on this machine, so the API key goes only to the host it names and
never in clear past this machine."
  (let* ((raw (string-right-trim "/" (nlk:trimmed (or (setting :base-url) ""))))
         (mark (search "://" raw))
         (scheme (and mark (string-downcase (subseq raw 0 mark))))
         (url (if mark (concatenate 'string scheme (subseq raw mark)) raw))
         (host (url-host url)))
    (cond ((or (null host) (not (member scheme '("http" "https") :test #'equal)))
           (fail "the exa section's base_url ~s is not a plain http(s)://host[:port] address: userinfo (user@), backslashes, blanks, a query and a fragment are refused, so the host checked is the host the API key goes to"
                 raw))
          ((string= scheme "https") url)
          ((loopback-p host) url)
          (t (fail "the exa section's base_url ~s must be https://, or http:// on this machine (localhost, 127.0.0.1, ::1): the API key is never sent in clear past it"
                   raw)))))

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
