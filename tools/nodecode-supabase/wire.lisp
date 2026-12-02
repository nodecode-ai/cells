;;;; wire.lisp --- the two APIs a call reaches, and the two keys that ride them.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The Management API ({base_url}/v1/...) takes a personal access token as
;;;; Authorization: Bearer. A project's Data API, PostgREST at
;;;; {project_url}/rest/v1/..., takes the project's API key in the apikey
;;;; header, and a legacy JWT key in Authorization: Bearer as well; the new
;;;; publishable and secret keys (sb_...) are not JWTs and ride apikey only.
;;;; Neither key ever rides a URL or a body, neither is sent over plain http
;;;; past this machine, no redirect is followed with them, and every string
;;;; this cell answers has both scrubbed out first, so an error that echoes
;;;; one cannot carry it into the conversation.

(in-package #:nodecode-supabase)

(defun access-token ()
  "The personal access token: the environment variable access_token_env
names, else the section's access_token, else NIL."
  (setting :access-token))

(defun api-key ()
  "The project's API key: the environment variable api_key_env names, else
the section's api_key, else NIL."
  (setting :api-key))

(defun secrets ()
  "Both keys, when set, longest first."
  (sort (remove-duplicates
         (remove-if-not (lambda (secret) (and (stringp secret) (>= (length secret) 3)))
                        (list (ignore-errors (access-token)) (ignore-errors (api-key))))
         :test #'string=)
        #'> :key #'length))

(defun scrub (text)
  "TEXT with both keys, wherever they appear, replaced by [redacted], in one
pass: at each step the earliest match (the longest at one place) is
replaced and the search resumes past it, so a key that [redacted] itself
contains, or one key inside the other's replacement, cannot loop or
mangle the text."
  ;; An earlier scrub's own [redacted] is one more candidate, copied as it
  ;; stands: a key that starts inside it cannot mangle it, so scrubbing a
  ;; scrubbed text changes nothing and a body may be scrubbed before it is
  ;; clipped and again as the tool answers.
  (let ((text (if (stringp text) text (princ-to-string (or text ""))))
        (secrets (secrets)))
    (if (null secrets)
        text
        (with-output-to-string (stream)
          (loop with start = 0
                do (let ((best nil) (best-secret nil))
                     (dolist (secret (cons "[redacted]" secrets))
                       (let ((at (search secret text :start2 start)))
                         (when (and at (or (null best) (< at best)
                                           (and (= at best) (> (length secret) (length best-secret)))))
                           (setf best at best-secret secret))))
                     (write-string text stream :start start :end (or best (length text)))
                     (unless best (return))
                     (write-string "[redacted]" stream)
                     (setf start (+ best (length best-secret)))))))))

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

(defun checked-url (raw what)
  "RAW, the setting WHAT names, without a trailing slash and with its scheme
lowered; refused unless it is a plain https://host[:port] address, or
http:// on this machine, so a key goes only to the host it names and never
in clear past this machine."
  (let* ((raw (string-right-trim "/" (nlk:trimmed (or raw ""))))
         (mark (search "://" raw))
         (scheme (and mark (string-downcase (subseq raw 0 mark))))
         (url (if mark (concatenate 'string scheme (subseq raw mark)) raw))
         (host (url-host url)))
    (cond ((or (null host) (not (member scheme '("http" "https") :test #'equal)))
           (fail "the supabase section's ~a ~s is not a plain http(s)://host[:port] address: userinfo (user@), backslashes, blanks, a query and a fragment are refused, so the host checked is the host the key goes to"
                 what raw))
          ((string= scheme "https") url)
          ((loopback-p host) url)
          (t (fail "the supabase section's ~a ~s must be https://, or http:// on this machine (localhost, 127.0.0.1, ::1): a key is never sent in clear past it"
                   what raw)))))

(defun base-url ()
  "Where the Management API answers: the section's base_url, checked."
  (checked-url (setting :base-url) "base_url"))

(defun ref-p (text)
  "True when TEXT is a project ref: twenty lowercase ASCII letters."
  (and (stringp text) (= 20 (length text)) (every (lambda (c) (char<= #\a c #\z)) text)))

(defun project-ref (&optional given)
  "GIVEN, a call's project_ref, else the section's; refused unless it is a
project ref, or when neither names one."
  (let ((ref (if (and (stringp given) (plusp (length (nlk:trimmed given))))
                 (nlk:trimmed given)
                 (nlk:trimmed (or (setting :project-ref) "")))))
    (cond ((zerop (length ref))
           (fail "no project: pass project_ref, or set the supabase section's project_ref (supabase_projects lists the refs)"))
          ((not (ref-p ref))
           (fail "project_ref is twenty lowercase letters (the id in https://supabase.com/dashboard/project/REF), got ~s" ref))
          (t ref))))

(defun project-url ()
  "Where the section's project's Data API answers: project_url when set,
else https://REF.supabase.co for the section's project_ref."
  (let ((url (nlk:trimmed (or (setting :project-url) ""))))
    (if (plusp (length url))
        (checked-url url "project_url")
        (let ((ref (nlk:trimmed (or (setting :project-ref) ""))))
          (unless (ref-p ref)
            (fail "supabase_select reads the section's own project, whose API key api_key_env names: set the supabase section's project_ref (or project_url)"))
          (format nil "https://~a.supabase.co" ref)))))

(defun url-encode (text)
  "TEXT percent-encoded as a query value: UTF-8, every byte but the
unreserved characters escaped."
  (with-output-to-string (stream)
    (loop for byte across (sb-ext:string-to-octets (princ-to-string text) :external-format :utf-8)
          for c = (code-char byte)
          do (if (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "-._~"))
                 (write-char c stream)
                 (format stream "%~2,'0X" byte)))))

(defun query-string (pairs)
  "PAIRS, a list of (NAME . VALUE), as ?name=value&..., values encoded; empty
when there are none."
  (if pairs
      (format nil "?~{~a~^&~}"
              (loop for (name . value) in pairs
                    collect (format nil "~a=~a" (url-encode name) (url-encode value))))
      ""))

(defun message-of (body)
  "The message Supabase or PostgREST put in BODY, or BODY clipped."
  (let ((object (handler-case (nlk:decode-json body) (error () nil))))
    (or (and (hash-table-p object)
             (let ((parts (loop for key in '("message" "error" "msg" "details" "hint")
                                for value = (gethash key object)
                                when (and (stringp value) (plusp (length (nlk:trimmed value))))
                                  collect (nlk:one-line value))))
               (and parts (format nil "~{~a~^ - ~}" (remove-duplicates parts :test #'string= :from-end t)))))
        (let ((text (nlk:trimmed (or body ""))))
          (if (plusp (length text)) (nlk:clip (scrub (nlk:one-line text)) 300) "no message")))))

(defun api-refusal (status body)
  "Words for the Management API's answer STATUS with BODY when it is not a success."
  (let ((message (message-of body)))
    (case status
      (401 (format nil "Supabase refused the access token (HTTP 401): ~a. Check the personal access token in the environment variable the supabase section's access_token_env names (SUPABASE_ACCESS_TOKEN); create one at https://supabase.com/dashboard/account/tokens" message))
      (403 (format nil "Supabase refused this action for the access token (HTTP 403): ~a. Its account may have no access to that project, or a scoped token lacks the permission" message))
      (404 (format nil "Supabase has no such resource (HTTP 404): ~a. Check the project ref (supabase_projects lists them)" message))
      (429 (format nil "Supabase is rate-limiting these calls (HTTP 429): ~a. Wait and retry" message))
      (t (if (<= 300 status 399)
             (format nil "Supabase answered a redirect (HTTP ~d), which this cell does not follow with a key: check the supabase section's base_url" status)
             (format nil "Supabase answered HTTP ~d: ~a" status message))))))

(defun rest-refusal (status body)
  "Words for the Data API's answer STATUS with BODY when it is not a success."
  (let* ((object (handler-case (nlk:decode-json body) (error () nil)))
         (code (and (hash-table-p object) (stringp (gethash "code" object)) (gethash "code" object)))
         (message (message-of body)))
    (case status
      (401 (format nil "the project's Data API refused the API key (HTTP 401~@[, ~a~]): ~a. Check the key in the environment variable the supabase section's api_key_env names (SUPABASE_KEY)" code message))
      (t (if (<= 300 status 399)
             (format nil "the Data API answered a redirect (HTTP ~d), which this cell does not follow with a key: check the supabase section's project_url" status)
             (format nil "the Data API answered HTTP ~d~@[ (~a)~]: ~a" status code message))))))

(defun redirect-options ()
  "(:max-redirects 0) when this Nodecode's NLK:HTTP takes that keyword, so no
redirect is followed with a key and a 3xx comes back as words; NIL on an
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

(defun exchange (method url headers &optional content)
  "One request => (values TEXT STATUS); an unreachable host is words, the
keys scrubbed. Where the client allows it no redirect is followed, so a key
reaches only URL's host."
  (multiple-value-bind (text status)
      (handler-case
          (apply #'nlk:http method url :headers headers :content content
                                       :timeout (setting :timeout)
                                       :connect-timeout (min 10 (setting :timeout))
                                       (redirect-options))
        (error (condition)
          (fail "~a did not answer: ~a" (subseq url 0 (or (position #\? url) (length url)))
                (scrub (princ-to-string condition)))))
    (values (if (stringp text) text "") (if (integerp status) status 0))))

(defun call-api (method path &key body params)
  "METHOD the Management API's PATH (from /v1/...) with BODY, a JSON object,
and PARAMS, query (NAME . VALUE) pairs => the decoded answer; a missing
token, an unreachable API or a refusal is words, the keys scrubbed."
  (let ((token (access-token))
        (url (format nil "~a~a~a" (base-url) path (query-string params))))
    (unless token
      (fail "no Supabase access token: create a personal access token at https://supabase.com/dashboard/account/tokens and put it in the environment variable the supabase section's access_token_env names (SUPABASE_ACCESS_TOKEN)"))
    (multiple-value-bind (text status)
        (exchange method url
                  (append (list (cons "accept" "application/json")
                                (cons "authorization" (format nil "Bearer ~a" token)))
                          (and body (list (cons "content-type" "application/json"))))
                  (and body (nlk:encode-json-object body)))
      (unless (<= 200 status 299)
        (fail "~a" (scrub (api-refusal status text))))
      (if (zerop (length (nlk:trimmed text)))
          nil
          (handler-case (nlk:decode-json text)
            (error () (fail "Supabase answered ~a with no JSON: ~a" path (nlk:clip (scrub (nlk:one-line text)) 300))))))))

(defun jwt-p (key)
  "True when KEY is a legacy JWT API key (anon or service_role), which also
rides Authorization: Bearer; the sb_ publishable and secret keys do not."
  (uiop:string-prefix-p "eyJ" key))

(defun call-rest (table params &key (schema "public"))
  "GET the Data API's TABLE in SCHEMA with PARAMS, (NAME . VALUE) pairs =>
the decoded rows; a missing key, an unreachable API or a refusal is words,
the keys scrubbed."
  (let ((key (api-key))
        (url (format nil "~a/rest/v1/~a~a" (project-url) (url-encode table) (query-string params))))
    (unless key
      (fail "no Supabase API key for the Data API: put the project's publishable (or anon) key, from the dashboard's API Keys settings, in the environment variable the supabase section's api_key_env names (SUPABASE_KEY)"))
    (multiple-value-bind (text status)
        (exchange :get url
                  (append (list (cons "accept" "application/json")
                                (cons "apikey" key))
                          (and (jwt-p key) (list (cons "authorization" (format nil "Bearer ~a" key))))
                          (and (string/= schema "public") (list (cons "accept-profile" schema)))))
      (unless (<= 200 status 299)
        (fail "~a" (scrub (rest-refusal status text))))
      (handler-case (nlk:decode-json text)
        (error () (fail "the Data API answered ~a with no JSON: ~a" table (nlk:clip (scrub (nlk:one-line text)) 300)))))))
