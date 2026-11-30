;;;; client.lisp --- Honcho v3 REST wire client.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Pure Common Lisp client over NLK:HTTP speaking Honcho's v3 REST API
;;;; (and root /health). Base URL normalization lives in config.lisp; this
;;;; file handles path/query encoding, optional auth headers, retryable HTTP
;;;; status backoff, batch chunking, and endpoint helpers.

(in-package #:nodecode-honcho)

;;; --- wire constants ---------------------------------------------------------

(defvar *retry-base-delay* 0.5
  "Base backoff in seconds for retryable HTTP statuses; tests may bind to 0.")

(defparameter +max-message-batch+ 50
  "Maximum messages per POST /v3/workspaces/{ws}/sessions/{sid}/messages call.")

(defparameter +max-conclusion-batch+ 50
  "Maximum conclusions per POST /v3/workspaces/{ws}/conclusions call.")

(defparameter +max-search-query-chars+ 300
  "Maximum search_query length sent on context and representation requests.")

(defparameter +retryable-statuses+ '(429 500 502 503 504)
  "HTTP status codes eligible for exponential backoff retry.")

;;; --- encoding and error helpers ---------------------------------------------

(defun url-segment (value)
  "Encode VALUE as one UTF-8 URL path segment."
  (quri:url-encode (if (stringp value) value (princ-to-string value))
                   :encoding :utf-8))

(defun encode-query-value (value)
  "Format VALUE as a Honcho query parameter string."
  (cond ((or (eq value :true) (eq value t)) "true")
        ((eq value :false) "false")
        ((floatp value) (format nil "~f" value))
        ((stringp value) value)
        (t (princ-to-string value))))

(defun normalize-query-pairs (params)
  "Accept either an alist of (KEY . VAL) pairs or a plist (KEY VAL ...)."
  (cond ((null params) '())
        ((some #'consp params) (remove nil params))
        (t (loop for (key value) on params by #'cddr
                 when key
                   collect (cons key value)))))

(defun build-query-string (params)
  "Encode alist or plist PARAMS as a query string, omitting NIL values."
  (let ((parts (loop for (key . value) in (normalize-query-pairs params)
                     when value
                       collect (format nil "~a=~a"
                                       (url-segment (if (stringp key)
                                                        key
                                                        (string-downcase (symbol-name key))))
                                       (url-segment (encode-query-value value))))))
    (if parts
        (format nil "?~{~a~^&~}" parts)
        "")))

(defun decode-body (answer)
  "Decode HTTP response ANSWER as JSON, returning an empty object when blank."
  (cond ((stringp answer)
         (if (plusp (length (nlk:trimmed answer)))
             (handler-case (nlk:decode-json answer)
               (error () (nlk:json-object)))
             (nlk:json-object)))
        ((or (vectorp answer) (hash-table-p answer)) answer)
        (t (or answer (nlk:json-object)))))

(defun clip-text (text limit)
  "Trimmed TEXT clipped to LIMIT characters."
  (let ((clean (nlk:trimmed (or text ""))))
    (if (> (length clean) limit)
        (subseq clean 0 limit)
        clean)))

(defun clip-search-query (query)
  "Trimmed QUERY clipped to +MAX-SEARCH-QUERY-CHARS+, or NIL when blank."
  (let ((text (and (non-empty query) (nlk:trimmed query))))
    (when text
      (if (> (length text) +max-search-query-chars+)
          (subseq text 0 +max-search-query-chars+)
          text))))

(defun format-validation-detail (items)
  "Summarize a FastAPI 422 validation detail array into one line."
  (let ((parts (loop for item across items
                     when (hash-table-p item)
                       collect (let ((msg (nlk:json-value item :string "msg"))
                                     (loc (nlk:json-value item :array "loc")))
                                 (cond ((and (vectorp loc) (plusp (length loc)) msg)
                                        (format nil "~{~a~^.~}: ~a"
                                                (coerce loc 'list)
                                                msg))
                                       (msg msg)
                                       (t (nlk:encode-json-object item)))))))
    (when parts
      (clip-text (format nil "~{~a~^; ~}" parts) 200))))

(defun extract-error-detail (answer status)
  "Extract a concise error detail from HTTP body ANSWER for STATUS."
  (let ((body (and (stringp answer)
                   (plusp (length (nlk:trimmed answer)))
                   (ignore-errors (nlk:decode-json answer)))))
    (or (when (hash-table-p body)
          (let ((detail (gethash "detail" body)))
            (or (and (stringp detail) (non-empty detail) (clip-text detail 200))
                (and (vectorp detail) (plusp (length detail))
                     (format-validation-detail detail))
                (and (hash-table-p detail)
                     (or (nlk:json-value detail :string "message")
                         (clip-text (nlk:encode-json-object detail) 200)))
                (let ((err (nlk:json-value body :string "error")))
                  (and (non-empty err) (clip-text err 200)))
                (let ((msg (nlk:json-value body :string "message")))
                  (and (non-empty msg) (clip-text msg 200)))
                (let ((nested (nlk:json-value body :string "error" "message")))
                  (and (non-empty nested) (clip-text nested 200))))))
        (and (stringp answer) (non-empty answer) (clip-text answer 200))
        (format nil "status ~d" status))))

(defun request-headers (cfg &key (auth t))
  "Build HTTP headers for CFG; omit Authorization when AUTH is NIL or key is blank."
  (let* ((key (and auth (non-empty (honcho-config-api-key cfg))))
         (base (list (cons "content-type" "application/json")
                     (cons "x-honcho-host" +host-header+))))
    (if key
        (cons (cons "authorization" (format nil "Bearer ~a" (nlk:trimmed key))) base)
        base)))

(defun chunk-sequence (items size)
  "Split list or vector ITEMS into a list of non-empty lists of at most SIZE."
  (let ((list (if items (coerce items 'list) '()))
        (step (max 1 size)))
    (loop for tail = list then (nthcdr step tail)
          while tail
          collect (loop for item in tail
                        repeat step
                        collect item))))

(defun response-items (body)
  "Normalize a JSON list/vector API response BODY into a Lisp list."
  (cond ((vectorp body) (coerce body 'list))
        ((listp body) body)
        ((hash-table-p body)
         (coerce (or (nlk:json-value body :array "items")
                     (nlk:json-value body :array "messages")
                     (nlk:json-value body :array "conclusions")
                     #())
                 'list))
        (t '())))

;;; --- core HTTP transport ----------------------------------------------------

(defun honcho-request (cfg method path
                       &key query body timeout (retries 1) (auth t))
  "Send METHOD to PATH on CFG's base URL with optional QUERY and JSON BODY.
Retries statuses in +RETRYABLE-STATUSES+ up to RETRIES times. Returns
(values decoded status) on HTTP 2xx, or signals HONCHO-ERROR."
  (let* ((url (concatenate 'string
                           (honcho-config-base-url cfg)
                           path
                           (build-query-string query)))
         (headers (request-headers cfg :auth auth))
         (payload (cond ((null body) nil)
                        ((stringp body) body)
                        (t (nlk:encode-json-object body))))
         (limit (max 1 (or timeout
                           (if (eq method :get)
                               (honcho-config-read-timeout cfg)
                               (honcho-config-write-timeout cfg))
                           15)))
         (max-retries (max 0 (or retries 0))))
    (loop for attempt from 0 to max-retries
          do (multiple-value-bind (answer status)
                 (handler-case
                     (nlk:http method url
                               :headers headers
                               :content payload
                               :timeout limit
                               :connect-timeout (min 10 limit))
                   ((or error sb-sys:deadline-timeout) (condition)
                     (fail "~a ~a: ~a"
                           (string-downcase (string method))
                           path
                           (nle:transport-failure-label condition url))))
               (cond ((< status 300)
                      (return (values (decode-body answer) status)))
                     ((and (member status +retryable-statuses+ :test #'=)
                           (< attempt max-retries))
                      (when (plusp *retry-base-delay*)
                        (sleep (* *retry-base-delay* (expt 2 attempt)))))
                     (t
                      (fail "HTTP ~d ~a ~a: ~a"
                            status
                            (string-upcase (string method))
                            path
                            (extract-error-detail answer status))))))))

;;; --- Honcho v3 endpoints ----------------------------------------------------

(defun api-health (cfg)
  "GET /health (root path, unauthenticated, no retries)."
  (honcho-request cfg :get "/health"
                  :auth nil
                  :timeout (honcho-config-read-timeout cfg)
                  :retries 0))

(defun api-queue-status (cfg ws &key session-id)
  "GET /v3/workspaces/{ws}/queue/status with optional SESSION-ID filter."
  (honcho-request cfg :get
                  (format nil "/v3/workspaces/~a/queue/status" (url-segment ws))
                  :query (list (cons "session_id" (non-empty session-id)))
                  :timeout (honcho-config-read-timeout cfg)))

(defun api-ensure-workspace (cfg ws)
  "POST /v3/workspaces to get or create workspace WS."
  (honcho-request cfg :post "/v3/workspaces"
                  :body (nlk:json-object "id" ws)
                  :timeout (honcho-config-write-timeout cfg)))

(defun api-ensure-peer (cfg ws peer-id &key (observe-me t observe-me-p))
  "POST /v3/workspaces/{ws}/peers to get or create PEER-ID."
  (let ((config (when observe-me-p
                  (nlk:json-object :when t "observe_me" (if observe-me t nil)))))
    (honcho-request cfg :post
                    (format nil "/v3/workspaces/~a/peers" (url-segment ws))
                    :body (nlk:json-object "id" peer-id
                                           :opt "configuration" config)
                    :timeout (honcho-config-write-timeout cfg))))

(defun api-ensure-session (cfg ws sid &key peers metadata)
  "POST /v3/workspaces/{ws}/sessions to get or create session SID."
  (honcho-request cfg :post
                  (format nil "/v3/workspaces/~a/sessions" (url-segment ws))
                  :body (nlk:json-object "id" sid
                                         :opt "peers" peers
                                         :opt "metadata" metadata)
                  :timeout (honcho-config-write-timeout cfg)))

(defun api-add-session-peers (cfg ws sid peers-spec)
  "POST /v3/workspaces/{ws}/sessions/{sid}/peers to attach PEERS-SPEC."
  (honcho-request cfg :post
                  (format nil "/v3/workspaces/~a/sessions/~a/peers"
                          (url-segment ws)
                          (url-segment sid))
                  :body peers-spec
                  :timeout (honcho-config-write-timeout cfg)))

(defun api-add-messages (cfg ws sid messages)
  "POST /v3/workspaces/{ws}/sessions/{sid}/messages in batches of +MAX-MESSAGE-BATCH+."
  (let ((chunks (chunk-sequence messages +max-message-batch+))
        (path (format nil "/v3/workspaces/~a/sessions/~a/messages"
                      (url-segment ws)
                      (url-segment sid)))
        (created '()))
    (dolist (chunk chunks created)
      (let ((body (honcho-request cfg :post path
                                  :body (nlk:json-object "messages" (coerce chunk 'vector))
                                  :timeout (honcho-config-write-timeout cfg))))
        (setf created (append created (response-items body)))))))

(defun api-session-context (cfg ws sid
                            &key (summary t) tokens peer-target peer-perspective
                            search-query search-top-k search-max-distance
                            max-conclusions)
  "GET /v3/workspaces/{ws}/sessions/{sid}/context.
Uses the v3 `summary' query parameter (never `include_summary' or
`limit_to_session'), sends `peer_perspective' only when `peer_target' is
non-empty, and includes search parameters only when `search_query' is non-empty."
  (let* ((target (non-empty peer-target))
         (perspective (and target (non-empty peer-perspective)))
         (query-text (clip-search-query search-query))
         (query (list (cons "summary" (if (and summary (not (eq summary :false)))
                                          :true
                                          :false))
                      (cons "tokens" tokens)
                      (cons "peer_target" target)
                      (cons "peer_perspective" perspective)
                      (cons "search_query" query-text)
                      (cons "search_top_k" (and query-text search-top-k))
                      (cons "search_max_distance" (and query-text search-max-distance))
                      (cons "max_conclusions" (and query-text max-conclusions)))))
    (honcho-request cfg :get
                    (format nil "/v3/workspaces/~a/sessions/~a/context"
                            (url-segment ws)
                            (url-segment sid))
                    :query query
                    :timeout (honcho-config-read-timeout cfg))))

(defun api-peer-card (cfg ws peer-id &key target)
  "GET /v3/workspaces/{ws}/peers/{peer}/card with optional TARGET peer."
  (honcho-request cfg :get
                  (format nil "/v3/workspaces/~a/peers/~a/card"
                          (url-segment ws)
                          (url-segment peer-id))
                  :query (list (cons "target" (non-empty target)))
                  :timeout (honcho-config-read-timeout cfg)))

(defun api-peer-representation (cfg ws peer-id
                                &key session-id target search-query
                                search-top-k search-max-distance
                                max-conclusions)
  "POST /v3/workspaces/{ws}/peers/{peer}/representation."
  (let* ((query-text (clip-search-query search-query))
         (body (nlk:json-object :opt "session_id" (non-empty session-id)
                                :opt "target" (non-empty target)
                                :opt "search_query" query-text
                                :opt "search_top_k" (and query-text search-top-k)
                                :opt "search_max_distance" (and query-text search-max-distance)
                                :opt "max_conclusions" max-conclusions)))
    (honcho-request cfg :post
                    (format nil "/v3/workspaces/~a/peers/~a/representation"
                            (url-segment ws)
                            (url-segment peer-id))
                    :body body
                    :timeout (honcho-config-read-timeout cfg))))

(defun api-workspace-search (cfg ws query &key (limit 10) filters)
  "POST /v3/workspaces/{ws}/search for semantic message search."
  (honcho-request cfg :post
                  (format nil "/v3/workspaces/~a/search" (url-segment ws))
                  :body (nlk:json-object "query" query
                                         :opt "limit" limit
                                         :opt "filters" filters)
                  :timeout (honcho-config-read-timeout cfg)))

(defun api-conclusions-query (cfg ws query &key (top-k 10) max-distance filters)
  "POST /v3/workspaces/{ws}/conclusions/query for derived peer conclusions."
  (honcho-request cfg :post
                  (format nil "/v3/workspaces/~a/conclusions/query" (url-segment ws))
                  :body (nlk:json-object "query" query
                                         :opt "top_k" top-k
                                         :opt "distance" max-distance
                                         :opt "filters" filters)
                  :timeout (honcho-config-read-timeout cfg)))

(defun api-create-conclusions (cfg ws conclusions)
  "POST /v3/workspaces/{ws}/conclusions in batches of +MAX-CONCLUSION-BATCH+."
  (let ((chunks (chunk-sequence conclusions +max-conclusion-batch+))
        (path (format nil "/v3/workspaces/~a/conclusions" (url-segment ws)))
        (created '()))
    (dolist (chunk chunks created)
      (let ((body (honcho-request cfg :post path
                                  :body (nlk:json-object "conclusions" (coerce chunk 'vector))
                                  :timeout (honcho-config-write-timeout cfg))))
        (setf created (append created (response-items body)))))))

(defun api-peer-chat (cfg ws peer-id query
                      &key target session-id (reasoning-level "low"))
  "POST /v3/workspaces/{ws}/peers/{peer}/chat for natural-language dialectic recall."
  (let ((body (nlk:json-object "query" query
                               :opt "reasoning_level" (non-empty reasoning-level)
                               :opt "target" (non-empty target)
                               :opt "session_id" (non-empty session-id)
                               :when t "stream" nil))
        (timeout (max (or (honcho-config-read-timeout cfg) 5)
                      (or (honcho-config-write-timeout cfg) 15))))
    (honcho-request cfg :post
                    (format nil "/v3/workspaces/~a/peers/~a/chat"
                            (url-segment ws)
                            (url-segment peer-id))
                    :body body
                    :timeout timeout)))
