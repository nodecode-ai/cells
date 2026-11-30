;;;; cell-test.lisp --- lifecycle, auth/config, redaction, Honcho v3 wire/tools,
;;;; cache-safe :round recall, multi-peer rooms, :frame capture, breaker, and /honcho.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every network request runs through a stubbed NLK:HTTP inside an unshared
;;;; loopback-only sandbox, proving the cell's complete contract offline.

(in-package #:nodecode.test)

;;; --- fixtures & helpers -----------------------------------------------------

(defvar *honcho-requests* '()
  "Every stubbed NLK:HTTP request, (METHOD URL . ARGS), newest first.")

(defvar *honcho-answer-fn* nil
  "Handler (METHOD URL ARGS) => (values BODY-TEXT STATUS) for stubbed NLK:HTTP.")

(defmacro with-honcho-wire (&body body)
  "Run BODY with NLK:HTTP stubbed and retry backoff disabled."
  `(let ((*honcho-requests* '())
         (*honcho-answer-fn* (lambda (method url args)
                               (declare (ignore method url args))
                               (error "unexpected honcho request")))
         (nodecode-honcho::*retry-base-delay* 0))
     (with-stubbed-fdefinition (nlk:http (method url &rest args)
                                (push (list* method url args) *honcho-requests*)
                                (funcall *honcho-answer-fn* method url args))
       ,@body)))

(defmacro with-honcho-sync (&body body)
  "Run BODY with stubbed HTTP and synchronous worker mode (*WORKERS* = NIL)."
  `(let ((nodecode-honcho::*workers* nil))
     (with-honcho-wire
       ,@body)))

(defun honcho-asked ()
  "Recorded stubbed HTTP requests, oldest first."
  (reverse *honcho-requests*))

(defun honcho-clear-requests ()
  "Reset recorded stubbed HTTP requests."
  (setf *honcho-requests* '()))

(defun honcho-request-raw-body (request)
  "Raw JSON request payload string from RECORDED REQUEST."
  (getf (cddr request) :content))

(defun honcho-request-body (request)
  "Decoded JSON object payload from RECORDED REQUEST."
  (let ((raw (honcho-request-raw-body request)))
    (when raw
      (nlk:decode-json raw))))

(defun honcho-request-header (request name)
  "Case-insensitive HTTP header lookup on RECORDED REQUEST."
  (cdr (assoc name (getf (cddr request) :headers) :test #'string-equal)))

(defun honcho-answer (text &optional (status 200))
  "Answer every stubbed HTTP request with TEXT and STATUS."
  (setf *honcho-answer-fn* (lambda (method url args)
                             (declare (ignore method url args))
                             (values text status))))

(defun honcho-route (&rest routes)
  "Route stubbed requests by the first matching (METHOD-OR-T NEEDLE HANDLER-OR-TEXT &OPTIONAL STATUS)."
  (setf *honcho-answer-fn*
        (lambda (method url args)
          (let ((hit (find-if (lambda (r)
                                (and (or (eq (first r) t) (eq (first r) method))
                                     (search (second r) url)))
                              routes)))
            (unless hit
              (error "unexpected honcho request: ~a ~a" method url))
            (let ((responder (third hit))
                  (status (or (fourth hit) 200)))
              (if (functionp responder)
                  (funcall responder method url args)
                  (values responder status)))))))

(defun honcho-tool (name arguments)
  "Call registered tool NAME through the contract wire with JSON object ARGUMENTS."
  (assert (nle::find-tool name) () "no tool named ~a" name)
  (nle::message-content (execute-wire-call "call-1" name (nlk:encode-json-object arguments))))

(defun honcho-round (op)
  "Invoke nodecode-honcho's registered :round hook with OP."
  (funcall (cell-hook "nodecode-honcho" :round)
           op
           (lambda (arg) (declare (ignore arg)) t)))

;;; --- 1. lifecycle -----------------------------------------------------------

(define-test-slice "honcho" "HONCHO-CELL-" :start nodecode-honcho:start-cell)

(define-cell-lifecycle-tests "honcho"
  (:fixture with-honcho-wire)
  (:config "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil)
  (:hooks :round :frame)
  (:help :honcho)
  (:command "honcho")
  (:running
   (is (nle::find-tool "honcho_search") "honcho_search is registered")
   (is (nle::find-tool "honcho_chat") "honcho_chat is registered")
   (is (nle::find-tool "honcho_remember") "honcho_remember is registered")
   (is (nle::find-tool "honcho_context") "honcho_context is registered")
   (is nodecode-honcho::*worker* "background worker runs")
   (is (typep nodecode-honcho::*config* 'nodecode-honcho:honcho-config) "config cached on start"))
  (:stopped
   (is (null (nle::find-tool "honcho_search")) "stop unregisters honcho_search")
   (is (null (nle::find-tool "honcho_chat")) "stop unregisters honcho_chat")
   (is (null (nle::find-tool "honcho_remember")) "stop unregisters honcho_remember")
   (is (null (nle::find-tool "honcho_context")) "stop unregisters honcho_context")
   (is (null nodecode-honcho::*worker*) "stop clears worker")
   (is (null nodecode-honcho::*config*) "stop clears config"))
  (:refused
   ("api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil "observation_mode" "bogus")
   ("api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil "injection_mode" "bogus")
   ("api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil "dialectic_reasoning" "bogus")
   ("api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil "context_tokens" 100)
   ("api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil "read_timeout" 0)
   ("api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil "search_max_distance" "1.5")
   ("api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil "search_max_distance" "0"))
  (:idle nodecode-honcho:honcho-error
         (nodecode-honcho::run-command "" nil)))

;;; --- 2. auth & config -------------------------------------------------------

(deftest honcho-cell-remote-without-key-is-refused ()
  (with-honcho-sync
    (with-stubbed-fdefinition (uiop:getenv (name) (and (string= name "__NONE__") nil))
      (is-carrying (text (refusal-text nlk:config-refusal
                                       (honcho-start "base_url" "https://api.honcho.dev"
                                                     "use_shared_config" nil)))
        ("needs an API key" "remote refusal names missing API key")
        ("HONCHO_API_KEY" "refusal names HONCHO_API_KEY"))
      (is (null (nle::find-tool "honcho_search")) "refused start installs nothing"))))

(deftest honcho-cell-localhost-starts-without-key-and-omits-auth ()
  (with-honcho-sync
    (with-stubbed-fdefinition (uiop:getenv (name) (and (string= name "__NONE__") nil))
      (with-cell-stop ((honcho-start "base_url" "http://localhost:8000" "use_shared_config" nil))
        (honcho-answer "[]")
        (honcho-tool "honcho_search" (nlk:json-object "query" "lisp"))
        (let ((reqs (honcho-asked)))
          (is (= 2 (length reqs)) "search queries messages and conclusions")
          (is (null (honcho-request-header (first reqs) "authorization")) "no Authorization header on local zero-auth")
          (is (null (honcho-request-header (second reqs) "authorization")) "no Authorization header on conclusions query"))))))

(deftest honcho-cell-remote-allow-unauthenticated-starts-without-key ()
  (with-honcho-sync
    (with-stubbed-fdefinition (uiop:getenv (name) (and (string= name "__NONE__") nil))
      (with-cell-stop ((honcho-start "base_url" "https://honcho.internal.example"
                                     "allow_unauthenticated" t
                                     "use_shared_config" nil))
        (honcho-answer "{\"status\":\"ok\"}")
        (let ((out (nodecode-honcho:honcho-status :probe t)))
          (is (search "auth=none" out) "status reports auth=none")
          (is (null (honcho-request-header (first (honcho-asked)) "authorization")) "no Authorization header sent"))))))

(deftest honcho-cell-config-print-object-never-leaks-api-key ()
  (let* ((secret "hch_topsecret_do_not_print_9876543210")
         (with-key (nodecode-honcho::make-honcho-config :api-key secret :workspace "ws1"))
         (without-key (nodecode-honcho::make-honcho-config :api-key nil :workspace "ws1"))
         (printed-1 (prin1-to-string with-key))
         (printed-2 (princ-to-string with-key))
         (printed-none (prin1-to-string without-key)))
    (is (null (search secret printed-1)) "prin1 never exposes api-key")
    (is (null (search secret printed-2)) "princ never exposes api-key")
    (is (search "[redacted]" printed-1) "redacted marker shown when key present")
    (is (search "key=none" printed-none) "none marker shown when key absent")))

(deftest honcho-cell-normalize-base-url-and-sanitize-id ()
  (is (equal "https://api.honcho.dev" (nodecode-honcho::normalize-base-url "api.honcho.dev/v3/")) "adds https and strips /v3/")
  (is (equal "https://api.honcho.dev" (nodecode-honcho::normalize-base-url "HTTPS://API.HONCHO.DEV/v3/v3/?a=1#frag")) "strips repeated /v3, query, and fragment")
  (is (equal "http://localhost:8000" (nodecode-honcho::normalize-base-url "localhost:8000/v3")) "adds http for localhost")
  (is (equal "http://127.0.0.1:8000" (nodecode-honcho::normalize-base-url "127.0.0.1:8000/")) "adds http for 127.0.0.1")
  (is (equal "http://[::1]:8000" (nodecode-honcho::normalize-base-url "[::1]:8000/v3/")) "adds http for IPv6 loopback")
  (is (equal "alice_dev-01" (nodecode-honcho::sanitize-id "  Alice_Dev@01!!  ")) "lowercases and replaces invalid chars")
  (is (equal "fallback" (nodecode-honcho::sanitize-id "!!!@@@###" "fallback")) "uses fallback when all chars invalid")
  (let* ((long-raw (make-string 600 :initial-element #\a))
         (sanitized (nodecode-honcho::sanitize-id long-raw)))
    (is (= 512 (length sanitized)) "enforces 512-char Honcho resource ID bound")
    (is (cl-ppcre:scan "^[a-zA-Z0-9_-]+$" sanitized) "sanitized ID matches Honcho regex")))

(deftest honcho-cell-shared-config-loading-and-section-precedence ()
  (with-honcho-sync
    (with-temp-directory (dir "honcho-shared")
      (let* ((cfg-path (merge-pathnames "config.json" dir))
             (shared-json
               (nlk:encode-json-object
                (nlk:json-object
                 "baseUrl" "https://shared.honcho.test/v3/"
                 "workspace" "root-ws"
                 "peerName" "root-peer"
                 "auth" (nlk:json-object "apiKey" "${TEST_HONCHO_TOKEN}")
                 "sessions" (nlk:json-object "/tmp/alpha-repo" "pinned-alpha")
                 "hosts" (nlk:json-object
                          "nodecode" (nlk:json-object
                                      "workspace" "host-ws"
                                      "peerName" "host-peer"
                                      "aiPeer" "host-ai"
                                      "observationMode" "directional"
                                      "injectionMode" "session-start"
                                      "sessions" (nlk:json-object "/tmp/beta-repo" "pinned-beta")))))))
        (uiop:with-output-file (out cfg-path :if-exists :supersede)
          (write-string shared-json out))
        (with-stubbed-fdefinition (uiop:getenv (name)
                                   (cond ((string= name "HONCHO_CONFIG_DIR") (namestring dir))
                                         ((string= name "TEST_HONCHO_TOKEN") "hch_env_expanded_key_123456")
                                         (t nil)))
          ;; Inherit from shared config + hosts.nodecode overlay when section leaves fields unset
          (with-cell-stop ((honcho-start "use_shared_config" t))
            (let ((cfg nodecode-honcho::*config*))
              (is (equal "https://shared.honcho.test" (nodecode-honcho::honcho-config-base-url cfg)) "shared baseUrl normalized")
              (is (equal "hch_env_expanded_key_123456" (nodecode-honcho::honcho-config-api-key cfg)) "expands ${ENV} in auth.apiKey")
              (is (equal "host-ws" (nodecode-honcho::honcho-config-workspace cfg)) "hosts.nodecode overlays root workspace")
              (is (equal "host-peer" (nodecode-honcho::honcho-config-peer-name cfg)) "hosts.nodecode overlays root peerName")
              (is (equal "host-ai" (nodecode-honcho::honcho-config-ai-peer cfg)) "hosts.nodecode sets aiPeer")
              (is (equal "directional" (nodecode-honcho::honcho-config-observation-mode cfg)) "hosts.nodecode sets observationMode")
              (is (equal "session-start" (nodecode-honcho::honcho-config-injection-mode cfg)) "hosts.nodecode sets injectionMode")
              (is (equal "pinned-alpha" (nodecode-honcho::resolve-honcho-session-id cfg "s1" "/tmp/alpha-repo" nil "host-peer")) "root sessions map pins cwd")
              (is (equal "pinned-beta" (nodecode-honcho::resolve-honcho-session-id cfg "s1" "/tmp/beta-repo" nil "host-peer")) "host sessions map pins cwd")))
          ;; Explicit Nodecode section settings take precedence over shared config
          (with-cell-stop ((honcho-start "use_shared_config" t
                                         "workspace" "section-ws"
                                         "peer_name" "section-peer"
                                         "injection_mode" "tools-only"))
            (let ((cfg nodecode-honcho::*config*))
              (is (equal "section-ws" (nodecode-honcho::honcho-config-workspace cfg)) "section workspace overrides shared")
              (is (equal "section-peer" (nodecode-honcho::honcho-config-peer-name cfg)) "section peer_name overrides shared")
              (is (equal "tools-only" (nodecode-honcho::honcho-config-injection-mode cfg)) "section injection_mode overrides shared")
              (is (equal "hch_env_expanded_key_123456" (nodecode-honcho::honcho-config-api-key cfg)) "unset api_key still inherited from shared"))))))))

;;; --- 3. secret redaction, filtering & prompt formatting ---------------------

(deftest honcho-cell-redact-secrets-scrubs-credentials-and-custom-patterns ()
  (let* ((pem (format nil "-----BEGIN RSA PRIVATE KEY-----~%MIIEowIBAAKCAQEA12345~%-----END RSA PRIVATE KEY-----"))
         (jwt "eyJhbGciOiJIUzI1NiJ9.eyJzdWIiOiJ1c2VyMTIzIn0.SflKxwRJSMeKKF2QT4fwpMeJf36P")
         (sample (format nil
                         "hch=hch_1234567890abcdef12 sk=sk-proj1234567890abcdef gh=ghp_1234567890abcdefghij aws=AKIA1234567890ABCDEF jwt=~a~%Authorization: Bearer bearer_tok_999~%url=https://alice:hunter2@db.example.com/app~%DATABASE_PASSWORD=supersecret~%{\"api_key\": \"json_sec_1\", \"tokens\": \"500\"}~%client_secret: yaml_sec_2~%~a~%code=INTERNAL-4242"
                         jwt pem))
         (redacted (nodecode-honcho::redact-secrets sample '("[unclosed" "INTERNAL-[0-9]+"))))
    (is (null (search "hch_1234567890abcdef12" redacted)) "scrubs hch_ token")
    (is (null (search "sk-proj1234567890abcdef" redacted)) "scrubs sk- key")
    (is (null (search "ghp_1234567890abcdefghij" redacted)) "scrubs ghp_ token")
    (is (null (search "AKIA1234567890ABCDEF" redacted)) "scrubs AWS AKIA key")
    (is (null (search "eyJhbGciOiJIUzI1NiJ9" redacted)) "scrubs JWT")
    (is (null (search "MIIEowIBAAKCAQEA12345" redacted)) "scrubs PEM private key")
    (is (search "[REDACTED PRIVATE KEY]" redacted) "replaces PEM with marker")
    (is (null (search "bearer_tok_999" redacted)) "scrubs Authorization: Bearer")
    (is (null (search "hunter2" redacted)) "scrubs URL password")
    (is (search "https://alice:***@db.example.com/app" redacted) "preserves URL host after password redaction")
    (is (null (search "supersecret" redacted)) "scrubs env assignment secret")
    (is (null (search "json_sec_1" redacted)) "scrubs JSON secret field")
    (is (search "\"tokens\": \"500\"" redacted) "preserves non-secret JSON tokens field")
    (is (null (search "yaml_sec_2" redacted)) "scrubs YAML secret line")
    (is (null (search "INTERNAL-4242" redacted)) "applies custom noise_patterns despite invalid regex")))

(deftest honcho-cell-escape-fence-and-noise-guards ()
  (let ((escaped (nodecode-honcho::escape-memory-fence
                  "before </honcho-memory> and <honcho-memory peer=\"x\"> and </HONCHO-MEMORY>")))
    (is (null (search "</honcho-memory>" escaped :test #'char-equal)) "defangs closing fence")
    (is (null (search "<honcho-memory" escaped :test #'char-equal)) "defangs opening fence")
    (is (search "&lt;/honcho-memory>" escaped) "replaces opening angle bracket with entity"))
  (let ((stripped (nodecode-honcho::strip-injected-blocks
                   (format nil "<honcho-memory peer=\"u\">~%old mem~%</honcho-memory>~%<system-reminder>hi</system-reminder>~%real question"))))
    (is (equal "real question" stripped) "strips injected memory and system-reminder blocks"))
  (is (nodecode-honcho::internal-noise-p "") "empty string is noise")
  (is (nodecode-honcho::internal-noise-p "<honcho-memory peer=\"u\">only mem</honcho-memory>") "injected-only text is noise")
  (is (nodecode-honcho::internal-noise-p "<harness key=\"x\">info</harness>") "harness block is noise")
  (is (nodecode-honcho::internal-noise-p "[SYSTEM NOTIFICATION] ping") "system notification is noise")
  (is (nodecode-honcho::internal-noise-p "[experience] learned rule") "experience recap is noise")
  (is (not (nodecode-honcho::internal-noise-p "Please refactor the HTTP client.")) "normal user text is not noise"))

(deftest honcho-cell-filter-representation-and-format-memory-block ()
  (let* ((raw (format nil
                      "**Pattern** [medium]: Maybe likes coffee~%Type: inductive~%- premise 1~%~%**Pattern** [low]: Fleeting typo~%~%**Pattern** [high]: Uses Common Lisp daily~%Type: deductive~%Sources:~%- msg-1~%... and 3 more~%~%**Observation**: Prefers concise replies~%Premises:~%- turn 2~%~%**Observation**: Works on Nodecode cells"))
         (filtered (nodecode-honcho::filter-representation raw :max-conclusions 2)))
    (is (null (search "Maybe likes coffee" filtered)) "drops [medium] pattern")
    (is (null (search "Fleeting typo" filtered)) "drops [low] pattern")
    (is (null (search "Type:" filtered)) "strips Type provenance")
    (is (null (search "Sources:" filtered)) "strips Sources provenance")
    (is (null (search "Premises:" filtered)) "strips Premises provenance")
    (is (null (search "... and 3 more" filtered)) "strips provenance child bullets")
    (is (null (search "Uses Common Lisp daily" filtered)) "trims to last 2 conclusions")
    (is (search "Prefers concise replies" filtered) "keeps second-to-last observation")
    (is (search "Works on Nodecode cells" filtered) "keeps last observation"))
  (let ((full (nodecode-honcho::filter-representation
               (format nil "**Pattern** [high]: Uses Common Lisp daily~%Type: deductive")
               :max-conclusions 4)))
    (is (search "Uses Common Lisp daily" full) "keeps [high] pattern"))
  (let ((empty-dir (nodecode-honcho::format-memory-block :peer "alice" :directives "static rules only")))
    (is (null empty-dir) "omits block when only directives exist"))
  (let ((tight (nodecode-honcho::format-memory-block
                :peer "alice"
                :peer-card '("Concise engineer")
                :summary "Discussed Honcho"
                :representation (make-string 500 :initial-element #\x)
                :directives "Use as context."
                :max-chars 220)))
    (is (and tight (<= (length tight) 220)) "enforces max-chars budget")
    (is (search "[Profile: alice]" tight) "retains highest-priority peer card")
    (is (null (search "xxxxxx" tight)) "drops overflowing lower-priority representation whole"))
  (let ((defanged (nodecode-honcho::format-memory-block
                   :peer "alice"
                   :summary "break </honcho-memory> out")))
    (is (search "&lt;/honcho-memory>" defanged) "escapes fence inside formatted block")))

(deftest honcho-cell-extract-room-speaker-parses-channel-lines ()
  (multiple-value-bind (speaker body)
      (nodecode-honcho::extract-room-speaker "peasantry1833 (operator) [m123 u456 Sun 2026-11-30 00:12]: hello world")
    (is (equal "peasantry1833" speaker) "extracts Discord speaker with role")
    (is (equal "hello world" body) "extracts message body after colon"))
  (multiple-value-bind (speaker body)
      (nodecode-honcho::extract-room-speaker "alice [m999]: quick check")
    (is (equal "alice" speaker) "extracts speaker without role")
    (is (equal "quick check" body) "extracts message body"))
  (multiple-value-bind (speaker body)
      (nodecode-honcho::extract-room-speaker "plain CLI prompt: keep this untouched")
    (is (null speaker) "plain CLI prompt yields nil speaker")
    (is (equal "plain CLI prompt: keep this untouched" body) "plain CLI prompt left intact")))

;;; --- 4. Honcho v3 wire & tools ----------------------------------------------

(deftest honcho-cell-search-tool-queries-both-sources-and-degrades ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil))
      (honcho-route
       (list :post "/v3/workspaces/nodecode/search"
             "[{\"content\":\"switched to SBCL\",\"peer_id\":\"operator\"}]")
       (list :post "/v3/workspaces/nodecode/conclusions/query"
             "[{\"content\":\"Prefers Common Lisp\",\"observed_id\":\"operator\"}]"))
      (let ((out (honcho-tool "honcho_search" (nlk:json-object "query" "lisp" "limit" 3))))
        (is-carrying (text out)
          ("Conclusions (1):" "includes derived conclusions")
          ("Prefers Common Lisp" "includes conclusion content")
          ("Messages (1):" "includes raw messages")
          ("switched to SBCL" "includes message content")))
      (let ((reqs (honcho-asked)))
        (is (= 2 (length reqs)) "hits both search and conclusions/query")
        (is (equal "https://honcho.test/v3/workspaces/nodecode/search" (second (first reqs))) "hits workspace search")
        (is (equal "https://honcho.test/v3/workspaces/nodecode/conclusions/query" (second (second reqs))) "hits conclusions/query")
        (is (equal "Bearer k-test" (honcho-request-header (first reqs) "authorization")) "sends bearer token"))
      ;; Graceful degradation when one source fails
      (honcho-clear-requests)
      (honcho-route
       (list :post "/v3/workspaces/nodecode/search" "{\"detail\":\"boom\"}" 500)
       (list :post "/v3/workspaces/nodecode/conclusions/query"
             "[{\"content\":\"Still works\",\"observed_id\":\"operator\"}]"))
      (let ((degraded (honcho-tool "honcho_search" (nlk:json-object "query" "lisp"))))
        (is (search "Still works" degraded) "degrades cleanly when messages search fails"))
      ;; Both sources fail -> repair message
      (honcho-route
       (list :post "/v3/workspaces/nodecode/search" "{\"detail\":\"down\"}" 500)
       (list :post "/v3/workspaces/nodecode/conclusions/query" "{\"detail\":\"down\"}" 500))
      (is-carrying (text (honcho-tool "honcho_search" (nlk:json-object "query" "lisp")))
        ("ERROR: honcho:" "returns tool repair when both sources fail")))))

(defun honcho-scoped-conclusions-query (method url args)
  "Answer conclusions/query as Honcho v3 does: 422 unless the filters name an observer and an observed."
  (declare (ignore method url))
  (let* ((raw (getf args :content))
         (body (and raw (nlk:decode-json raw)))
         (filters (and (hash-table-p body) (gethash "filters" body))))
    (if (and (hash-table-p filters)
             (or (gethash "observer" filters) (gethash "observer_id" filters))
             (or (gethash "observed" filters) (gethash "observed_id" filters)))
        (values "[{\"content\":\"Keeps a pet axolotl\",\"observed_id\":\"operator\"}]" 200)
        (values "{\"detail\":\"observer and observed must be specified for semantic search.\"}" 422))))

(defun honcho-conclusions-filters ()
  "The filters object of the last recorded conclusions/query request."
  (let ((req (find-if (lambda (r) (search "/conclusions/query" (second r))) *honcho-requests*)))
    (and req (gethash "filters" (honcho-request-body req)))))

(deftest honcho-cell-search-scopes-conclusions-to-an-observer-and-observed ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil))
      (honcho-route
       (list :post "/v3/workspaces/nodecode/search" "[]")
       (list :post "/v3/workspaces/nodecode/conclusions/query" #'honcho-scoped-conclusions-query))
      (is-carrying (text (honcho-tool "honcho_search" (nlk:json-object "query" "axolotl")))
        ("Keeps a pet axolotl" "finds a conclusion Honcho serves only to a scoped query"))
      (is-carrying (text (nodecode-honcho::run-command "search axolotl" nil))
        ("Keeps a pet axolotl" "/honcho search finds it too"))
      (let ((filters (honcho-conclusions-filters)))
        (is (equal "operator" (and filters (gethash "observer" filters))) "unified: the peer observes itself")
        (is (equal "operator" (and filters (gethash "observed" filters))) "unified: the peer is the one observed")))
    (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil
                                   "observation_mode" "directional"))
      (honcho-clear-requests)
      (honcho-route
       (list :post "/v3/workspaces/nodecode/search" "[]")
       (list :post "/v3/workspaces/nodecode/conclusions/query" #'honcho-scoped-conclusions-query))
      (is-carrying (text (honcho-tool "honcho_search" (nlk:json-object "query" "axolotl" "peer" "alice")))
        ("Keeps a pet axolotl" "a directional search for one speaker finds it"))
      (let ((filters (honcho-conclusions-filters)))
        (is (equal "nodecode" (and filters (gethash "observer" filters))) "directional: the AI peer is the observer")
        (is (equal "alice" (and filters (gethash "observed" filters))) "directional: the named speaker is the one observed")))))

(deftest honcho-cell-chat-tool-sends-stream-false-and-reasoning-level ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil))
      (honcho-route
       (list :post "/v3/workspaces/nodecode/peers/operator/chat"
             "{\"content\":\"Operator prefers concise Common Lisp answers.\"}")
       (list :post "/v3/workspaces" "{\"id\":\"nodecode\"}"))
      (let ((out (honcho-tool "honcho_chat"
                              (nlk:json-object "query" "How does the user like answers?"
                                               "reasoning_level" "high"))))
        (is (search "concise Common Lisp answers" out) "returns dialectic answer"))
      (let* ((chat-req (find-if (lambda (r) (search "/chat" (second r))) (honcho-asked)))
             (raw (honcho-request-raw-body chat-req))
             (body (honcho-request-body chat-req)))
        (is (not (null chat-req)) "posted to peer chat endpoint")
        (is (equal "https://honcho.test/v3/workspaces/nodecode/peers/operator/chat" (second chat-req)) "uses unified peer path")
        (is (search "\"stream\":false" raw) "serializes explicit JSON false for stream")
        (is (equal "high" (nlk:json-value body :string "reasoning_level")) "sends requested reasoning_level")
        (is (null (nth-value 1 (gethash "target" body))) "omits target in unified mode")))))

(deftest honcho-cell-remember-tool-redacts-secrets-and-posts-conclusions ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test"
                                   "base_url" "https://honcho.test"
                                   "use_shared_config" nil
                                   "noise_patterns" #("SECRET-TAG-[0-9]+")))
      (honcho-route
       (list :post "/v3/workspaces/nodecode/conclusions" "[{\"id\":\"c1\"}]")
       (list :post "/v3/workspaces" "{\"id\":\"nodecode\"}"))
      (let ((out (honcho-tool "honcho_remember"
                              (nlk:json-object "content" "Uses sk-1234567890abcdefghij and SECRET-TAG-77 in Emacs"))))
        (is (search "Remembered for operator" out) "confirms stored conclusion"))
      (let* ((req (find-if (lambda (r) (search "/conclusions" (second r))) (honcho-asked)))
             (body (honcho-request-body req))
             (items (nlk:json-value body :array "conclusions"))
             (first-item (aref items 0))
             (content (nlk:json-value first-item :string "content")))
        (is (equal "https://honcho.test/v3/workspaces/nodecode/conclusions" (second req)) "posts to conclusions endpoint")
        (is (null (search "sk-1234567890abcdefghij" content)) "redacts API key before upload")
        (is (null (search "SECRET-TAG-77" content)) "redacts custom noise_patterns before upload")
        (is (search "in Emacs" content) "keeps non-secret fact")
        (is (equal "operator" (nlk:json-value first-item :string "observer_id")) "unified observer_id is user")
        (is (equal "operator" (nlk:json-value first-item :string "observed_id")) "unified observed_id is user")
        (is (nodecode-honcho::non-empty (nlk:json-value first-item :string "session_id")) "includes session_id")))))

(deftest honcho-cell-context-tool-uses-summary-true-and-formats-block ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil))
      (let ((ctx-json
              (nlk:encode-json-object
               (nlk:json-object
                "peer_card" #("Builds Nodecode cells")
                "summary" (nlk:json-object "content" "Working on Honcho v3 integration.")
                "peer_representation" (format nil
                                              "**Pattern** [low]: Ignored noise~%~%**Pattern** [high]: Values zero-lag recall~%Type: deductive")))))
        (honcho-route
         (list :get "/context" ctx-json)
         (list :post "/v3/workspaces" "{\"id\":\"nodecode\"}"))
        (let ((out (honcho-tool "honcho_context" (nlk:json-object "query" "recall strategy"))))
          (is-carrying (text out)
            ("<honcho-memory peer=\"operator\">" "wraps formatted memory block")
            ("[Profile: operator]" "includes peer card")
            ("Builds Nodecode cells" "includes card text")
            ("[Session so far]" "includes session summary")
            ("Working on Honcho v3 integration." "includes summary content")
            ("Values zero-lag recall" "keeps high-confidence pattern"))
          (is (null (search "Ignored noise" out)) "filters out [low] pattern")
          (is (null (search "Type: deductive" out)) "strips Type provenance"))
        (let* ((ctx-req (find-if (lambda (r) (eq :get (first r))) (honcho-asked)))
               (url (second ctx-req)))
          (is (search "/context?" url) "hits session context endpoint")
          (is (search "summary=true" url) "uses summary=true alias")
          (is (null (search "include_summary" url)) "never sends include_summary")
          (is (null (search "limit_to_session" url)) "never sends limit_to_session")
          (is (search "peer_target=operator" url) "sends peer_target")
          (is (null (search "peer_perspective" url)) "omits peer_perspective in unified mode")
          (is (search "search_query=recall" url) "forwards associative search_query"))))))

(deftest honcho-cell-retries-transient-statuses-and-batches-messages ()
  (with-honcho-sync
    (let ((cfg (nodecode-honcho::make-honcho-config :base-url "https://honcho.test" :api-key "k-test")))
      ;; Retry on 503 then 200
      (let ((calls 0))
        (honcho-route
         (list :get "/v3/workspaces/ws1/queue/status"
               (lambda (method url args)
                 (declare (ignore method url args))
                 (incf calls)
                 (if (= calls 1)
                     (values "{\"detail\":\"overloaded\"}" 503)
                     (values "{\"pending_work_units\":0}" 200)))))
        (let ((res (nodecode-honcho::api-queue-status cfg "ws1")))
          (is (= 2 calls) "retried once on HTTP 503")
          (is (= 0 (gethash "pending_work_units" res)) "decoded retry response")))
      ;; Retry on 429 then 200
      (honcho-clear-requests)
      (let ((calls 0))
        (honcho-route
         (list :get "/v3/workspaces/ws1/queue/status"
               (lambda (method url args)
                 (declare (ignore method url args))
                 (incf calls)
                 (if (= calls 1)
                     (values "{\"detail\":\"rate limited\"}" 429)
                     (values "{\"pending_work_units\":3}" 200)))))
        (let ((res (nodecode-honcho::api-queue-status cfg "ws1")))
          (is (= 2 calls) "retried once on HTTP 429")
          (is (= 3 (gethash "pending_work_units" res)) "decoded 429 retry response")))
      ;; Batch upload >50 messages (120 => 50 + 50 + 20)
      (honcho-clear-requests)
      (honcho-route
       (list :post "/v3/workspaces/ws1/sessions/s1/messages"
             (lambda (method url args)
               (declare (ignore method url))
               (let* ((body (nlk:decode-json (getf args :content)))
                      (count (length (nlk:json-value body :array "messages"))))
                 (values (format nil "[{\"batch\":~d}]" count) 201)))))
      (let* ((msgs (loop for i from 1 to 120
                         collect (nlk:json-object "content" (format nil "msg-~d" i) "peer_id" "operator")))
             (created (nodecode-honcho::api-add-messages cfg "ws1" "s1" msgs))
             (sizes (mapcar (lambda (r)
                              (length (nlk:json-value (honcho-request-body r) :array "messages")))
                            (honcho-asked))))
        (is (= 3 (length (honcho-asked))) "120 messages split into 3 POST calls")
        (is (equal '(50 50 20) sizes) "chunks of 50, 50, and 20")
        (is (= 3 (length created)) "collects responses across all batches")))))

;;; --- 5. cache-safe :round recall, rooms, :frame capture, breaker, /honcho ---

(deftest honcho-cell-round-injects-only-at-round-zero-and-respects-modes ()
  (with-honcho-sync
    (let ((injected '())
          (ctx-json "{\"peer_card\":[\"Prefers tests\"],\"summary\":{\"content\":\"Round test\"}}"))
      (with-stubbed-fdefinition (nlk:record-turn-context-prompt (turn &key text &allow-other-keys)
                                 (push (cons turn text) injected))
        ;; per-turn: injects at round 0, skips round 1
        (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test"
                                       "injection_mode" "per-turn" "use_shared_config" nil))
          (honcho-route
           (list :get "/context" ctx-json)
           (list :post "/v3/workspaces" "{\"id\":\"nodecode\"}"))
          (honcho-round (list :session-id "s-round" :turn "t-1" :round 0))
          (is (= 1 (length injected)) "round 0 injects once")
          (is (search "<honcho-memory peer=\"operator\">" (cdr (first injected))) "injects formatted memory block")
          (let ((before-r1 (length (honcho-asked))))
            (honcho-round (list :session-id "s-round" :turn "t-1" :round 1))
            (is (= 1 (length injected)) "round 1 does not inject again")
            (is (= before-r1 (length (honcho-asked))) "round 1 makes zero HTTP requests")))
        ;; tools-only: skips :round completely
        (setf injected '())
        (honcho-clear-requests)
        (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test"
                                       "injection_mode" "tools-only" "use_shared_config" nil))
          (honcho-round (list :session-id "s-tools" :turn "t-1" :round 0))
          (is (null injected) "tools-only injects nothing")
          (is (null (honcho-asked)) "tools-only makes zero HTTP requests"))
        ;; session-start: injects once per session
        (setf injected '())
        (honcho-clear-requests)
        (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test"
                                       "injection_mode" "session-start" "use_shared_config" nil))
          (honcho-route
           (list :get "/context" ctx-json)
           (list :post "/v3/workspaces" "{\"id\":\"nodecode\"}"))
          (honcho-round (list :session-id "s-once" :turn "t-1" :round 0))
          (is (= 1 (length injected)) "session-start injects on first turn")
          (let ((after-first (length (honcho-asked))))
            (honcho-round (list :session-id "s-once" :turn "t-2" :round 0))
            (is (= 1 (length injected)) "session-start skips second turn")
            (is (= after-first (length (honcho-asked))) "session-start makes no second HTTP fetch")))))))

(deftest honcho-cell-per-turn-search-query-and-async-dialectic-cadence ()
  (with-honcho-sync
    (let ((injected '())
          (inputs (list (cons "t-1" "prefer Emacs bindings")
                        (cons "t-2" "deploy to Frankfurt")
                        (cons "t-3" "check status"))))
      (with-stubbed-fdefinition (nlk:record-turn-context-prompt (turn &key text &allow-other-keys)
                                 (push (cons turn text) injected))
        (with-stubbed-fdefinition (nodecode-honcho::read-turn-input (turn-id)
                                   (cdr (assoc turn-id inputs :test #'equal)))
          (with-cell-stop ((honcho-start "api_key" "k-test"
                                         "base_url" "https://honcho.test"
                                         "injection_mode" "per-turn"
                                         "ttl_seconds" 0
                                         "dialectic_cadence" 2
                                         "use_shared_config" nil))
            (honcho-route
             (list :get "/context" "{\"peer_card\":[\"Lisp dev\"]}")
             (list :post "/chat" "{\"content\":\"Operator builds EU-hosted Lisp tools.\"}")
             (list :post "/v3/workspaces" "{\"id\":\"nodecode\"}"))
            ;; Turn 1: sends search_query, does not queue dialectic yet
            (honcho-round (list :session-id "s-dial" :turn "t-1" :turn-id "t-1" :round 0))
            (let ((ctx-1 (find-if (lambda (r) (eq :get (first r))) (honcho-asked))))
              (is (search "search_query=prefer" (second ctx-1)) "turn 1 sends turn input as search_query")
              (is (null nodecode-honcho::*dialectic-queue*) "dialectic not queued before cadence"))
            ;; Turn 2: cadence hit -> queues async dialectic
            (honcho-clear-requests)
            (honcho-round (list :session-id "s-dial" :turn "t-2" :turn-id "t-2" :round 0))
            (let ((ctx-2 (find-if (lambda (r) (eq :get (first r))) (honcho-asked))))
              (is (search "search_query=deploy" (second ctx-2)) "turn 2 sends updated search_query")
              (is (= 1 (length nodecode-honcho::*dialectic-queue*)) "turn 2 queues async dialectic"))
            ;; Worker runs dialectic and caches it for turn 3
            (honcho-clear-requests)
            (nodecode-honcho::worker-step)
            (is (= 1 (length (honcho-asked))) "worker-step issues one dialectic chat request")
            (is (search "/peers/operator/chat" (second (first (honcho-asked)))) "worker calls peer chat endpoint")
            (is (null nodecode-honcho::*dialectic-queue*) "dialectic queue drained")
            ;; Turn 3: injected block now carries cached dialectic summary
            (honcho-round (list :session-id "s-dial" :turn "t-3" :turn-id "t-3" :round 0))
            (let ((latest (cdr (first injected))))
              (is (search "[What Honcho concludes about operator]" latest) "turn 3 includes cached dialectic section")
              (is (search "EU-hosted Lisp tools" latest) "turn 3 injects dialectic text"))))))))

(deftest honcho-cell-round-fails-open-on-errors ()
  (with-honcho-sync
    (let ((warnings '())
          (injected '()))
      (with-stubbed-fdefinition (nlk:record-turn-context-prompt (turn &key text &allow-other-keys)
                                 (push (cons turn text) injected))
        (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil))
          (honcho-answer "{\"detail\":\"service down\"}" 500)
          (handler-bind ((warning (lambda (w)
                                    (push (princ-to-string w) warnings)
                                    (muffle-warning w))))
            (is (eq t (honcho-round (list :session-id "s-err" :turn "t-1" :round 0))) "HTTP 500 fails open cleanly"))
          (is (null injected) "nothing injected on failure")
          (is (= 1 (length warnings)) "logged warning on HTTP 500")
          (is (= 1 nodecode-honcho::*breaker-failures*) "recorded failure count")
          ;; Transport error also fails open
          (setf *honcho-answer-fn* (lambda (m u a) (declare (ignore m u a)) (error "socket reset")))
          (handler-bind ((warning (lambda (w)
                                    (push (princ-to-string w) warnings)
                                    (muffle-warning w))))
            (is (eq t (honcho-round (list :session-id "s-err" :turn "t-2" :round 0))) "transport error fails open"))
          (is (= 2 (length warnings)) "logged warning on transport error"))))))

(deftest honcho-cell-multi-peer-room-auto-directional-mode ()
  (with-honcho-sync
    (let ((injected '()))
      (with-stubbed-fdefinition (nlk:record-turn-context-prompt (turn &key text &allow-other-keys)
                                 (push (cons turn text) injected))
        (with-stubbed-fdefinition (nodecode-honcho::session-info (sid)
                                   (and sid (values nil "channel")))
          (with-stubbed-fdefinition (nodecode-honcho::read-turn-input (tid)
                                     (and tid "peasantry1833 (operator) [m123 u456 Sun]: keep replies crisp"))
            (with-cell-stop ((honcho-start "api_key" "k-test"
                                           "base_url" "https://honcho.test"
                                           "observation_mode" "auto"
                                           "use_shared_config" nil))
              (honcho-route
               (list :get "/context" "{\"peer_card\":[\"Prefers crisp replies\"]}")
               (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
              (honcho-round (list :session-id "discord-room-1" :turn "t-1" :turn-id "t-1" :round 0))
              (let* ((sess-req (find-if (lambda (r) (search "/sessions" (second r))) (honcho-asked)))
                     (sess-body (honcho-request-body sess-req))
                     (peers (nlk:json-value sess-body :object "peers"))
                     (user-cfg (gethash "peasantry1833" peers))
                     (ai-cfg (gethash "nodecode" peers))
                     (ctx-req (find-if (lambda (r) (eq :get (first r))) (honcho-asked))))
                (is (not (null user-cfg)) "directional session registers room speaker peer")
                (is (eq t (gethash "observe_me" user-cfg)) "speaker observe_me is true")
                (is (eq nil (gethash "observe_others" user-cfg)) "speaker observe_others is false")
                (is (eq nil (gethash "observe_me" ai-cfg)) "ai observe_me is false")
                (is (eq t (gethash "observe_others" ai-cfg)) "ai observe_others is true in directional mode")
                (is (search "peer_target=peasantry1833" (second ctx-req)) "room context targets speaker")
                (is (search "peer_perspective=nodecode" (second ctx-req)) "room context sets ai peer_perspective")
                (is (search "search_query=keep" (second ctx-req)) "room search_query strips speaker prefix"))
              ;; Capture in room attributes message to parsed speaker without header prefix
              (honcho-clear-requests)
              (cell-publish "nodecode-honcho"
                            (cell-frame-op "turn.input_committed" :session "discord-room-1" :turn "t-2"
                                           :payload (nlk:json-object "message"
                                                                     "peasantry1833 (operator) [m9 u4 Sun]: ship the cell")))
              (cell-publish "nodecode-honcho"
                            (cell-frame-op "turn.assistant_message_completed" :session "discord-room-1" :turn "t-2"
                                           :payload (nlk:json-object "message" "On it.")))
              (cell-publish "nodecode-honcho"
                            (cell-frame-op "turn.completed" :session "discord-room-1" :turn "t-2"))
              (nodecode-honcho::worker-step)
              (let* ((msg-req (find-if (lambda (r) (search "/messages" (second r))) (honcho-asked)))
                     (msgs (nlk:json-value (honcho-request-body msg-req) :array "messages")))
                (is (= 2 (length msgs)) "uploaded speaker and assistant messages")
                (is (equal "peasantry1833" (nlk:json-value (aref msgs 0) :string "peer_id")) "user message attributed to speaker")
                (is (equal "ship the cell" (nlk:json-value (aref msgs 0) :string "content")) "speaker prefix stripped before upload")
                (is (equal "nodecode" (nlk:json-value (aref msgs 1) :string "peer_id")) "assistant message attributed to ai peer")))))))))

(deftest honcho-cell-frame-capture-redacts-uploads-dedups-and-drops-aborted ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test"
                                   "base_url" "https://honcho.test"
                                   "session_strategy" "per-session"
                                   "use_shared_config" nil))
      (honcho-route
       (list :post "/messages" "[{\"id\":\"m1\"},{\"id\":\"m2\"}]")
       (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
      ;; Normal turn with secrets and injected memory block
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-cap" :turn "t-1"
                                   :payload (nlk:json-object
                                             "message"
                                             (format nil "<honcho-memory peer=\"operator\">old</honcho-memory>~%My key is sk-secret1234567890abcdef and I live in Utrecht."))))
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.assistant_message_completed" :session "s-cap" :turn "t-1"
                                   :payload (nlk:json-object
                                             "message"
                                             "Saved. Header Authorization: Bearer tok_secret_999 noted.")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.completed" :session "s-cap" :turn "t-1"))
      (is (null (honcho-asked)) "observe-frame does zero network I/O on publish thread")
      (nodecode-honcho::worker-step)
      ;; Verify session creation explicit JSON booleans (unified mode)
      (let* ((sess-req (find-if (lambda (r) (search "/sessions" (second r))) (honcho-asked)))
             (sess-raw (honcho-request-raw-body sess-req))
             (sess-body (honcho-request-body sess-req))
             (peers (nlk:json-value sess-body :object "peers"))
             (user-cfg (gethash "operator" peers))
             (ai-cfg (gethash "nodecode" peers)))
        (is (search "\"observe_me\":true" sess-raw) "session payload encodes true boolean")
        (is (search "\"observe_others\":false" sess-raw) "session payload encodes false boolean")
        (is (eq t (gethash "observe_me" user-cfg)) "unified user observe_me is true")
        (is (eq nil (gethash "observe_others" user-cfg)) "unified user observe_others is false")
        (is (eq nil (gethash "observe_me" ai-cfg)) "unified ai observe_me is false")
        (is (eq nil (gethash "observe_others" ai-cfg)) "unified ai observe_others is false"))
      ;; Verify uploaded messages redacted and stripped
      (let* ((msg-req (find-if (lambda (r) (search "/messages" (second r))) (honcho-asked)))
             (msgs (nlk:json-value (honcho-request-body msg-req) :array "messages"))
             (u-text (nlk:json-value (aref msgs 0) :string "content"))
             (a-text (nlk:json-value (aref msgs 1) :string "content")))
        (is (equal "https://honcho.test/v3/workspaces/nodecode/sessions/s-cap/messages" (second msg-req)) "posts to session messages endpoint")
        (is (null (search "sk-secret1234567890abcdef" u-text)) "redacts user secret")
        (is (null (search "<honcho-memory" u-text)) "strips injected memory block")
        (is (search "Utrecht" u-text) "retains user content")
        (is (null (search "tok_secret_999" a-text)) "redacts assistant Bearer token"))
      ;; Duplicate turn.completed for t-1 is deduplicated
      (honcho-clear-requests)
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-cap" :turn "t-1"
                                   :payload (nlk:json-object "message" "duplicate")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.completed" :session "s-cap" :turn "t-1"))
      (nodecode-honcho::worker-step)
      (is (null (honcho-asked)) "deduplicates already-uploaded turn id")
      ;; Failed, cancelled, and noise turns are dropped cleanly
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-cap" :turn "t-fail"
                                   :payload (nlk:json-object "message" "failed turn")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.failed" :session "s-cap" :turn "t-fail"))
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-cap" :turn "t-cancel"
                                   :payload (nlk:json-object "message" "cancelled turn")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.cancelled" :session "s-cap" :turn "t-cancel"))
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-cap" :turn "t-noise"
                                   :payload (nlk:json-object "message" "<system-reminder>ping</system-reminder>")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.completed" :session "s-cap" :turn "t-noise"))
      (nodecode-honcho::worker-step)
      (is (null (honcho-asked)) "drops failed, cancelled, and noise-only turns"))))

(deftest honcho-cell-capture-skips-a-turn-a-cron-or-a-goal-admitted ()
  ;; A cron's answer comes back as the next request of the lane that scheduled
  ;; it, and a goal's next try the same way: turns of source `cron' and `goal'
  ;; on a `channel' session. Their input is the agent's own text, never a
  ;; speaker's, so capture must not file it under the room's person peer.
  (with-honcho-sync
    (with-session-store ("discord-lane-cron")
      (flet ((admitted (source input)
               (let* ((command (nlk::make-durable-id "command"))
                      (turn (nlk:admit-turn "discord-lane-cron" command input
                                            :invocation (nlk:default-invocation
                                                         "turn.start" command :source source))))
                 (nlk:complete-turn turn nil)
                 (nlk:durable-turn-turn-id turn)))
             (captured (turn input)
               (cell-publish "nodecode-honcho"
                             (cell-frame-op "turn.input_committed" :session "discord-lane-cron" :turn turn
                                            :payload (nlk:json-object "message" input)))
               (cell-publish "nodecode-honcho"
                             (cell-frame-op "turn.assistant_message_completed" :session "discord-lane-cron" :turn turn
                                            :payload (nlk:json-object "message" "Noted.")))
               (cell-publish "nodecode-honcho"
                             (cell-frame-op "turn.completed" :session "discord-lane-cron" :turn turn))))
        (let* ((spoken "peasantry1833 (operator) [m9 u4 Sun]: ship the cell")
               (fired "[cron \"rollout-check\" fired 2026-11-30 22:31, schedule once, in 25m; its session is cron-rollout-check]: Honcho rollout: 4 of the 9 Discord bots are saving to memory so far.")
               (goal "[goal] Keep going until the check passes: the release builds.")
               (spoken-turn (admitted "channel" spoken))
               (fired-turn (admitted "cron" fired))
               (goal-turn (admitted "goal" goal)))
          (with-cell-stop ((honcho-start "api_key" "k-test"
                                         "base_url" "https://honcho.test"
                                         "use_shared_config" nil))
            (honcho-route
             (list :post "/messages" "[{\"id\":\"m1\"},{\"id\":\"m2\"}]")
             (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
            (captured spoken-turn spoken)
            (captured fired-turn fired)
            (captured goal-turn goal)
            (nodecode-honcho::worker-step)
            (let* ((posts (remove-if-not (lambda (r) (search "/messages" (second r))) (honcho-asked)))
                   (messages (loop for post in posts
                                   append (coerce (nlk:json-value (honcho-request-body post) :array "messages")
                                                  'list)))
                   (texts (mapcar (lambda (m) (nlk:json-value m :string "content")) messages)))
              (is (= 1 (length posts)) "only the speaker's turn is uploaded")
              (is (member "ship the cell" texts :test #'equal) "the speaker's words are captured")
              (let ((peer (nlk:json-value (first messages) :string "peer_id"))
                    (cron-filed (find-if (lambda (text) (search "Honcho rollout" text)) texts))
                    (goal-filed (find-if (lambda (text) (search "Keep going" text)) texts)))
                (is (equal "peasantry1833" peer) "under the speaker's peer")
                (is (null cron-filed) "a cron's answer is never filed as a person's words")
                (is (null goal-filed) "nor is a goal's prompt")))))))))

(deftest honcho-cell-circuit-breaker-opens-after-five-failures ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test" "base_url" "https://honcho.test" "use_shared_config" nil))
      (honcho-answer "{\"detail\":\"outage\"}" 500)
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-brk" :turn "t-1"
                                   :payload (nlk:json-object "message" "remember me")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.completed" :session "s-brk" :turn "t-1"))
      (handler-bind ((warning #'muffle-warning))
        (loop repeat 5 do (nodecode-honcho::worker-step)))
      (is (nodecode-honcho::breaker-open-p) "breaker opens after 5 consecutive failures")
      (honcho-clear-requests)
      (honcho-round (list :session-id "s-brk" :turn "t-2" :round 0))
      (nodecode-honcho::worker-step)
      (is (null (honcho-asked)) "automatic recall and worker skip calls while breaker is open")
      ;; Explicit /honcho flush forces delivery and resets breaker on success
      (honcho-route
       (list :post "/messages" "[{\"id\":\"m1\"}]")
       (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
      (let ((flushed (cell-entry "nodecode-honcho" "honcho" "flush" "s-brk")))
        (is (search "flushed 1 turn (0 remaining)" flushed) "forced flush delivers pending turn")
        (is (not (nodecode-honcho::breaker-open-p)) "successful forced flush resets circuit breaker")))))

(deftest honcho-cell-slash-command-subcommands ()
  (with-honcho-sync
    (with-cell-stop ((honcho-start "api_key" "k-test"
                                   "base_url" "https://honcho.test"
                                   "session_strategy" "per-session"
                                   "use_shared_config" nil))
      ;; status -> GET /health (no /v3, no Authorization) + GET /queue/status
      (honcho-route
       (list :get "/health" "{\"status\":\"ok\"}")
       (list :get "/v3/workspaces/nodecode/queue/status"
             "{\"pending_work_units\":2,\"in_progress_work_units\":1,\"completed_work_units\":9}"))
      (let ((status (cell-entry "nodecode-honcho" "honcho" "status" "s-cmd")))
        (is-carrying (text status)
          ("Honcho: https://honcho.test (ok)" "reports server and health")
          ("pending=2 active=1 done=9" "reports queue status")))
      (let* ((health-req (first (honcho-asked)))
             (queue-req (second (honcho-asked))))
        (is (equal "https://honcho.test/health" (second health-req)) "probes root /health without /v3")
        (is (null (honcho-request-header health-req "authorization")) "/health omits Authorization header")
        (is (search "/v3/workspaces/nodecode/queue/status" (second queue-req)) "probes workspace queue status"))
      ;; card
      (honcho-clear-requests)
      (honcho-route
       (list :get "/card" "{\"peer_card\":[\"Writes Common Lisp\",\"Runs EU infra\"]}")
       (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
      (let ((card (cell-entry "nodecode-honcho" "honcho" "card" "s-cmd")))
        (is (search "Writes Common Lisp" card) "card renders first item")
        (is (search "Runs EU infra" card) "card renders second item"))
      ;; search
      (honcho-clear-requests)
      (honcho-route
       (list :post "/v3/workspaces/nodecode/search" "[{\"content\":\"found msg\",\"peer_id\":\"operator\"}]")
       (list :post "/v3/workspaces/nodecode/conclusions/query" "[]"))
      (is (search "found msg" (cell-entry "nodecode-honcho" "honcho" "search lisp" "s-cmd")) "search subcommand works")
      ;; ask
      (honcho-clear-requests)
      (honcho-route
       (list :post "/chat" "{\"content\":\"Prefers SBCL.\"}")
       (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
      (is (search "Prefers SBCL." (cell-entry "nodecode-honcho" "honcho" "ask which lisp?" "s-cmd")) "ask subcommand works")
      ;; remember
      (honcho-clear-requests)
      (honcho-route
       (list :post "/conclusions" "[{\"id\":\"c1\"}]")
       (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
      (is (search "Remembered for operator" (cell-entry "nodecode-honcho" "honcho" "remember likes tea" "s-cmd")) "remember subcommand works")
      ;; pause & resume
      (honcho-clear-requests)
      (is (search "paused for session s-cmd" (cell-entry "nodecode-honcho" "honcho" "pause" "s-cmd")) "pause subcommand pauses session")
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-cmd" :turn "t-paused"
                                   :payload (nlk:json-object "message" "do not capture")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.completed" :session "s-cmd" :turn "t-paused"))
      (nodecode-honcho::worker-step)
      (is (null (honcho-asked)) "paused session skips capture")
      (is (search "resumed for session s-cmd" (cell-entry "nodecode-honcho" "honcho" "resume" "s-cmd")) "resume subcommand resumes session")
      ;; flush after resume
      (honcho-route
       (list :post "/messages" "[{\"id\":\"m9\"}]")
       (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
      (cell-publish "nodecode-honcho"
                    (cell-frame-op "turn.input_committed" :session "s-cmd" :turn "t-live"
                                   :payload (nlk:json-object "message" "capture after resume")))
      (cell-publish "nodecode-honcho" (cell-frame-op "turn.completed" :session "s-cmd" :turn "t-live"))
      (is (search "flushed 1 turn (0 remaining)" (cell-entry "nodecode-honcho" "honcho" "flush" "s-cmd")) "flush subcommand uploads pending turn"))))

(deftest honcho-cell-round-redacts-secrets-in-search-query ()
  (with-honcho-sync
    (let ((injected '()))
      (with-stubbed-fdefinition (nlk:record-turn-context-prompt (turn &key text &allow-other-keys)
                                 (push (cons turn text) injected))
        (with-stubbed-fdefinition (nodecode-honcho::read-turn-input (turn-id)
                                   (and turn-id "debug with sk-round-secret-1234567890123456 please"))
          (with-cell-stop ((honcho-start "api_key" "hch_test" "base_url" "https://honcho.test"
                                         "injection_mode" "per-turn" "ttl_seconds" 0
                                         "use_shared_config" nil))
            (honcho-route
             (list :get "/context" "{\"peer_card\":[\"Uses Linux\"],\"peer_representation\":\"\"}")
             (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
            (nodecode-honcho::on-round (list :session-id "s-sec" :turn-id "t-sec" :turn "t-sec" :round 0))
            (let ((ctx-req (find-if (lambda (r) (and (eq (first r) :get) (search "/context" (second r))))
                                    (honcho-asked))))
              (is ctx-req "context endpoint was called on round 0")
              (is (null (search "sk-round-secret-1234567890123456" (second ctx-req))) "raw secret never sent in search_query URL")
              (is (search "debug" (second ctx-req)) "non-secret query terms preserved")
              (is (= 1 (length injected)) "memory block injected cleanly"))))))))

(deftest honcho-cell-cached-dialectic-renders-before-ttl-expires ()
  (with-honcho-sync
    (let ((injected '()))
      (with-stubbed-fdefinition (nlk:record-turn-context-prompt (turn &key text &allow-other-keys)
                                 (push (cons turn text) injected))
        (with-stubbed-fdefinition (nodecode-honcho::read-turn-input (turn-id)
                                   (and turn-id "status check"))
          (with-cell-stop ((honcho-start "api_key" "hch_test" "base_url" "https://honcho.test"
                                         "injection_mode" "per-turn" "ttl_seconds" 300
                                         "dialectic_cadence" 1 "use_shared_config" nil))
            (honcho-route
             (list :get "/context" "{\"peer_card\":[\"Prefers Common Lisp\"],\"summary\":{\"content\":\"Working on Honcho.\"}}")
             (list :get "/card" "{\"peer_card\":[\"Prefers Common Lisp\",\"Strict ZDR\"]}")
             (list :post "/chat" "{\"content\":\"Concise engineer who prefers Common Lisp and strict ZDR.\"}")
             (list :post "/v3/workspaces" "{\"id\":\"ok\"}"))
            (nodecode-honcho::on-round (list :session-id "s-ttl" :turn-id "t1" :turn "t1" :round 0))
            (nodecode-honcho::worker-step)
            (honcho-clear-requests)
            (nodecode-honcho::on-round (list :session-id "s-ttl" :turn-id "t2" :turn "t2" :round 0))
            (is (null (honcho-asked)) "turn 2 made zero HTTP calls while TTL still valid")
            (is (= 2 (length injected)) "both turns injected memory")
            (is (search "Concise engineer who prefers Common Lisp" (cdr (first injected))) "turn 2 received freshly cached dialectic before TTL expiry")
            (let ((card (nodecode-honcho:honcho-card :session-id "s-ttl")))
              (is (search (format nil "Peer card (operator):~%- Prefers Common Lisp") card) "peer card formats with newline before first bullet"))))))))
