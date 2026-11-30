;;;; cell.lisp --- Honcho v3 peer memory cell: cache-safe :round recall,
;;;; non-blocking :frame capture, four tools, and /honcho.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Talks directly to Honcho's v3 REST API over Nodecode's built-in HTTP and
;;;; JSON stack (zero Python/Node runtime required). Supports both Honcho Cloud
;;;; (https://api.honcho.dev) and self-hosted local/EU stacks (http://localhost:8000),
;;;; with optional ~/.honcho/config.json interop across coding agents.

(in-package #:nodecode-honcho)

;;; --- bounds & defaults --------------------------------------------------------

(defparameter +max-pending-turns+ 50
  "Maximum finished turns retained in the retry buffer when Honcho is unreachable.")

(defparameter +max-pending-bytes+ (* 256 1024)
  "Maximum total character bytes retained in the retry buffer.")

(defparameter +max-uploaded-turns+ 2000
  "Maximum turn ids remembered for in-process upload deduplication.")

(defparameter +breaker-threshold+ 5
  "Consecutive remote failures before opening the circuit breaker.")

(defparameter +breaker-cooldown+ 120
  "Seconds the circuit breaker stays open before retrying.")

(defparameter +default-capture-sources+
  '("gateway" "in_process" "channel" "cli" "desktop")
  "Session source kinds eligible for recall and capture when capture_sources is empty.")

(defparameter +excluded-capture-sources+
  '("experience" "reflection" "wake" "cron" "goal")
  "Internal session source kinds excluded by default to avoid noisy feedback loops.")

(defparameter +primer+
  "Honcho keeps reasoning-first peer memory across sessions, projects, and rooms.
Finished turns are redacted and uploaded in the background; Honcho derives peer cards,
representations, and conclusions asynchronously. (help :honcho) is this page.
  honcho_search {query, peer?, limit?}       search raw messages and derived conclusions
  honcho_chat {query, peer?, reasoning?}     ask Honcho a dialectic judgment question
  honcho_remember {content, peer?}           save a durable fact or preference explicitly
  honcho_context {peer?, query?}             fetch peer card, session summary, and context
Automatic recall injects bounded <honcho-memory> context at the turn tail on round 0
(preserving the static prompt prefix cache) when injection_mode is session-start or
per-turn. Use /honcho for status, search, ask, remember, card, pause, resume, or flush."
  "What (help :honcho) answers while the cell runs.")

;;; --- cell state (guarded by WITH-HONCHO-LOCK) ---------------------------------

(defvar *config* nil
  "Validated HONCHO-CONFIG cached on start so :frame hooks do zero disk I/O.")

(defvar *worker* nil
  "Background worker (NLK:WORKER-START) for turn capture and async dialectic, or NIL.")

(defvar *workers* t
  "When NIL (in tests), START-CELL does not spawn the background thread; call WORKER-STEP.")

(defvar *turns* (make-hash-table :test #'equal)
  "In-flight turns keyed by (SESSION . TURN) -> (:session :turn :user :assistant).")

(defvar *pending* '()
  "Queued finished turns awaiting upload, oldest first.")

(defvar *dialectic-queue* '()
  "Queued background dialectic refresh jobs.")

(defvar *dialectic-cache* (make-hash-table :test #'equal)
  "Cached dialectic answers keyed by (SESSION . PEER) -> (:text :at).")

(defvar *context-cache* (make-hash-table :test #'equal)
  "Cached recall metadata keyed by (SESSION . PEER) -> (:at :block :injected).")

(defvar *ensured* (make-hash-table :test #'equal)
  "Ensured workspace/session/peer keys so bootstrap calls happen once per entity.")

(defvar *session-turns* (make-hash-table :test #'equal)
  "Count of recall rounds per session, used to schedule periodic dialectic refreshes.")

(defvar *uploaded-turns* (make-hash-table :test #'equal)
  "Turn ids already uploaded in this run, preventing duplicate uploads.")

(defvar *paused-sessions* (make-hash-table :test #'equal)
  "Session ids with capture and automatic recall paused via /honcho pause.")

(defvar *global-paused* nil
  "When T, capture and automatic recall are paused across all sessions.")

(defvar *breaker-failures* 0
  "Consecutive remote failures since the last clean request.")

(defvar *breaker-until* 0
  "Universal time until which automatic background calls skip while breaker is open.")

(defvar *stats* (list :injected 0 :captured 0 :uploaded 0 :dialectic 0 :errors 0)
  "Runtime counters for /honcho status.")

(defun reset-state ()
  "Clear every live table and counter; called at start and stop."
  (with-honcho-lock
    (setf *turns* (make-hash-table :test #'equal)
          *pending* '()
          *dialectic-queue* '()
          *dialectic-cache* (make-hash-table :test #'equal)
          *context-cache* (make-hash-table :test #'equal)
          *ensured* (make-hash-table :test #'equal)
          *session-turns* (make-hash-table :test #'equal)
          *uploaded-turns* (make-hash-table :test #'equal)
          *paused-sessions* (make-hash-table :test #'equal)
          *global-paused* nil
          *breaker-failures* 0
          *breaker-until* 0
          *stats* (list :injected 0 :captured 0 :uploaded 0 :dialectic 0 :errors 0))))

(defun stat-inc (key &optional (delta 1))
  "Increment counter KEY in *STATS* by DELTA under the lock."
  (with-honcho-lock
    (incf (getf *stats* key 0) delta)))

(defun current-config ()
  "The active validated HONCHO-CONFIG, ensuring the cell is running."
  (running-settings)
  (or *config*
      (setf *config* (effective-config))))

(defun breaker-open-p ()
  "True while the circuit breaker is cooling down."
  (with-honcho-lock
    (> *breaker-until* (get-universal-time))))

(defun record-success ()
  "Reset failure streak after a clean Honcho call."
  (with-honcho-lock
    (setf *breaker-failures* 0
          *breaker-until* 0)))

(defun record-failure ()
  "Record a failed Honcho call and trip the circuit breaker past threshold."
  (with-honcho-lock
    (incf (getf *stats* :errors 0))
    (incf *breaker-failures*)
    (when (>= *breaker-failures* +breaker-threshold+)
      (setf *breaker-until* (+ (get-universal-time) +breaker-cooldown+)))))

(defun session-paused-p (session-id)
  "True when capture and recall are paused globally or for SESSION-ID."
  (with-honcho-lock
    (or *global-paused*
        (and session-id (gethash session-id *paused-sessions*)))))

(defun safe-current-session-id ()
  "Best-effort current Nodecode session id without creating a session, or NIL."
  (or (and (boundp 'nle::*session*)
           nle::*session*
           (ignore-errors (nle:session-id nle::*session*)))
      (and (boundp 'nlk::*scribe-session-id*)
           (stringp nlk::*scribe-session-id*)
           nlk::*scribe-session-id*)))

;;; --- session, peer & observation resolution -----------------------------------

(defun session-info (session-id)
  "Read durable session metadata and source kind for SESSION-ID when the store is open.
=> (values DURABLE-SESSION SOURCE-KIND)."
  (if (and (stringp session-id) (nlk:store-open-p))
      (values (ignore-errors (nlk:find-session session-id))
              (ignore-errors (nlk:session-source-kind session-id)))
      (values nil nil)))

(defun source-allowed-p (cfg session-id &optional cached-source)
  "True when SESSION-ID belongs to an eligible source kind (skipping internal loops)."
  (multiple-value-bind (session kind)
      (if cached-source
          (values nil cached-source)
          (session-info session-id))
    (let* ((configured (honcho-config-capture-sources cfg))
           (source (and (stringp kind) (string-downcase (nlk:trimmed kind)))))
      (cond
        (configured
         (or (null source)
             (member source configured :test #'string-equal)))
        ((and source (member source +excluded-capture-sources+ :test #'string=))
         nil)
        ((and session
              (ignore-errors (nlk:durable-session-anchor-turn-id session))
              (stringp session-id)
              (or (search "experience" session-id :test #'char-equal)
                  (search "reflect" session-id :test #'char-equal)
                  (search "cron-" session-id :test #'char-equal)))
         nil)
        (t t)))))

(defun turn-source-kind (turn-id)
  "The invocation source kind of TURN-ID's own TURN.STARTED fact, downcased,
or NIL when the store is closed or holds no such turn."
  ;; What admitted this one turn, which need not be what began its session:
  ;; a cron's answer comes back as the next request of the lane that scheduled
  ;; it, a turn of source `cron' on a `channel' session, and a goal's next try
  ;; arrives the same way as `goal'.
  (when (and (stringp turn-id) (nlk:store-open-p))
    (ignore-errors
     (let* ((raw (nlk:events :turn-id turn-id :kind "turn.started"
                             :as :value :columns '("invocation_json")))
            (kind (and (stringp raw)
                       (nlk:json-value (nlk:decode-json raw) :string "source" "kind"))))
       (and (stringp kind) (string-downcase (nlk:trimmed kind)))))))

(defun turn-source-allowed-p (cfg turn-id)
  "True unless TURN-ID was admitted by an internal source kind
(+EXCLUDED-CAPTURE-SOURCES+) that CFG's capture_sources does not name."
  ;; Such a turn's input is the harness's or the agent's own text -- a cron's
  ;; answer, a goal's prompt -- and capture would file it as the speaker's
  ;; words, so Honcho would derive conclusions about a person from it.
  (let ((kind (turn-source-kind turn-id)))
    (or (null kind)
        (member kind (honcho-config-capture-sources cfg) :test #'string-equal)
        (not (member kind +excluded-capture-sources+ :test #'string=)))))

(defun cwd-basename (cwd)
  "Extract the final directory name from path string CWD, or NIL."
  (let ((trimmed (and (stringp cwd)
                      (string-right-trim "/\\" (nlk:trimmed cwd)))))
    (when (and trimmed (plusp (length trimmed)))
      (let ((slash (position-if (lambda (c) (or (char= c #\/) (char= c #\\)))
                                trimmed
                                :from-end t)))
        (if slash
            (let ((tail (subseq trimmed (1+ slash))))
              (if (plusp (length tail)) tail nil))
            trimmed)))))

(defun lookup-pinned-session (cfg cwd)
  "Return any pinned Honcho session name mapped to CWD in CFG's sessions-map."
  (let ((table (honcho-config-sessions-map cfg)))
    (when (and (hash-table-p table) (non-empty cwd))
      (or (non-empty (gethash cwd table))
          (non-empty (gethash (string-right-trim "/\\" cwd) table))))))

(defun resolve-honcho-session-id (cfg session-id cwd source-kind user-peer)
  "Compute the Honcho session identifier for SESSION-ID according to CFG."
  (let* ((pinned (lookup-pinned-session cfg cwd))
         (prefix (or (honcho-config-session-prefix cfg) ""))
         (strategy (honcho-config-session-strategy cfg))
         (channel-p (and (stringp source-kind) (string-equal source-kind "channel"))))
    (cond
      (pinned (sanitize-id pinned "default"))
      ((or channel-p (string= strategy "per-session"))
       (sanitize-id (concatenate 'string prefix (or (non-empty session-id) "default"))
                    "default"))
      (t
       (let* ((base (or (cwd-basename cwd) (non-empty session-id) "default"))
              (peer-part (if (honcho-config-session-peer-prefix cfg)
                             (concatenate 'string user-peer "-")
                             "")))
         (sanitize-id (concatenate 'string prefix peer-part base) "default"))))))

(defun resolve-target (cfg session-id &key user-text peer-override)
  "Resolve workspace, Honcho session, peers, observation mode, and cleaned text."
  (multiple-value-bind (session source-kind) (session-info session-id)
    (let* ((cwd (and session (ignore-errors (nlk:durable-session-cwd session))))
           (channel-p (and (stringp source-kind) (string-equal source-kind "channel")))
           (speaker nil)
           (clean-text user-text))
      (when (and channel-p (stringp user-text))
        (multiple-value-setq (speaker clean-text) (extract-room-speaker user-text)))
      (let* ((user-peer (sanitize-id (or (non-empty peer-override)
                                         (non-empty speaker)
                                         (honcho-config-peer-name cfg))
                                     +default-peer+))
             (ai-peer (sanitize-id (honcho-config-ai-peer cfg) +default-ai-peer+))
             (raw-mode (honcho-config-observation-mode cfg))
             (obs-mode (if (string= raw-mode "auto")
                           (if channel-p "directional" "unified")
                           raw-mode))
             (honcho-sid (resolve-honcho-session-id cfg session-id cwd source-kind user-peer)))
        (list :workspace (honcho-config-workspace cfg)
              :session honcho-sid
              :user-peer user-peer
              :ai-peer ai-peer
              :obs-mode obs-mode
              :source-kind source-kind
              :clean-text clean-text)))))

(defun active-peer-and-target (user-peer ai-peer obs-mode)
  "Return (values ACTIVE-PEER TARGET-OR-NIL) for dialectic chat and peer queries.
Unified: USER-PEER observes self. Directional: AI-PEER observes USER-PEER."
  (if (string= obs-mode "directional")
      (values ai-peer user-peer)
      (values user-peer nil)))

(defun peer-config-object (observe-me observe-others)
  "Build a Honcho session-peer observation config JSON object with explicit booleans."
  (nlk:json-object :when t "observe_me" (not (null observe-me))
                   :when t "observe_others" (not (null observe-others))))

(defun build-session-peers-spec (user-peer ai-peer obs-mode)
  "Build the peers map for session creation under OBS-MODE."
  (let ((table (make-hash-table :test #'equal)))
    (if (string= obs-mode "directional")
        (progn
          (setf (gethash user-peer table) (peer-config-object t nil))
          (unless (string= ai-peer user-peer)
            (setf (gethash ai-peer table) (peer-config-object nil t))))
        (progn
          (setf (gethash user-peer table) (peer-config-object t nil))
          (unless (string= ai-peer user-peer)
            (setf (gethash ai-peer table) (peer-config-object nil nil)))))
    table))

(defun ensure-honcho-session (cfg workspace honcho-session user-peer ai-peer obs-mode)
  "Idempotently ensure workspace, peers, and session exist on Honcho, cached in *ENSURED*."
  (let ((ws-key (list :ws workspace))
        (sess-key (list :sess workspace honcho-session))
        (user-key (list :peer workspace user-peer))
        (ai-key (list :peer workspace ai-peer))
        (member-key (list :member workspace honcho-session user-peer obs-mode)))
    (unless (with-honcho-lock (gethash ws-key *ensured*))
      (api-ensure-workspace cfg workspace)
      (with-honcho-lock (setf (gethash ws-key *ensured*) t)))
    (unless (with-honcho-lock (gethash user-key *ensured*))
      (api-ensure-peer cfg workspace user-peer :observe-me t)
      (with-honcho-lock (setf (gethash user-key *ensured*) t)))
    (unless (or (string= ai-peer user-peer)
                (with-honcho-lock (gethash ai-key *ensured*)))
      (api-ensure-peer cfg workspace ai-peer :observe-me nil)
      (with-honcho-lock (setf (gethash ai-key *ensured*) t)))
    (cond
      ((not (with-honcho-lock (gethash sess-key *ensured*)))
       (api-ensure-session cfg workspace honcho-session
                           :peers (build-session-peers-spec user-peer ai-peer obs-mode))
       (with-honcho-lock
         (setf (gethash sess-key *ensured*) t
               (gethash member-key *ensured*) t)))
      ((not (with-honcho-lock (gethash member-key *ensured*)))
       (let ((addition (make-hash-table :test #'equal)))
         (setf (gethash user-peer addition) (peer-config-object t nil))
         (api-add-session-peers cfg workspace honcho-session addition))
       (with-honcho-lock
         (setf (gethash member-key *ensured*) t))))))

;;; --- context response extraction ----------------------------------------------

(defun extract-summary-text (context-body)
  "Extract session summary text from a Honcho v3 SessionContext response."
  (let ((summary (and (hash-table-p context-body) (gethash "summary" context-body))))
    (cond
      ((non-empty summary) summary)
      ((hash-table-p summary)
       (or (non-empty (nlk:json-value summary :string "content"))
           (non-empty (nlk:json-value summary :string "long_summary"))
           (non-empty (nlk:json-value summary :string "short_summary"))))
      (t nil))))

(defun extract-peer-card-items (body)
  "Extract a list of non-empty strings from peer_card in BODY."
  (let ((raw (and (hash-table-p body) (gethash "peer_card" body))))
    (cond
      ((vectorp raw)
       (loop for item across raw
             for clean = (non-empty item)
             when clean collect clean))
      ((listp raw)
       (loop for item in raw
             for clean = (non-empty item)
             when clean collect clean))
      (t nil))))

(defun extract-representation-text (body)
  "Extract peer representation text from a SessionContext or Representation response."
  (and (hash-table-p body)
       (or (non-empty (nlk:json-value body :string "peer_representation"))
           (non-empty (nlk:json-value body :string "representation")))))

(defun fetch-memory-block (cfg target &key search-query cached-dialectic include-directives)
  "Fetch session context from Honcho and format a budgeted <honcho-memory> block.
Redacts secrets from SEARCH-QUERY before sending over GET query parameters.
=> (values BLOCK PARTS-PLIST)."
  (let* ((ws (getf target :workspace))
         (sid (getf target :session))
         (user-peer (getf target :user-peer))
         (ai-peer (getf target :ai-peer))
         (obs-mode (getf target :obs-mode))
         (perspective (when (string= obs-mode "directional") ai-peer))
         (safe-query (when (non-empty search-query)
                       (non-empty (redact-secrets (strip-injected-blocks search-query)
                                                  (honcho-config-noise-patterns cfg))))))
    (ensure-honcho-session cfg ws sid user-peer ai-peer obs-mode)
    (let* ((ctx (api-session-context cfg ws sid
                                     :summary t
                                     :tokens (honcho-config-context-tokens cfg)
                                     :peer-target user-peer
                                     :peer-perspective perspective
                                     :search-query safe-query
                                     :search-top-k (honcho-config-search-top-k cfg)
                                     :search-max-distance (honcho-config-search-max-distance cfg)
                                     :max-conclusions (honcho-config-max-conclusions cfg)))
           (card (extract-peer-card-items ctx))
           (summary (extract-summary-text ctx))
           (raw-rep (extract-representation-text ctx))
           (rep (when raw-rep
                  (filter-representation
                   raw-rep
                   :max-conclusions (honcho-config-max-rendered-conclusions cfg))))
           (budget (* 4 (honcho-config-context-tokens cfg)))
           (parts (list :peer user-peer
                        :card card
                        :summary summary
                        :rep rep
                        :budget budget
                        :directives (when include-directives +default-directives+))))
      (record-success)
      (values (format-memory-block :peer user-peer
                                   :peer-card card
                                   :summary summary
                                   :dialectic cached-dialectic
                                   :representation rep
                                   :directives (when include-directives +default-directives+)
                                   :max-chars budget)
              parts))))

;;; --- cache-safe :round recall hook --------------------------------------------

(defun read-turn-input (turn-id)
  "Read the user input text of TURN-ID from the Nodecode event store, or NIL."
  (when (and (stringp turn-id) (nlk:store-open-p))
    (ignore-errors
      (let ((payload (nlk:events :turn-id turn-id
                                 :kind nlk::+kind-turn-started+
                                 :as :payload)))
        (and payload (nlk:json-value payload :string "input"))))))

(defun enqueue-dialectic (session-id target)
  "Queue an async dialectic refresh job for TARGET and poke the background worker."
  (let ((job (list :session-id session-id
                   :workspace (getf target :workspace)
                   :honcho-session (getf target :session)
                   :user-peer (getf target :user-peer)
                   :ai-peer (getf target :ai-peer)
                   :obs-mode (getf target :obs-mode))))
    (with-honcho-lock
      (setf *dialectic-queue*
            (append (remove-if (lambda (existing)
                                 (and (equal (getf existing :session-id) session-id)
                                      (equal (getf existing :user-peer) (getf target :user-peer))))
                               *dialectic-queue*)
                    (list job))))
    (when *worker*
      (nlk:worker-poke *worker*))))

(defun on-round (op)
  "Cache-safe :round observer: injects bounded <honcho-memory> at round 0 only.
Uses NLK:RECORD-TURN-CONTEXT-PROMPT (turn tail) so the static system prefix cache holds."
  (when (and *honcho*
             (= (or (getf op :round) 0) 0))
    (let* ((session-id (getf op :session-id))
           (turn (getf op :turn))
           (turn-id (or (getf op :turn-id)
                        (cond ((stringp turn) turn)
                              (turn (ignore-errors (nlk:durable-turn-turn-id turn)))
                              (t nil))))
           (cfg (ignore-errors (current-config))))
      (when (and cfg turn session-id
                 (not (string= (honcho-config-injection-mode cfg) "tools-only"))
                 (not (session-paused-p session-id))
                 (not (breaker-open-p))
                 (source-allowed-p cfg session-id))
        (handler-case
            (let* ((mode (honcho-config-injection-mode cfg))
                   (raw-input (read-turn-input turn-id))
                   (target (resolve-target cfg session-id :user-text raw-input))
                   (user-peer (getf target :user-peer))
                   (cache-key (cons session-id user-peer))
                   (now (get-universal-time))
                   (cached (with-honcho-lock (gethash cache-key *context-cache*)))
                   (dialectic-entry (with-honcho-lock (gethash cache-key *dialectic-cache*)))
                   (dialectic-text (getf dialectic-entry :text))
                   (turn-count (with-honcho-lock
                                 (incf (gethash session-id *session-turns* 0))))
                   (ttl (honcho-config-ttl-seconds cfg))
                   (need-fetch (cond
                                 ((string= mode "session-start")
                                  (null cached))
                                 ((null cached) t)
                                 ((zerop ttl) t)
                                 (t (>= (- now (or (getf cached :at) 0)) ttl)))))
              (let ((block
                      (if need-fetch
                          (let ((query (when (string= mode "per-turn")
                                         (non-empty (strip-injected-blocks
                                                     (or (getf target :clean-text) ""))))))
                            (multiple-value-bind (fresh parts)
                                (fetch-memory-block cfg target
                                                    :search-query query
                                                    :cached-dialectic dialectic-text
                                                    :include-directives t)
                              (with-honcho-lock
                                (setf (gethash cache-key *context-cache*)
                                      (list :at now
                                            :block fresh
                                            :parts parts
                                            :dialectic-text dialectic-text
                                            :injected (not (null fresh)))))
                              fresh))
                          (when (string= mode "per-turn")
                            (if (and dialectic-text
                                     (not (equal dialectic-text (getf cached :dialectic-text)))
                                     (getf cached :parts))
                                (let* ((parts (getf cached :parts))
                                       (rebuilt (format-memory-block
                                                 :peer (getf parts :peer)
                                                 :peer-card (getf parts :card)
                                                 :summary (getf parts :summary)
                                                 :dialectic dialectic-text
                                                 :representation (getf parts :rep)
                                                 :directives (getf parts :directives)
                                                 :max-chars (or (getf parts :budget) 6000))))
                                  (with-honcho-lock
                                    (setf (getf (gethash cache-key *context-cache*) :block) rebuilt
                                          (getf (gethash cache-key *context-cache*) :dialectic-text) dialectic-text))
                                  rebuilt)
                                (getf cached :block))))))
                (when (and (non-empty block)
                           (or (string= mode "per-turn") need-fetch))
                  (nlk:record-turn-context-prompt turn :text block)
                  (stat-inc :injected)))
              (let ((cadence (honcho-config-dialectic-cadence cfg)))
                (when (and (string= mode "per-turn")
                           (plusp cadence)
                           (zerop (mod turn-count cadence)))
                  (enqueue-dialectic session-id target))))
          ((or error sb-sys:deadline-timeout) (condition)
            (record-failure)
            (warn "honcho: recall skipped for ~a: ~a" session-id condition)
            nil))))))

;;; --- non-blocking :frame capture & background worker --------------------------

(defun entry-bytes (entry)
  "Approximate byte footprint of one pending capture entry."
  (+ (length (or (getf entry :user) ""))
     (length (or (getf entry :assistant) ""))))

(defun bound-pending ()
  "Trim *PENDING* to +MAX-PENDING-TURNS+ and +MAX-PENDING-BYTES+, dropping oldest."
  (with-honcho-lock
    (loop while (> (length *pending*) +max-pending-turns+)
          do (pop *pending*))
    (loop for total = (reduce #'+ *pending* :key #'entry-bytes :initial-value 0)
          while (and (cdr *pending*) (> total +max-pending-bytes+))
          do (pop *pending*))))

(defun mark-uploaded (turn-id)
  "Remember TURN-ID as uploaded, clearing table if it grows past +MAX-UPLOADED-TURNS+."
  (when turn-id
    (with-honcho-lock
      (when (>= (hash-table-count *uploaded-turns*) +max-uploaded-turns+)
        (clrhash *uploaded-turns*))
      (setf (gethash turn-id *uploaded-turns*) t))))

(defun observe-frame (op)
  "Non-blocking :frame observer (zero disk/network I/O on the publishing thread)."
  (when *honcho*
    (let ((cfg *config*))
      (when (and cfg (honcho-config-capture-enabled cfg))
        (multiple-value-bind (type payload metadata turn-id) (nlk:frame-fact op)
          (declare (ignore metadata))
          (let ((session (getf op :session-id)))
            (when (and (stringp session) (stringp turn-id) type)
              (let ((key (cons session turn-id))
                    (poke-p nil))
                (with-honcho-lock
                  (cond
                    ((string= type "turn.input_committed")
                     (let ((text (ignore-errors (nlk:fact-message-content payload))))
                       (when (non-empty text)
                         (let ((rec (or (gethash key *turns*)
                                        (list :session session :turn turn-id))))
                           (setf (getf rec :user) text
                                 (gethash key *turns*) rec)))))
                    ((string= type "turn.assistant_message_completed")
                     (let ((text (ignore-errors (nlk:fact-message-content payload))))
                       (when (non-empty text)
                         (let ((rec (or (gethash key *turns*)
                                        (list :session session :turn turn-id))))
                           (setf (getf rec :assistant) text
                                 (gethash key *turns*) rec)))))
                    ((string= type "turn.completed")
                     (let ((rec (gethash key *turns*)))
                       (remhash key *turns*)
                       (when (and rec
                                  (not *global-paused*)
                                  (not (gethash session *paused-sessions*))
                                  (not (gethash turn-id *uploaded-turns*))
                                  (or (non-empty (getf rec :user))
                                      (non-empty (getf rec :assistant))))
                         (setf *pending* (append *pending* (list rec)))
                         (incf (getf *stats* :captured 0))
                         (setf poke-p t))))
                    ((or (string= type "turn.failed")
                         (string= type "turn.cancelled"))
                     (remhash key *turns*))))
                (when poke-p
                  (bound-pending)
                  (when *worker*
                    (nlk:worker-poke *worker*)))))))))))

(defun sanitize-turn-messages (cfg entry target)
  "Prepare redacted, noise-filtered, length-capped Honcho message objects for ENTRY."
  (let* ((extra (honcho-config-noise-patterns cfg))
         (raw-user (or (getf target :clean-text) (getf entry :user)))
         (raw-asst (getf entry :assistant))
         (user-stripped (and (stringp raw-user) (strip-injected-blocks raw-user)))
         (asst-stripped (and (stringp raw-asst) (strip-injected-blocks raw-asst)))
         (user-peer (getf target :user-peer))
         (ai-peer (getf target :ai-peer))
         (turn-id (getf entry :turn))
         (msgs '()))
    (when (and (non-empty user-stripped) (not (internal-noise-p user-stripped)))
      (let ((clean (truncate-message (redact-secrets user-stripped extra)
                                     (honcho-config-max-user-chars cfg))))
        (when (non-empty clean)
          (push (nlk:json-object "content" clean
                                 "peer_id" user-peer
                                 "metadata" (nlk:json-object "source" "nodecode"
                                                             "role" "user"
                                                             :opt "turn_id" turn-id))
                msgs))))
    (when (and (non-empty asst-stripped) (not (internal-noise-p asst-stripped)))
      (let ((clean (truncate-message (redact-secrets asst-stripped extra)
                                     (honcho-config-max-assistant-chars cfg))))
        (when (non-empty clean)
          (push (nlk:json-object "content" clean
                                 "peer_id" ai-peer
                                 "metadata" (nlk:json-object "source" "nodecode"
                                                             "role" "assistant"
                                                             :opt "turn_id" turn-id))
                msgs))))
    (nreverse msgs)))

(defun upload-pending-entry (cfg entry)
  "Upload one captured turn ENTRY to Honcho. Returns T if uploaded or safely skipped."
  (let ((session-id (getf entry :session))
        (turn-id (getf entry :turn)))
    (cond
      ((with-honcho-lock (and turn-id (gethash turn-id *uploaded-turns*)))
       t)
      ((not (and (source-allowed-p cfg session-id)
                 (turn-source-allowed-p cfg turn-id)))
       (mark-uploaded turn-id)
       t)
      (t
       (let* ((target (resolve-target cfg session-id :user-text (getf entry :user)))
              (messages (sanitize-turn-messages cfg entry target)))
         (if (null messages)
             (progn
               (mark-uploaded turn-id)
               t)
             (let ((ws (getf target :workspace))
                   (sid (getf target :session))
                   (user-peer (getf target :user-peer))
                   (ai-peer (getf target :ai-peer))
                   (obs-mode (getf target :obs-mode)))
               (ensure-honcho-session cfg ws sid user-peer ai-peer obs-mode)
               (api-add-messages cfg ws sid messages)
               (mark-uploaded turn-id)
               (record-success)
               (stat-inc :uploaded)
               t)))))))

(defun flush-pending (&key force)
  "Flush queued captured turns to Honcho. Returns count of turns uploaded."
  (when (and *honcho* (or force (not (breaker-open-p))))
    (let ((batch (with-honcho-lock
                   (prog1 *pending*
                     (setf *pending* '()))))
          (cfg (current-config))
          (failed '())
          (uploaded 0))
      (dolist (entry batch)
        (if (and (not force) (breaker-open-p))
            (push entry failed)
            (handler-case
                (when (upload-pending-entry cfg entry)
                  (incf uploaded))
              ((or error sb-sys:deadline-timeout) (condition)
                (record-failure)
                (push entry failed)
                (warn "honcho: turn capture upload failed: ~a" condition)))))
      (when failed
        (with-honcho-lock
          (setf *pending* (append (nreverse failed) *pending*)))
        (bound-pending))
      uploaded)))

(defun process-dialectic-queue ()
  "Run queued background dialectic refreshes and cache bounded answers."
  (when (and *honcho* (not (breaker-open-p)))
    (let ((jobs (with-honcho-lock
                  (prog1 *dialectic-queue*
                    (setf *dialectic-queue* '()))))
          (cfg (current-config)))
      (dolist (job jobs)
        (unless (breaker-open-p)
          (handler-case
              (let* ((ws (getf job :workspace))
                     (sid (getf job :honcho-session))
                     (user-peer (getf job :user-peer))
                     (ai-peer (getf job :ai-peer))
                     (obs-mode (getf job :obs-mode)))
                (multiple-value-bind (active target-peer)
                    (active-peer-and-target user-peer ai-peer obs-mode)
                  (let* ((res (api-peer-chat cfg ws active
                                             (honcho-config-dialectic-template cfg)
                                             :target target-peer
                                             :session-id sid
                                             :reasoning-level (honcho-config-dialectic-reasoning cfg)))
                         (raw (and (hash-table-p res)
                                   (non-empty (nlk:json-value res :string "content"))))
                         (clipped (when raw
                                    (clip-text raw (honcho-config-dialectic-max-chars cfg)))))
                    (record-success)
                    (when clipped
                      (with-honcho-lock
                        (setf (gethash (cons (getf job :session-id) user-peer) *dialectic-cache*)
                              (list :text clipped :at (get-universal-time))))
                      (stat-inc :dialectic)))))
            ((or error sb-sys:deadline-timeout) (condition)
              (record-failure)
              (warn "honcho: background dialectic failed: ~a" condition))))))))

(defun worker-step ()
  "One pass of the background worker: upload captured turns and run async dialectic."
  (when *honcho*
    (flush-pending)
    (process-dialectic-queue)))

;;; --- public API verbs ---------------------------------------------------------

(defun format-search-results (query messages conclusions)
  "Render combined Honcho message search and conclusion query results."
  (if (and (null messages) (null conclusions))
      (format nil "Honcho search (~s): no matching messages or conclusions." query)
      (with-output-to-string (out)
        (format out "Honcho search (~s):" query)
        (when conclusions
          (format out "~%Conclusions (~d):" (length conclusions))
          (dolist (c conclusions)
            (let ((text (and (hash-table-p c) (non-empty (nlk:json-value c :string "content"))))
                  (obs (and (hash-table-p c) (non-empty (nlk:json-value c :string "observed_id")))))
              (when text
                (format out "~%- ~@[~a: ~]~a" obs text)))))
        (when messages
          (format out "~%Messages (~d):" (length messages))
          (dolist (m messages)
            (let ((text (and (hash-table-p m) (non-empty (nlk:json-value m :string "content"))))
                  (peer (and (hash-table-p m) (non-empty (nlk:json-value m :string "peer_id")))))
              (when text
                (format out "~%- ~@[~a: ~]~a" peer (clip-text text 300)))))))))

(defun honcho-search (query &key (limit 5) peer session-id)
  "Search Honcho messages and derived conclusions for QUERY, degrading per-source.
Conclusions are scoped to one observer and observed pair, as Honcho's semantic
query requires: the pair HONCHO-REMEMBER writes and HONCHO-CHAT asks about."
  (let* ((cfg (current-config))
         (q (non-empty query)))
    (unless q
      (fail "honcho_search requires a non-empty query"))
    (let* ((cap (max 1 (min 20 (or limit 5))))
           (target (resolve-target cfg (or session-id (safe-current-session-id))
                                   :peer-override peer))
           (ws (getf target :workspace))
           (user-peer (getf target :user-peer))
           (messages nil)
           (conclusions nil)
           (errors '()))
      (handler-case
          (setf messages (response-items (api-workspace-search cfg ws q :limit cap)))
        ((or error sb-sys:deadline-timeout) (c)
          (push (format nil "messages: ~a" c) errors)))
      (handler-case
          (multiple-value-bind (observer observed)
              (active-peer-and-target user-peer (getf target :ai-peer) (getf target :obs-mode))
            (setf conclusions (response-items
                               (api-conclusions-query cfg ws q
                                                      :top-k cap
                                                      :max-distance (honcho-config-search-max-distance cfg)
                                                      :filters (nlk:json-object
                                                                "observer" observer
                                                                "observed" (or observed user-peer))))))
        ((or error sb-sys:deadline-timeout) (c)
          (push (format nil "conclusions: ~a" c) errors)))
      (when (and (= (length errors) 2) (null messages) (null conclusions))
        (record-failure)
        (fail "search failed (~{~a~^; ~})" (nreverse errors)))
      (record-success)
      (format-search-results q messages conclusions))))

(defun honcho-chat (query &key peer reasoning-level session-id)
  "Ask Honcho's dialectic endpoint a natural-language question about a peer."
  (let* ((cfg (current-config))
         (q (non-empty query)))
    (unless q
      (fail "honcho_chat requires a non-empty query"))
    (let* ((target (resolve-target cfg (or session-id (safe-current-session-id))
                                   :peer-override peer))
           (ws (getf target :workspace))
           (sid (getf target :session))
           (user-peer (getf target :user-peer))
           (ai-peer (getf target :ai-peer))
           (obs-mode (getf target :obs-mode))
           (level (or (and (member reasoning-level +reasoning-levels+ :test #'string=)
                           reasoning-level)
                      (honcho-config-dialectic-reasoning cfg))))
      (ensure-honcho-session cfg ws sid user-peer ai-peer obs-mode)
      (multiple-value-bind (active target-peer)
          (active-peer-and-target user-peer ai-peer obs-mode)
        (let* ((res (api-peer-chat cfg ws active q
                                   :target target-peer
                                   :session-id sid
                                   :reasoning-level level))
               (text (and (hash-table-p res) (non-empty (nlk:json-value res :string "content")))))
          (record-success)
          (or text (format nil "Honcho has no conclusion yet for ~a on that question." user-peer)))))))

(defun honcho-remember (content &key peer session-id)
  "Store an explicit durable conclusion in Honcho (secrets redacted before upload)."
  (let* ((cfg (current-config))
         (raw (non-empty content)))
    (unless raw
      (fail "honcho_remember requires non-empty content"))
    (let* ((clean (truncate-message (redact-secrets (strip-injected-blocks raw)
                                                    (honcho-config-noise-patterns cfg))
                                    (honcho-config-max-user-chars cfg))))
      (unless (non-empty clean)
        (fail "honcho_remember content was empty after sanitization"))
      (let* ((target (resolve-target cfg (or session-id (safe-current-session-id))
                                     :peer-override peer))
             (ws (getf target :workspace))
             (sid (getf target :session))
             (user-peer (getf target :user-peer))
             (ai-peer (getf target :ai-peer))
             (obs-mode (getf target :obs-mode))
             (observer (if (string= obs-mode "directional") ai-peer user-peer))
             (item (nlk:json-object "content" clean
                                    "observer_id" observer
                                    "observed_id" user-peer
                                    "session_id" sid)))
        (ensure-honcho-session cfg ws sid user-peer ai-peer obs-mode)
        (api-create-conclusions cfg ws (list item))
        (record-success)
        (format nil "Remembered for ~a (workspace ~a, session ~a)." user-peer ws sid)))))

(defun honcho-context (&key peer query session-id)
  "Fetch live Peer Card, session summary, and filtered representation on demand."
  (let* ((cfg (current-config))
         (sid (or session-id (safe-current-session-id)))
         (target (resolve-target cfg sid :peer-override peer))
         (cached-d (with-honcho-lock
                     (getf (gethash (cons sid (getf target :user-peer)) *dialectic-cache*)
                           :text)))
         (block (fetch-memory-block cfg target
                                    :search-query (non-empty query)
                                    :cached-dialectic cached-d
                                    :include-directives nil)))
    (or block
        (format nil "No Honcho context yet for peer ~a in session ~a."
                (getf target :user-peer) (getf target :session)))))

(defun honcho-card (&key peer session-id)
  "Fetch the compact Peer Card for PEER (or active peer)."
  (let* ((cfg (current-config))
         (target (resolve-target cfg (or session-id (safe-current-session-id))
                                :peer-override peer))
         (ws (getf target :workspace))
         (sid (getf target :session))
         (user-peer (getf target :user-peer))
         (ai-peer (getf target :ai-peer))
         (obs-mode (getf target :obs-mode)))
    (ensure-honcho-session cfg ws sid user-peer ai-peer obs-mode)
    (multiple-value-bind (active target-peer)
        (active-peer-and-target user-peer ai-peer obs-mode)
      (let* ((res (api-peer-card cfg ws active :target target-peer))
             (items (extract-peer-card-items res)))
        (record-success)
        (if items
            (format nil "Peer card (~a):~%~{- ~a~^~%~}" user-peer items)
            (format nil "Peer card (~a): empty." user-peer))))))

(defun honcho-flush ()
  "Synchronously flush all pending captured turns to Honcho."
  (running-settings)
  (let ((count (or (flush-pending :force t) 0)))
    (format nil "Honcho flushed ~d turn~:p (~d remaining)."
            count (with-honcho-lock (length *pending*)))))

(defun honcho-pause (&optional session-id)
  "Pause Honcho capture and recall for SESSION-ID (or globally when NIL)."
  (running-settings)
  (with-honcho-lock
    (if session-id
        (setf (gethash session-id *paused-sessions*) t)
        (setf *global-paused* t)))
  (if session-id
      (format nil "Honcho paused for session ~a." session-id)
      "Honcho paused globally."))

(defun honcho-resume (&optional session-id)
  "Resume Honcho capture and recall for SESSION-ID (or globally when NIL)."
  (running-settings)
  (with-honcho-lock
    (if session-id
        (remhash session-id *paused-sessions*)
        (setf *global-paused* nil)))
  (if session-id
      (format nil "Honcho resumed for session ~a." session-id)
      "Honcho resumed globally."))

(defun honcho-status (&key session-id (probe t))
  "Return a concise status report for Honcho, optionally probing /health and /queue/status."
  (let* ((cfg (current-config))
         (sid (or session-id (safe-current-session-id)))
         (target (resolve-target cfg sid))
         (ws (getf target :workspace))
         (honcho-sid (getf target :session))
         (health-text "not probed")
         (queue-text nil))
    (when probe
      (handler-case
          (let ((h (api-health cfg)))
            (setf health-text (or (and (hash-table-p h) (nlk:json-value h :string "status")) "ok")))
        ((or error sb-sys:deadline-timeout) (c)
          (setf health-text (format nil "unreachable (~a)" c))))
      (when (string-equal health-text "ok")
        (handler-case
            (let ((q (api-queue-status cfg ws :session-id honcho-sid)))
              (when (hash-table-p q)
                (setf queue-text
                      (format nil "pending=~a active=~a done=~a"
                              (or (gethash "pending_work_units" q) 0)
                              (or (gethash "in_progress_work_units" q) 0)
                              (or (gethash "completed_work_units" q) 0)))))
          ((or error sb-sys:deadline-timeout) () nil))))
    (with-honcho-lock
      (format nil
              "Honcho: ~a (~a)~%workspace=~a session=~a peer=~a ai=~a mode=~a~%injection=~a capture=~a paused=~a auth=~a~%stats: injected=~d captured=~d uploaded=~d pending=~d dialectic=~d errors=~d~@[~%queue: ~a~]"
              (honcho-config-base-url cfg)
              health-text
              ws honcho-sid (getf target :user-peer) (getf target :ai-peer) (getf target :obs-mode)
              (honcho-config-injection-mode cfg)
              (if (honcho-config-capture-enabled cfg) "on" "off")
              (if (or *global-paused* (and sid (gethash sid *paused-sessions*))) "yes" "no")
              (if (non-empty (honcho-config-api-key cfg)) "configured" "none")
              (getf *stats* :injected 0)
              (getf *stats* :captured 0)
              (getf *stats* :uploaded 0)
              (length *pending*)
              (getf *stats* :dialectic 0)
              (getf *stats* :errors 0)
              queue-text))))

;;; --- model tools (NLK:DEFINE-CONTRACT) ----------------------------------------

(nlk:define-contract honcho-search-call
  (:doc "Search Honcho raw messages and derived conclusions for facts, decisions, or prior context.")
  ("query" :text :required t :doc "natural-language search query")
  ("peer" :text :doc "optional peer id whose conclusions to search (defaults to active speaker/operator)")
  ("limit" :integer :doc "maximum results per source (1 to 20, default 5)"))

(nlk:define-contract honcho-chat-call
  (:doc "Ask Honcho's dialectic reasoner a question about a peer's preferences, projects, or working style.")
  ("query" :text :required t :doc "natural-language question to reason over")
  ("peer" :text :doc "optional peer id override (defaults to active speaker/operator)")
  ("reasoning_level" :text :slot reasoning-level
                     :options '("minimal" "low" "medium" "high" "max")
                     :doc "dialectic reasoning depth"))

(nlk:define-contract honcho-remember-call
  (:doc "Explicitly store a durable user preference, project fact, or decision as a Honcho conclusion.")
  ("content" :text :required t :doc "durable fact, preference, or decision to remember")
  ("peer" :text :doc "optional peer id this fact is about (defaults to active speaker/operator)"))

(nlk:define-contract honcho-context-call
  (:doc "Fetch the current Honcho peer card, session summary, and filtered representation on demand.")
  ("peer" :text :doc "optional peer id override")
  ("query" :text :doc "optional associative query to focus the representation"))

(defmacro answering-tool (&body body)
  "Run BODY for a model tool, returning NLE:FAILURE on any Honcho or transport error."
  `(handler-case (progn ,@body)
     ((or error sb-sys:deadline-timeout) (condition)
       (nle:failure (format nil "ERROR: honcho: ~a" condition)))))

(defun tool-search (call)
  "Tool handler for honcho_search."
  (answering-tool
    (honcho-search (honcho-search-call-query call)
                   :peer (honcho-search-call-peer call)
                   :limit (honcho-search-call-limit call))))

(defun tool-chat (call)
  "Tool handler for honcho_chat."
  (answering-tool
    (honcho-chat (honcho-chat-call-query call)
                 :peer (honcho-chat-call-peer call)
                 :reasoning-level (honcho-chat-call-reasoning-level call))))

(defun tool-remember (call)
  "Tool handler for honcho_remember."
  (answering-tool
    (honcho-remember (honcho-remember-call-content call)
                     :peer (honcho-remember-call-peer call))))

(defun tool-context (call)
  "Tool handler for honcho_context."
  (answering-tool
    (honcho-context :peer (honcho-context-call-peer call)
                    :query (honcho-context-call-query call))))

;;; --- /honcho slash command ----------------------------------------------------

(defun split-subcommand (text)
  "Split trimmed TEXT into (values HEAD REST)."
  (let* ((clean (nlk:trimmed (or text "")))
         (space (position-if (lambda (c) (member c '(#\Space #\Tab))) clean)))
    (if space
        (values (string-downcase (subseq clean 0 space))
                (nlk:trimmed (subseq clean space)))
        (values (string-downcase clean) ""))))

(defun run-command (args session-id)
  "Handle /honcho [status|card|search|ask|remember|pause|resume|flush|help]."
  (running-settings)
  (multiple-value-bind (head rest) (split-subcommand args)
    (handler-case
        (cond
          ((or (string= head "") (string= head "status"))
           (honcho-status :session-id session-id :probe t))
          ((string= head "card")
           (honcho-card :peer (non-empty rest) :session-id session-id))
          ((string= head "search")
           (if (non-empty rest)
               (honcho-search rest :session-id session-id)
               "Usage: /honcho search <query>"))
          ((or (string= head "ask") (string= head "chat"))
           (if (non-empty rest)
               (honcho-chat rest :session-id session-id)
               "Usage: /honcho ask <question>"))
          ((string= head "remember")
           (if (non-empty rest)
               (honcho-remember rest :session-id session-id)
               "Usage: /honcho remember <fact>"))
          ((string= head "context")
           (honcho-context :query (non-empty rest) :session-id session-id))
          ((string= head "pause")
           (honcho-pause session-id))
          ((string= head "resume")
           (honcho-resume session-id))
          ((string= head "flush")
           (honcho-flush))
          ((string= head "help")
           +primer+)
          (t
           (honcho-search (nlk:trimmed (or args "")) :session-id session-id)))
      ((or error sb-sys:deadline-timeout) (condition)
        (format nil "ERROR: honcho: ~a" condition)))))

;;; --- cell startup & declaration -----------------------------------------------

(defun install ()
  "Validate config, cache it for zero-I/O hooks, reset state, and start worker."
  (let ((cfg (check-config)))
    (setf *config* cfg)
    (reset-state)
    (when *workers*
      (setf *worker* (nlk:worker-start "honcho-worker" #'worker-step :wake 60)))
    (nle:on-stop (lambda ()
                   (when *worker*
                     (setf *worker* (nlk:worker-stop *worker*)))
                   (setf *config* nil)
                   (reset-state)))))

(nle:define-cell honcho
  (:section ("honcho")
    (:guide "Honcho v3 reasoning-first peer memory. Point base_url at http://localhost:8000 for a local self-hosted stack (no key needed), or set api_key / HONCHO_API_KEY / ~/.honcho/config.json for Honcho Cloud. Next step: /honcho shows status.")
    ("api_key" :secret
     :doc "Honcho API key (optional for localhost/self-hosted stacks)")
    ("api_key_env" :env
     :doc "environment variable holding the Honcho API key (HONCHO_API_KEY is also checked)")
    ("base_url" :string
     :doc "Honcho v3 server URL (default https://api.honcho.dev; use http://localhost:8000 for local)")
    ("workspace" :string :default +default-workspace+
     :doc "Honcho workspace id isolating memory namespaces")
    ("peer_name" :string :default +default-peer+
     :doc "default human peer id for 1:1 sessions")
    ("ai_peer" :string :default +default-ai-peer+
     :doc "agent peer id used in multi-peer observation and capture")
    ("observation_mode" :choice :options +observation-modes+ :default "auto"
     :doc "auto (directional in rooms, unified in 1:1), unified, or directional")
    ("session_strategy" :choice :options +session-strategies+ :default "per-directory"
     :doc "per-directory (shared across coding agents) or per-session")
    ("session_prefix" :string
     :doc "optional literal prefix prepended to generated Honcho session ids")
    ("session_peer_prefix" :boolean :default t
     :doc "prefix per-directory session ids with the active peer name")
    ("injection_mode" :choice :options +injection-modes+ :default "per-turn"
     :doc "automatic recall cadence: per-turn, session-start, or tools-only")
    ("search_top_k" :integer :default 10 :min 1
     :doc "maximum conclusions fetched per associative representation query")
    ("search_max_distance" :string :default "0.6"
     :doc "cosine distance ceiling in (0, 1] as a decimal string for associative recall")
    ("max_conclusions" :integer :default 15 :min 1
     :doc "maximum conclusions requested from Honcho per context call")
    ("max_rendered_conclusions" :integer :default 4 :min 0
     :doc "maximum observation blocks kept after representation noise filtering")
    ("context_tokens" :integer :default 1500 :min 200
     :doc "token budget for injected <honcho-memory> context (4 chars per token)")
    ("dialectic_cadence" :integer :default 5 :min 0
     :doc "refresh background dialectic every N turns (0 disables periodic dialectic)")
    ("dialectic_reasoning" :choice :options +reasoning-levels+ :default "low"
     :doc "dialectic reasoning depth: minimal, low, medium, high, or max")
    ("dialectic_max_chars" :integer :default 600 :min 100
     :doc "character cap for cached background dialectic summaries")
    ("dialectic_template" :string
     :doc "custom prompt for background dialectic refreshes (empty uses default)")
    ("ttl_seconds" :integer :default 300 :min 0
     :doc "seconds before per-turn context refreshes from Honcho (0 refreshes every turn)")
    ("capture_enabled" :boolean :default t
     :doc "capture completed turns asynchronously to Honcho after secret redaction")
    ("capture_sources" :list
     :doc "optional allowlist of session source kinds (empty uses safe interactive defaults)")
    ("noise_patterns" :list
     :doc "extra regex strings redacted before uploading messages or conclusions")
    ("max_user_chars" :integer :default 24000 :min 500
     :doc "maximum user message chars uploaded per turn (capped at 25000)")
    ("max_assistant_chars" :integer :default 24000 :min 500
     :doc "maximum assistant message chars uploaded per turn (capped at 25000)")
    ("read_timeout" :integer :default 5 :min 1
     :doc "timeout in seconds for recall and read calls (fail-open on :round)")
    ("write_timeout" :integer :default 15 :min 1
     :doc "timeout in seconds for background capture and write calls")
    ("use_shared_config" :boolean :default t
     :doc "merge ~/.honcho/config.json defaults and hosts.nodecode overrides")
    ("allow_unauthenticated" :boolean :default nil
     :doc "allow remote self-hosted Honcho servers running with USE_AUTH=False"))
  (:help :honcho "honcho: reasoning-first peer memory, dialectic chat, and per-turn capture" +primer+)
  (:command "honcho" 'run-command
            :description "Show Honcho status, search, ask, remember, card, pause/resume, or flush"
            :argument-hint "status|card|search|ask|remember|pause|resume|flush")
  (:tool "honcho_search" (nlk:contract 'honcho-search-call) 'tool-search)
  (:tool "honcho_chat" (nlk:contract 'honcho-chat-call) 'tool-chat)
  (:tool "honcho_remember" (nlk:contract 'honcho-remember-call) 'tool-remember)
  (:tool "honcho_context" (nlk:contract 'honcho-context-call) 'tool-context)
  (:hook :round (nle:observer #'on-round "nodecode-honcho"))
  (:hook :frame (nlk:observer #'observe-frame "nodecode-honcho"))
  (:start #'install))
