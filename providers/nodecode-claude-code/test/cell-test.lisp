;;;; cell-test.lisp --- the claude-code cell against a stand-in CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test here starts the real claude CLI or reaches Anthropic. The wire
;;;; transforms are pure and tested on literal bodies; the relay is dialled by
;;;; a raw loopback client; a whole round runs against test/fake-claude.py,
;;;; which speaks the CLI's stream-json and POSTs to the relay as the CLI
;;;; does, with dex:post stubbed for the send (the core suite's seam,
;;;; WITH-STUBBED-FDEFINITION).

(in-package #:nodecode.test)

(define-test-slice "claude-code" "CLAUDE-CODE-CELL-" :start nodecode-claude-code:start-cell)

(define-cell-lifecycle-tests "claude-code"
  (:hooks :credential 'nle::walk-provider-stream 'nle::configured-provider-inventory
          'nle::listable-provider-ids 'nle::list-provider-models
          'nle::resolve-model-capability 'nle::model-price)
  (:running (is (nle::find-lane-by-name "claude-code" nil) "the lane is registered"))
  (:stopped (is (null (nle::find-lane-by-name "claude-code" nil)) "and taken back out"))
  (:refused ("timeout_seconds" 0)))

;;; --- fixtures -----------------------------------------------------------------

(defun cc-json (text)
  "TEXT decoded the way the cell decodes a body."
  (nlk:decode-json text))

(defun cc-fake ()
  "The stand-in CLI's path."
  (uiop:native-namestring (asdf:system-relative-pathname "nodecode-claude-code" "test/fake-claude.py")))

(defun cc-python-p ()
  "Whether the stand-in CLI can run here."
  (nlk::executable-on-path "python3"))

(defparameter +cc-round+
  (concatenate
   'string
   "{\"model\":\"claude-haiku-4-5\",\"max_tokens\":4000,"
   "\"system\":[{\"type\":\"text\",\"text\":\"You are Nodecode.\",\"cache_control\":{\"type\":\"ephemeral\"}}],"
   "\"tools\":[{\"name\":\"read\",\"description\":\"Read a file\",\"input_schema\":{\"type\":\"object\"},"
   "\"cache_control\":{\"type\":\"ephemeral\"}}],"
   "\"messages\":["
   "{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"read notes\"}]},"
   "{\"role\":\"assistant\",\"content\":[{\"type\":\"thinking\",\"thinking\":\"t\",\"signature\":\"s\"},"
   "{\"type\":\"text\",\"text\":\"reading\"},"
   "{\"type\":\"tool_use\",\"id\":\"toolu_1\",\"name\":\"read\",\"input\":{\"path\":\"notes\"},"
   "\"cache_control\":{\"type\":\"ephemeral\"}}]},"
   "{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"tool_use_id\":\"toolu_1\",\"content\":\"hello\","
   "\"cache_control\":{\"type\":\"ephemeral\"}}]}]}")
  "A Messages body the Anthropic lane builds for a round after one tool call.")

(defun cc-marked (body)
  "(MESSAGE-INDEX BLOCK-INDEX) of every block in BODY carrying a cache marker."
  (loop for message across (nlk:json-value body :array "messages")
        for index from 0
        nconc (loop for block across (or (nlk:json-value message :array "content") #())
                    for position from 0
                    when (gethash "cache_control" block) collect (list index position))))

(defun cc-header (headers name)
  "The value of header NAME in the alist HEADERS, any case."
  (cdr (assoc name headers :test #'string-equal)))

(defun cc-sse (&rest frames)
  "A canned Anthropic stream: FRAMES as data lines."
  (apply #'make-truncated-sse-stream frames))

(defparameter +cc-tool-stream+
  (list "{\"type\":\"message_start\",\"message\":{\"id\":\"msg_1\",\"model\":\"claude-haiku-4-5\",\"usage\":{\"input_tokens\":10,\"output_tokens\":1}}}"
        "{\"type\":\"content_block_start\",\"index\":0,\"content_block\":{\"type\":\"tool_use\",\"id\":\"toolu_2\",\"name\":\"mcp__nodecode__read\",\"input\":{}}}"
        "{\"type\":\"content_block_delta\",\"index\":0,\"delta\":{\"type\":\"input_json_delta\",\"partial_json\":\"{\\\"path\\\":\\\"b\\\"}\"}}"
        "{\"type\":\"content_block_stop\",\"index\":0}"
        "{\"type\":\"message_delta\",\"delta\":{\"stop_reason\":\"tool_use\"},\"usage\":{\"output_tokens\":7}}"
        "{\"type\":\"message_stop\"}")
  "One streamed call of the read tool, under its request name.")

(defmacro with-cc-round ((&key (mode "") record (reuse 600)) &body body)
  "BODY with the cell started on the stand-in CLI, MODE its behavior and
RECORD the file it writes what it saw to; the environment it inherits
carries an API key and a Claude Code entrypoint the round must not pass on."
  `(let ((saved (mapcar (lambda (name) (cons name (uiop:getenv name)))
                        '("FAKE_CLAUDE_MODE" "FAKE_CLAUDE_RECORD" "ANTHROPIC_API_KEY" "CLAUDE_CODE_ENTRYPOINT"))))
     (unwind-protect
          (progn
            (sb-posix:setenv "FAKE_CLAUDE_MODE" ,mode 1)
            (sb-posix:setenv "FAKE_CLAUDE_RECORD" (or ,record "") 1)
            (sb-posix:setenv "ANTHROPIC_API_KEY" "sk-must-not-reach-the-cli" 1)
            (sb-posix:setenv "CLAUDE_CODE_ENTRYPOINT" "claude-vscode" 1)
            ;; the stand-in is a python3 script: without one there is no round to run
            (when (cc-python-p)
              (nodecode-claude-code::forget-authored)
              (with-cell-stop ((claude-code-start "command" (cc-fake) "timeout_seconds" 20
                                                  "reuse_seconds" ,reuse))
                ,@body)))
       (nodecode-claude-code::forget-authored)
       (loop for (name . value) in saved
             do (if value (sb-posix:setenv name value 1) (sb-posix:unsetenv name))))))

(defun cc-round (&optional (text "read notes"))
  "One claude-code round of a user TEXT, dex:post stubbed to stream a read
call: (values MESSAGE URL HEADERS CONTENT)."
  (let ((url nil) (headers nil) (content nil))
    (with-stubbed-fdefinition
        (dex:post (asked &rest args)
         (setf url asked headers (getf args :headers) content (getf args :content))
         (values (apply #'cc-sse +cc-tool-stream+) 200))
      (let ((nle::*provider* "claude-code")
            (nle::*model* "claude-haiku-4-5")
            (nle::*api-key* nil))
        (values (nle::call-anthropic-streaming (user-context text)) url headers content)))))

;;; --- the wire -----------------------------------------------------------------

(deftest claude-code-cell-replays-a-round-as-frames ()
  (let* ((frames (nodecode-claude-code::replay-frames (cc-json +cc-round+) "claude-haiku-4-5"))
         (assistant (second frames)))
    (is (= 3 (length frames)) "one frame a message")
    (is (equal '("user" "assistant" "user")
               (mapcar (lambda (frame) (nlk:json-value frame :string "type")) frames)))
    (is (nth-value 1 (gethash "shouldQuery" (first frames))) "an earlier user turn does not ask")
    (is (null (nth-value 1 (gethash "shouldQuery" (third frames)))) "the last one does")
    (is (equal "claude-haiku-4-5" (nlk:json-value assistant :string "message" "model")) "the assistant frame names the model, or the CLI drops its thinking")
    (is (equal "mcp__nodecode__read"
               (nlk:json-value (aref (nlk:json-value assistant :array "message" "content") 2) :string "name")) "a tool call under its request name")
    (is (equal "read" (nlk:json-value (aref (nlk:json-value (aref (nlk:json-value (cc-json +cc-round+) :array "messages") 1)
                                                            :array "content")
                                            2)
                                      :string "name")) "and the round's own body is untouched")
    (is (notany (lambda (frame)
                  (some (lambda (block) (gethash "cache_control" block))
                        (nlk:json-value frame :array "message" "content")))
                frames) "no marker is replayed")))

(deftest claude-code-cell-refuses-an-assistant-prefill ()
  (let ((body (cc-json "{\"messages\":[{\"role\":\"user\",\"content\":\"hi\"},{\"role\":\"assistant\",\"content\":\"par\"}]}")))
    (is (signals-error nle::provider-config-error
          (nodecode-claude-code::replay-frames body "claude-haiku-4-5")))))

(deftest claude-code-cell-lays-its-own-members-over-the-cli ()
  (let ((extra (nodecode-claude-code::extra-body (cc-json +cc-round+))))
    (is (equal "mcp__nodecode__read" (nlk:json-value (aref (gethash "tools" extra) 0) :string "name")))
    (is (null (gethash "cache_control" (aref (gethash "tools" extra) 0))) "tools carry no marker")
    (is (= 4000 (gethash "max_tokens" extra)))
    (is (equal "disabled" (nlk:json-value extra :string "thinking" "type")) "no thinking asked is thinking off")
    (is (equalp #() (nlk:json-value extra :array "context_management" "edits")) "and the CLI's thinking edit goes with it"))
  ;; Sonnet 5.5 turns thinking off as between_tools, and the API refuses the
  ;; CLI's clear-thinking edit there too: `clear_thinking_20251015 strategy
  ;; requires thinking to be enabled or adaptive'.
  (let ((extra (nodecode-claude-code::extra-body
                (cc-json "{\"messages\":[],\"max_tokens\":9000,\"thinking\":{\"type\":\"between_tools\"}}"))))
    (is (equal "between_tools" (nlk:json-value extra :string "thinking" "type")))
    (is (equalp #() (nlk:json-value extra :array "context_management" "edits")) "between_tools is thinking off too"))
  (let* ((body (cc-json "{\"messages\":[],\"max_tokens\":9000,\"thinking\":{\"type\":\"adaptive\"},\"output_config\":{\"effort\":\"high\"}}"))
         (extra (nodecode-claude-code::extra-body body)))
    (is (equal "adaptive" (nlk:json-value extra :string "thinking" "type")))
    (is (null (gethash "context_management" extra)))
    (is (equal "high" (nodecode-claude-code::effort body)))))

(deftest claude-code-cell-routes-a-long-window-to-its-1m-name ()
  (is (equal "claude-sonnet-5[1m]" (nodecode-claude-code::model-argument "claude-sonnet-5" 1000000)))
  (is (equal "claude-haiku-4-5" (nodecode-claude-code::model-argument "claude-haiku-4-5" 200000)))
  (is (equal "claude-opus-5-5" (nodecode-claude-code::model-argument "claude-opus-5-5" nil)) "unknown stays plain"))

(deftest claude-code-cell-sends-the-rounds-own-messages ()
  ;; The CLI's per-request context rides its newest turn and the next round
  ;; replays that turn without it: a thinking block signed behind it would
  ;; fail the API's prefix check, so the request carries the round's own
  ;; messages, thinking, markers and all, under the request's tool names.
  (let* ((body (cc-json +cc-round+))
         (sent (nodecode-claude-code::request-messages body))
         (assistant (nlk:json-value (aref sent 1) :array "content")))
    (is (= 3 (length sent)) "no message of the CLI's")
    (is (equal '("thinking" "text" "tool_use") (map 'list #'nodecode-claude-code::block-type assistant)))
    (is (equal "s" (nlk:json-value (aref assistant 0) :string "signature")) "the thinking as it was signed")
    (is (equal "mcp__nodecode__read" (nlk:json-value (aref assistant 2) :string "name")))
    (is (equal '((1 2) (2 0)) (cc-marked (nlk:json-object "messages" sent))) "Nodecode's markers")
    (is (equal "read" (nlk:json-value (aref (nlk:json-value (aref (nlk:json-value body :array "messages") 1)
                                                            :array "content")
                                            2)
                                      :string "name")) "and the round's own body is untouched")))

(deftest claude-code-cell-keeps-cache-markers-within-anthropics-limit ()
  ;; Nodecode places up to three cache_control markers in messages across turn
  ;; boundaries, while the real claude CLI marks two system blocks (its SDK
  ;; line and Nodecode's prompt). Combining them naively yields five markers,
  ;; which Anthropic rejects with 400. Keeping only the CLI's last marked
  ;; system block leaves room for all three message markers; any further
  ;; overflow (e.g. a marked tool or four message markers) drops the earliest
  ;; message markers so the tail and newest turn boundary stay marked.
  (let* ((body (cc-json
                (concatenate
                 'string
                 "{\"model\":\"claude-haiku-4-5\",\"max_tokens\":4000,"
                 "\"system\":[{\"type\":\"text\",\"text\":\"You are Nodecode.\",\"cache_control\":{\"type\":\"ephemeral\"}}],"
                 "\"tools\":[{\"name\":\"read\",\"description\":\"Read\",\"input_schema\":{\"type\":\"object\"}}],"
                 "\"messages\":["
                 "{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"turn 1\"}]},"
                 "{\"role\":\"assistant\",\"content\":[{\"type\":\"tool_use\",\"id\":\"toolu_1\",\"name\":\"read\",\"input\":{\"path\":\"a\"},\"cache_control\":{\"type\":\"ephemeral\"}}]},"
                 "{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"tool_use_id\":\"toolu_1\",\"content\":\"ok\"}]},"
                 "{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"done\",\"cache_control\":{\"type\":\"ephemeral\"}}]},"
                 "{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"turn 2\",\"cache_control\":{\"type\":\"ephemeral\"}}]}]}")))
         (cli-request (cc-json
                       (concatenate
                        'string
                        "{\"model\":\"claude-haiku-4-5\",\"max_tokens\":4000,"
                        "\"system\":["
                        "{\"type\":\"text\",\"text\":\"x-anthropic-billing-header: cc_version=2.1.323;\"},"
                        "{\"type\":\"text\",\"text\":\"You are a Claude agent.\",\"cache_control\":{\"type\":\"ephemeral\",\"ttl\":\"1h\"}},"
                        "{\"type\":\"text\",\"text\":\"You are Nodecode.\",\"cache_control\":{\"type\":\"ephemeral\",\"ttl\":\"1h\"}}],"
                        "\"tools\":[{\"name\":\"mcp__nodecode__read\",\"description\":\"Read\",\"input_schema\":{\"type\":\"object\"}}],"
                        "\"messages\":[]}")))
         (assembled (nodecode-claude-code::assembled-request cli-request body))
         (system (nlk:json-value assembled :array "system")))
    (is (= 1 (nodecode-claude-code::count-cache-markers system)) "only the last marked system block keeps its marker")
    (is (null (gethash "cache_control" (aref system 1))) "the earlier SDK line drops its redundant marker")
    (is (equal "1h" (nlk:json-value (aref system 2) :string "cache_control" "ttl")) "the system prompt keeps its marker")
    (is (equal '((1 0) (3 0) (4 0)) (cc-marked assembled)) "all three cross-turn message markers survive")
    (is (= 4 (+ (nodecode-claude-code::count-cache-markers system) (length (cc-marked assembled)))) "total stays at Anthropic's four-marker ceiling")
    (is (not (null (gethash "cache_control" (aref (nlk:json-value cli-request :array "system") 1)))) "the CLI template is untouched")
    ;; When tools also carry a marker (2 static markers left), drop the
    ;; earliest message marker (a tool_use) while keeping its prefixed name.
    (let* ((marked-tools (nlk:copy-json-object
                          cli-request
                          "tools" (vector (nlk:copy-json-object
                                           (aref (nlk:json-value cli-request :array "tools") 0)
                                           "cache_control" (nlk:json-object "type" "ephemeral")))))
           (capped (nodecode-claude-code::assembled-request marked-tools body))
           (tool-block (aref (nlk:json-value (aref (nlk:json-value capped :array "messages") 1) :array "content") 0)))
      (is (equal '((3 0) (4 0)) (cc-marked capped)) "earliest message marker drops when static markers take two slots")
      (is (equal "mcp__nodecode__read" (nlk:json-value tool-block :string "name")) "stripped tool_use keeps its prefixed name")
      (is (= 4 (+ (nodecode-claude-code::count-cache-markers (nlk:json-value capped :array "tools"))
                  (nodecode-claude-code::count-cache-markers (nlk:json-value capped :array "system"))
                  (length (cc-marked capped)))) "still within four markers")
      (is (equal '((1 0) (3 0) (4 0)) (cc-marked body)) "the round's own body is untouched"))
    ;; End-to-end against the stand-in CLI (which marks two system blocks, as
    ;; the real CLI does): both author-request and warm-round-octets stay at 4.
    (with-temp-file (record :contents "")
      (with-cc-round (:record (uiop:native-namestring record))
        (nlk:bind (((_ _ sent) (cc-author record body)))
          (is (= 1 (nodecode-claude-code::count-cache-markers (nlk:json-value sent :array "system"))) "authored request trims duplicate system marker")
          (is (equal '((1 0) (3 0) (4 0)) (cc-marked sent)) "authored request preserves all three message markers"))
        (let* ((warm (nodecode-claude-code::make-warm-round :request cli-request))
               (refreshed (nlk:decode-json (nodecode-claude-code::warm-round-octets warm body))))
          (is (= 1 (nlk:json-value refreshed :integer "max_tokens")) "cache refresh keeps max_tokens 1")
          (is (= 1 (nodecode-claude-code::count-cache-markers (nlk:json-value refreshed :array "system"))) "cache refresh trims duplicate system marker too")
          (is (equal '((1 0) (3 0) (4 0)) (cc-marked refreshed)) "cache refresh matches the round's message markers"))))))

(deftest claude-code-cell-folds-a-call-back-to-its-tool ()
  (let ((seen nil)
        (frame (cc-json (second +cc-tool-stream+))))
    (funcall (nodecode-claude-code::unprefixed-fold (lambda (frame finish record)
                                                      (declare (ignore finish record))
                                                      (setf seen (nlk:json-value frame :string "content_block" "name"))))
             frame nil nil)
    (is (equal "read" seen))))

;;; --- the relay ------------------------------------------------------------------

(deftest claude-code-cell-relay-keeps-the-messages-post ()
  (let ((relay (nodecode-claude-code::open-relay)))
    (unwind-protect
         (let* ((body "{\"model\":\"m\"}")
                (connection (usocket:socket-connect "127.0.0.1" (nodecode-claude-code::relay-port relay)
                                                    :element-type '(unsigned-byte 8)))
                (stream (usocket:socket-stream connection)))
           (unwind-protect
                (progn
                  (write-sequence (sb-ext:string-to-octets
                                   (format nil "POST ~a/v1/messages?beta=true HTTP/1.1~c~cHost: x~c~cAuthorization: Bearer tok~c~cAccept-Encoding: br~c~cContent-Type: application/json~c~cContent-Length: ~d~c~c~c~c~a"
                                           (nodecode-claude-code::relay-prefix relay)
                                           #\Return #\Linefeed #\Return #\Linefeed #\Return #\Linefeed
                                           #\Return #\Linefeed #\Return #\Linefeed (length body)
                                           #\Return #\Linefeed #\Return #\Linefeed body)
                                   :external-format :latin-1)
                                  stream)
                  (finish-output stream)
                  (is (await (:timeout 5) (nodecode-claude-code::relay-capture relay)) "captured")
                  (let ((capture (nodecode-claude-code::relay-capture relay)))
                    (is (equal body (sb-ext:octets-to-string (getf capture :body))))
                    (is (equal "https://api.anthropic.com/v1/messages?beta=true"
                               (nodecode-claude-code::captured-endpoint capture)))
                    (is (equal '(("Authorization" . "Bearer tok"))
                               (nodecode-claude-code::captured-headers capture)) "the hop's headers stay behind")))
             (usocket:socket-close connection)))
      (nodecode-claude-code::close-relay relay))))

;;; --- a whole round against the stand-in CLI -------------------------------------

(deftest claude-code-cell-sends-the-request-the-cli-wrote ()
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record))
      (nlk:bind (((message url headers content) (cc-round)))
        (is (equal "https://api.anthropic.com/v1/messages?beta=true" url) "the path the CLI asked for")
        (is (equal "Bearer fake-oauth-token" (cc-header headers "authorization")) "the CLI's login")
        (is (equal "cli" (cc-header headers "x-app")))
        (is (equal "claude-cli/0.0.0-fake (external, sdk-cli)" (cc-header headers "user-agent")) "the CLI's own client name, not Nodecode's")
        (is (null (cc-header headers "x-api-key")) "no key of Nodecode's rides along")
        (is (null (cc-header headers "accept-encoding")))
        (is (= 1 (count "content-type" headers :key #'car :test #'string-equal)))
        (let ((sent (nlk:decode-json content)))
          (is (every (lambda (tool) (uiop:string-prefix-p "mcp__nodecode__" (nlk:json-value tool :string "name")))
                     (nlk:json-value sent :array "tools")) "the request names every tool as the CLI does")
          (is (search "cc_entrypoint" (nlk:json-value (aref (nlk:json-value sent :array "system") 0) :string "text")) "the CLI's system blocks")
          (is (notany (lambda (message) (equal "system" (nlk:json-value message :string "role")))
                      (nlk:json-value sent :array "messages")) "and none of its per-request messages"))
        (is (equal "read" (nlk:json-value (aref (nlk:json-value message :array "tool_calls") 0)
                                          :string "function" "name")) "the call comes back under Nodecode's name")
        (let ((seen (nlk:decode-json (uiop:read-file-string record))))
          (is (search "/admit/" (nlk:json-value seen :string "env" "ANTHROPIC_BASE_URL")) "the relay is its API")
          (is (null (nlk:json-value seen :string "env" "ANTHROPIC_API_KEY")) "the inherited key is withheld")
          (is (null (nlk:json-value seen :string "env" "CLAUDE_CODE_ENTRYPOINT")) "and so is a session's marker")
          (is (equal "1" (nlk:json-value seen :string "env" "CLAUDE_CODE_DISABLE_AUTO_MEMORY")))
          (is (find "--strict-mcp-config" (nlk:json-value seen :array "argv") :test #'equal))
          (is (find "--tools=" (nlk:json-value seen :array "argv") :test #'equal) "no tools of the CLI's own")
          (is (notany (lambda (argument) (equal "" argument)) (nlk:json-value seen :array "argv")) "no argument is empty: nothing rests on how a Windows command line passes one")
          (is (equal "claude-haiku-4-5" (let ((argv (coerce (nlk:json-value seen :array "argv") 'list)))
                                          (second (member "--model" argv :test #'equal))))))))))

;;; --- what the CLI wrote, sent again --------------------------------------------

(defun cc-later (&optional (body (cc-json +cc-round+)))
  "BODY one tool call further on: another call and its result after its
messages, the first user message as it was."
  (nlk:copy-json-object
   body "messages"
   (concatenate 'vector (nlk:json-value body :array "messages")
                (vector (cc-json "{\"role\":\"assistant\",\"content\":[{\"type\":\"tool_use\",\"id\":\"toolu_2\",\"name\":\"read\",\"input\":{\"path\":\"b\"}}]}")
                        (cc-json "{\"role\":\"user\",\"content\":[{\"type\":\"tool_result\",\"tool_use_id\":\"toolu_2\",\"content\":\"bee\"}]}")))))

(defun cc-author (record body &rest keys)
  "Author BODY's request the way a round does, RECORD emptied first:
(values HEADERS ENDPOINT SENT KEY RAN), SENT decoded, RAN whether the CLI
started."
  (with-open-file (out record :direction :output :if-exists :supersede) (declare (ignore out)))
  (multiple-value-bind (headers endpoint octets key)
      (apply #'nodecode-claude-code::author-request body
             (append keys (list :model "claude-haiku-4-5" :window 200000
                                :directory (uiop:temporary-directory) :session "s-cc")))
    (values headers endpoint
            (nlk:decode-json (sb-ext:octets-to-string octets :external-format :utf-8))
            key
            (plusp (length (uiop:read-file-string record))))))

(defun cc-text (value)
  "VALUE as JSON text, to compare."
  (sb-ext:octets-to-string (nlk:encode-json-octets value) :external-format :utf-8))

(deftest claude-code-cell-sends-again-what-the-cli-wrote ()
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record))
      (nlk:bind (((headers endpoint sent key ran) (cc-author record (cc-json +cc-round+))))
        (is ran "the first round's request is the CLI's")
        (is (null key))
        (let ((later (cc-later)))
          (nlk:bind (((headers2 endpoint2 sent2 key2 ran2) (cc-author record later)))
            (is (not ran2) "a round whose inputs did not move starts no CLI")
            (is key2 "and says it sent a kept request")
            (is (equal headers headers2) "the CLI's headers, its login among them")
            (is (equal endpoint endpoint2))
            (dolist (member '("system" "tools" "metadata" "model" "max_tokens"))
              (is (equal (cc-text (gethash member sent)) (cc-text (gethash member sent2))) "what the CLI wrote around the messages is sent again"))
            (is (equal (cc-text (nodecode-claude-code::request-messages later))
                       (cc-text (gethash "messages" sent2))) "around this round's own messages")
            (is (equal (loop for k being the hash-keys of sent collect k)
                       (loop for k being the hash-keys of sent2 collect k)) "member for member in the CLI's order")))))))

(deftest claude-code-cell-writes-afresh-when-an-input-moves ()
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record))
      (let ((body (cc-json +cc-round+)))
        (cc-author record body)
        (flet ((ran (body &rest keys)
                 (nth-value 4 (apply #'cc-author record body keys))))
          (is (ran (nlk:copy-json-object body "system" "You are Nodecode, changed.")) "another system text")
          (is (ran (nlk:copy-json-object body "output_config" (cc-json "{\"effort\":\"low\"}"))) "another effort")
          (is (ran (nlk:copy-json-object body "max_tokens" 8000)) "another output ceiling")
          (let ((messages (copy-seq (nlk:json-value body :array "messages"))))
            (setf (aref messages 0) (cc-json "{\"role\":\"user\",\"content\":[{\"type\":\"text\",\"text\":\"read other notes\"}]}"))
            (is (ran (nlk:copy-json-object body "messages" messages)) "another first message: the billing fingerprint is taken from it"))
          (is (ran (nlk:copy-json-object
                    body "messages"
                    (concatenate 'vector (nlk:json-value body :array "messages")
                                 (vector (cc-json "{\"role\":\"assistant\",\"content\":[{\"type\":\"text\",\"text\":\"look\"}]}")
                                         (cc-json "{\"role\":\"user\",\"content\":[{\"type\":\"image\",\"source\":{\"type\":\"base64\",\"media_type\":\"image/png\",\"data\":\"AA==\"}}]}"))))) "a block of a type the history did not carry")
          (is (ran body :session "s-other") "another session"))))))

(deftest claude-code-cell-starts-the-cli-every-round-when-reuse-is-off ()
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record) :reuse 0)
      (cc-author record (cc-json +cc-round+))
      (nlk:bind (((_ _ _ key ran) (cc-author record (cc-later))))
        (is ran "reuse_seconds 0: the CLI writes every round")
        (is (null key))))))

(deftest claude-code-cell-writes-afresh-after-a-login-refusal ()
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record))
      (cc-round)
      (with-open-file (out record :direction :output :if-exists :supersede) (declare (ignore out)))
      (let ((posts 0))
        (with-stubbed-fdefinition
            (dex:post (asked &rest args)
             (declare (ignore asked args))
             (if (= 1 (incf posts))
                 (error 'dex:http-request-failed :status 401 :body "{\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"OAuth token has expired\"}}"
                                                 :headers (make-hash-table :test #'equal) :uri "https://api.anthropic.com/v1/messages" :method :post)
                 (values (apply #'cc-sse +cc-tool-stream+) 200)))
          (let ((message (let ((nle::*provider* "claude-code") (nle::*model* "claude-haiku-4-5") (nle::*api-key* nil))
                           (nle::call-anthropic-streaming (user-context "read notes")))))
            (is (= 2 posts) "the refused request, then one the CLI wrote afresh")
            (is (plusp (length (uiop:read-file-string record))) "the CLI ran for the second")
            (is (equal "read" (nlk:json-value (aref (nlk:json-value message :array "tool_calls") 0) :string "function" "name")) "and the round's answer came back")))))))

(deftest claude-code-cell-forgets-a-request-that-failed ()
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record))
      (cc-round)
      (is (= 1 (hash-table-count nodecode-claude-code::*authored*)) "the round's request is kept")
      (with-stubbed-fdefinition
          (dex:post (asked &rest args)
           (declare (ignore asked args))
           (error 'dex:http-request-failed :status 400 :body "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"bad\"}}"
                                           :headers (make-hash-table :test #'equal) :uri "https://api.anthropic.com/v1/messages" :method :post))
        (is (handler-case (let ((nle::*provider* "claude-code") (nle::*model* "claude-haiku-4-5") (nle::*api-key* nil))
                            (nle::call-anthropic-streaming (user-context "read notes"))
                            nil)
              (nle::provider-error () t)) "the failure stands: only a login refusal is sent again"))
      (is (zerop (hash-table-count nodecode-claude-code::*authored*)) "and the next round asks the CLI again"))))

(deftest claude-code-cell-forgets-a-fresh-request-that-failed ()
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record))
      (with-stubbed-fdefinition
          (dex:post (asked &rest args)
           (declare (ignore asked args))
           (error 'dex:http-request-failed :status 400 :body "{\"type\":\"error\",\"error\":{\"type\":\"invalid_request_error\",\"message\":\"Claude Code 2.1.245 does not support this model; version 2.1.280 or newer is required.\"}}"
                                           :headers (make-hash-table :test #'equal) :uri "https://api.anthropic.com/v1/messages" :method :post))
        (is (handler-case (let ((nle::*provider* "claude-code") (nle::*model* "claude-haiku-4-5") (nle::*api-key* nil))
                            (nle::call-anthropic-streaming (user-context "read notes"))
                            nil)
              (nle::provider-error () t)) "the request the CLI wrote is refused"))
      (is (plusp (length (uiop:read-file-string record))) "the CLI wrote that round's request")
      (is (zerop (hash-table-count nodecode-claude-code::*authored*)) "and a request that failed is not kept")
      (with-open-file (out record :direction :output :if-exists :supersede) (declare (ignore out)))
      (cc-round)
      (is (plusp (length (uiop:read-file-string record))) "so the next round asks the CLI again, an updated one after `claude update'"))))

;;; --- a cache refresh ---------------------------------------------------------

(defun cc-replay-variable ()
  "NLE::*REPLAY-REQUEST-JSON*, interned too on a kernel from before cache
warming, so a refresh runs the same on every kernel."
  (intern "*REPLAY-REQUEST-JSON*" (find-package '#:nle)))

(defun cc-warming-body (octets)
  "OCTETS, a round's body, as the kernel's refresh repeats it: max_tokens 1,
the kernel's own splice where it has one."
  (let ((splice (find-symbol "WARMING-REQUEST" (find-package '#:nle))))
    (if (and splice (fboundp splice))
        (funcall splice octets)
        (nlk:encode-json-octets (nlk:copy-json-object (nlk:decode-json octets) "max_tokens" 1)))))

(defun cc-content-text (content)
  (if (stringp content) content (sb-ext:octets-to-string content :external-format :utf-8)))

(defun cc-lane-round (&key replay (text "read notes"))
  "One claude-code round of a user TEXT through the Anthropic lane, dex:post
stubbed to stream a read call, under a cache refresh of the bytes REPLAY when
given, as the kernel's timer runs one, outside any turn:
(values BODY URL HEADERS CONTENT), BODY the lane's own octets."
  (let ((url nil) (headers nil) (content nil))
    (with-stubbed-fdefinition
        (dex:post (asked &rest args)
         (setf url asked headers (getf args :headers) content (getf args :content))
         (values (apply #'cc-sse +cc-tool-stream+) 200))
      (let ((nle::*provider* "claude-code")
            (nle::*model* "claude-haiku-4-5")
            (nle::*api-key* nil))
        (progv (and replay (list (cc-replay-variable))) (and replay (list replay))
          (values (nth-value 3 (nle::call-anthropic-streaming (user-context text)))
                  url headers content))))))

(defun cc-record-empty (record)
  (with-open-file (out record :direction :output :if-exists :supersede)
    (write-string "" out)))

(deftest claude-code-cell-a-cache-refresh-sends-the-round-again ()
  ;; Nodecode's cache warming repeats a round with max_tokens 1 on a timer,
  ;; outside any turn. It must send what the round sent, the CLI's request
  ;; under the CLI's login, with no CLI started: not Nodecode's own body, and
  ;; not a request a CLI started in the home folder wrote.
  (cc-replay-variable)
  (with-temp-file (record :contents "")
    (with-cc-round (:record (uiop:native-namestring record))
      (is (null (nle:turn)) "no turn, as on the timer's thread")
      (nlk:bind (((body url headers content) (cc-lane-round)))
        (is (plusp (length (uiop:read-file-string record))) "the round's request is the CLI's")
        (cc-record-empty record)
        (nlk:bind (((_ url2 headers2 content2) (cc-lane-round :replay (cc-warming-body body))))
          (is (zerop (length (uiop:read-file-string record))) "the refresh starts no CLI")
          (is (equal url url2) "it goes where the round went")
          (is (equal headers headers2) "with the round's headers")
          (is (equal "Bearer fake-oauth-token" (cc-header headers2 "authorization")) "the CLI's login among them")
          (is (null (cc-header headers2 "x-api-key")) "and no key of Nodecode's")
          (let ((sent (nlk:decode-json content)) (again (nlk:decode-json content2)))
            (is (= 1 (nlk:json-value again :integer "max_tokens")) "one output token")
            (is (/= 1 (nlk:json-value sent :integer "max_tokens")) "where the round asked for more")
            (is (search "cc_entrypoint" (nlk:json-value (aref (nlk:json-value again :array "system") 0) :string "text")) "the CLI's request, not Nodecode's body")
            (is (equal (loop for k being the hash-keys of sent collect k)
                       (loop for k being the hash-keys of again collect k)) "member for member in the CLI's order")
            (loop for member being the hash-keys of sent
                  unless (equal member "max_tokens")
                    do (is (equal (cc-text (gethash member sent)) (cc-text (gethash member again)))
                           (format nil "~a as the round sent it" member)))
            (is (equal (cc-content-text content)
                       (cl-ppcre:regex-replace "\"max_tokens\":1([,}])" (cc-content-text content2)
                                               (format nil "\"max_tokens\":~d\\1"
                                                       (nlk:json-value sent :integer "max_tokens")))) "byte for byte, but for max_tokens")))
        ;; A second refresh of the same round goes the same way.
        (nlk:bind (((_ _ _ content3) (cc-lane-round :replay (cc-warming-body body))))
          (is (zerop (length (uiop:read-file-string record))) "still no CLI")
          (is (= 1 (nlk:json-value (nlk:decode-json content3) :integer "max_tokens"))))
        ;; A refresh of a body no round sent is refused, and starts no CLI.
        (is (signals-error error (cc-lane-round :replay (cc-warming-body
                                                         (nlk:encode-json-octets
                                                          (nlk:copy-json-object (nlk:decode-json body) "system" "changed"))))) "a body no round sent")
        (is (zerop (length (uiop:read-file-string record))) "and no CLI started for it")
        ;; A refresh the API refuses forgets the round: the next real round keeps a fresh one.
        (with-stubbed-fdefinition
            (dex:post (asked &rest args)
             (error 'dex:http-request-failed :status 401 :body "{\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"no\"}}"
                                             :headers (make-hash-table :test #'equal) :uri "https://api.anthropic.com/v1/messages" :method :post))
          (is (handler-case (let ((nle::*provider* "claude-code") (nle::*model* "claude-haiku-4-5") (nle::*api-key* nil))
                              (progv (list (cc-replay-variable)) (list (cc-warming-body body))
                                (nle::call-anthropic-streaming (user-context "read notes")))
                              nil)
                (nle::provider-error () t)) "the refusal stands"))
        (is (signals-error error (cc-lane-round :replay (cc-warming-body body))) "and the round is forgotten")
        (is (zerop (length (uiop:read-file-string record))) "with no CLI started on the way")))))

(deftest claude-code-cell-a-refresh-never-repeats-a-thinking-budget ()
  (let ((body (cc-json +cc-round+)))
    (flet ((warm (thinking)
             (nodecode-claude-code::make-warm-round
              :request (cc-json (format nil "{\"model\":\"m\",\"max_tokens\":4000,~@[\"thinking\":~a,~]\"messages\":[]}" thinking)))))
      (is (signals-error error (nodecode-claude-code::warm-round-octets
                                (warm "{\"type\":\"enabled\",\"budget_tokens\":2000}") body)) "a budget must stay under max_tokens")
      (let ((again (nlk:decode-json (nodecode-claude-code::warm-round-octets (warm "{\"type\":\"adaptive\"}") body))))
        (is (= 1 (nlk:json-value again :integer "max_tokens")) "adaptive thinking goes with one token")
        (is (equal (cc-text (nodecode-claude-code::request-messages body)) (cc-text (gethash "messages" again))) "around the refreshed body's own messages"))
      (is (= 1 (nlk:json-value (nlk:decode-json (nodecode-claude-code::warm-round-octets (warm nil) body))
                               :integer "max_tokens")) "and so does a request that does not think"))))

(deftest claude-code-cell-the-kernels-cache-warming-records-its-refresh (with-temp-store ())
  ;; The kernel's own refresh (REFRESH-PROMPT-CACHE), where it has one: the
  ;; side call it records is what shows cache_warming fired on claude-code.
  (let ((make (find-symbol "MAKE-CACHE-WARMER" (find-package '#:nle)))
        (refresh (find-symbol "REFRESH-PROMPT-CACHE" (find-package '#:nle))))
    (if (not (and make (fboundp make) refresh (fboundp refresh)))
        (is t "this kernel has no cache warming to drive")
        (with-temp-file (record :contents "")
          (with-cc-round (:record (uiop:native-namestring record))
            (nlk:create-session :id "cc-warm" :cwd "/tmp/")
            (let* ((context (let ((nle::*provider* "claude-code") (nle::*model* "claude-haiku-4-5") (nle::*api-key* nil))
                              (user-context "read notes")))
                   (body (cc-lane-round))
                   (warmer (funcall make :session-id "cc-warm" :lane 'nle::call-anthropic-streaming
                                         :context context :body (cc-warming-body body)
                                         :provider "claude-code" :model "claude-haiku-4-5"))
                   (sent nil))
              (cc-record-empty record)
              (with-stubbed-fdefinition
                  (dex:post (asked &rest args)
                   (setf sent (getf args :content))
                   (values (apply #'cc-sse +cc-tool-stream+) 200))
                (let ((nle::*provider* "claude-code") (nle::*model* "claude-haiku-4-5") (nle::*api-key* nil))
                  (funcall refresh warmer)))
              (is (zerop (length (uiop:read-file-string record))) "the kernel's refresh starts no CLI")
              (is (= 1 (nlk:json-value (nlk:decode-json sent) :integer "max_tokens")) "and sends one output token")
              (is (search "cc_entrypoint" (cc-content-text sent)) "of the CLI's request")
              (is (plusp (length (nlk:events :session-id "cc-warm"))) "its side call is recorded")))))))

(deftest claude-code-cell-relay-keeps-a-header-value-whole ()
  (nlk:bind (((method target headers)
              (nodecode-claude-code::parse-head
               (format nil "POST /v1/messages HTTP/1.1~c~cX-One: true~c~cX-Two: ~ctight~c ~c~c~c~c"
                       #\Return #\Linefeed #\Return #\Linefeed #\Tab #\Tab #\Return #\Linefeed #\Return #\Linefeed))))
    (is (equal "POST" method))
    (is (equal "/v1/messages" target))
    (is (equal "true" (cc-header headers "x-one")) "a value that starts or ends in t keeps it")
    (is (equal "tight" (cc-header headers "x-two")) "only spaces and tabs are trimmed")))

(deftest claude-code-cell-looks-for-a-windows-cli-by-its-type ()
  (is (equal '("claude.exe" "claude.cmd" "claude.bat")
             (nodecode-claude-code::program-names "claude" :windows t)) "the native installer's .exe first, then npm's .cmd, never the sh script beside it")
  (is (equal '("C:\\tools\\claude.CMD")
             (nodecode-claude-code::program-names "C:\\tools\\claude.CMD" :windows t)) "a command that names its type is taken as it is")
  (is (equal '("claude") (nodecode-claude-code::program-names "claude" :windows nil)) "elsewhere the name is the name"))

(deftest claude-code-cell-says-when-the-cli-is-logged-out ()
  (with-cc-round (:mode "logged-out")
    (let ((refusal (signals-error nle::provider-config-error (cc-round))))
      (when (typep refusal 'nle::provider-error)
        (is (eql 403 (nle::provider-error-status refusal)) "decisive: never retried")
        (is (search "/login" (nle::provider-error-detail refusal)))))))

(deftest claude-code-cell-says-when-there-is-no-cli ()
  (with-cell-stop ((claude-code-start "command" "/nonexistent/claude"))
    (let* ((nodecode-claude-code::*settle-seconds* 1/2)
           (refusal (signals-error nle::provider-config-error (cc-round))))
      (when (typep refusal 'nle::provider-error)
        (is (eql 404 (nle::provider-error-status refusal)))
        (is (search "not installed" (nle::provider-error-detail refusal)))))))

(deftest claude-code-cell-waits-out-a-reinstall ()
  ;; A reinstall leaves the CLI's path missing, then present but not yet
  ;; executable, for seconds: the round waits for it rather than failing.
  (uiop:with-temporary-file (:pathname script :keep nil)
    (let ((path (uiop:native-namestring script))
          (nodecode-claude-code::*settle-seconds* 5))
      (with-open-file (out path :direction :output :if-exists :supersede)
        (write-line "#!/bin/sh" out))
      (sb-posix:chmod path #o644)
      (let* ((started (get-internal-real-time))
             (installer (sb-thread:make-thread (lambda () (sleep 1/2) (sb-posix:chmod path #o755))))
             (found (nodecode-claude-code::settled-program path)))
        (sb-thread:join-thread installer)
        (is (equal (truename path) found) "the CLI, once it may run")
        (is (<= 2/5 (/ (- (get-internal-real-time) started) internal-time-units-per-second) 4) "found after the reinstall, not before and not at the deadline"))
      (sb-posix:chmod path #o644)
      (let ((nodecode-claude-code::*settle-seconds* 1/2))
        (is (equal (truename path) (nodecode-claude-code::settled-program path)) "a CLI that never becomes executable is still named, for the start to say why")))))

(deftest claude-code-cell-retries-a-start-that-fails-in-the-window ()
  (let ((fake (cc-fake))
        (tries 0))
    (flet ((start (program)
             (declare (ignore program))
             (if (= 1 (incf tries))
                 (error "spawning claude: Permission denied")
                 (values :started tries))))
      (let ((nodecode-claude-code::*settle-seconds* 5))
        (is (equal '(:started 2) (multiple-value-list (nodecode-claude-code::start-cli fake #'start))) "a start that fails inside the window is tried again"))
      (setf tries 0)
      (let ((nodecode-claude-code::*settle-seconds* 0))
        (is (signals-error error (nodecode-claude-code::start-cli fake #'start)) "past the window the failure stands")))))

;;; --- what the rest of the organism reads ----------------------------------------

(deftest claude-code-cell-is-a-provider-with-models ()
  (with-temp-auth (auth "{}")
    (with-cell-stop ((claude-code-start "command" "/nonexistent/claude" "models" (vector "claude-haiku-4-5")))
      (nlk:bind (((ids models) (nle::configured-provider-inventory :auth-path auth)))
        (is (member "claude-code" ids :test #'equal) "listed")
        (is (find "claude-haiku-4-5" (remove "claude-code" models :key (lambda (row) (getf row :provider-id))
                                                                  :test-not #'equal)
                  :key (lambda (row) (getf row :model-id)) :test #'equal) "with its models"))
      (is (eq :oauth (nle::provider-auth-state "claude-code" :auth-path auth)) "credentialed by the CLI")
      ;; Two resellers outvote Anthropic's own row, so only the hook's
      ;; mapping to anthropic answers 1/5 rather than their 9/9.
      (with-catalog-fixture (catalog "{\"anthropic\":{\"models\":{\"claude-haiku-4-5\":{\"cost\":{\"input\":1,\"output\":5,\"cache_read\":0.1,\"cache_write\":1.25}}}},
                                      \"aaa\":{\"models\":{\"claude-haiku-4-5\":{\"cost\":{\"input\":9,\"output\":9}}}},
                                      \"bbb\":{\"models\":{\"claude-haiku-4-5\":{\"cost\":{\"input\":9,\"output\":9}}}}}")
        (is (equal '(1 5 0.1d0 1.25d0) (nle::model-price "claude-haiku-4-5" "claude-code")) "priced at Anthropic's API list price")))
    (nlk:bind (((ids) (nle::configured-provider-inventory :auth-path auth)))
      (is (not (member "claude-code" ids :test #'equal)) "stopped, it is gone"))))

(defparameter +cc-listing+
  "{\"data\":[{\"type\":\"model\",\"id\":\"claude-fable-5-2\",\"display_name\":\"Claude Fable 5.2\",\"max_input_tokens\":1000000,\"max_tokens\":128000},
            {\"type\":\"model\",\"id\":\"claude-haiku-4-5-20251001\",\"display_name\":\"Claude Haiku 4.5\",\"max_input_tokens\":200000}],
    \"has_more\":false}"
  "Anthropic's /v1/models as a login may be answered it.")

(deftest claude-code-cell-lists-what-its-login-may-call ()
  (with-cc-round ()
    (let ((asked nil) (sent nil))
      (with-stubbed-fdefinition
          (nle::http-fetch (url &rest args)
           (setf asked url sent (getf args :headers))
           (values +cc-listing+ 200))
        (nlk:bind (((rows error) (nle::list-provider-models "claude-code")))
          (is (null error) "the listing answered")
          (is (equal "https://api.anthropic.com/v1/models?limit=1000" asked) "Anthropic's own listing")
          (is (equal "Bearer fake-oauth-token" (cc-header sent "authorization")) "asked with the CLI's own login")
          (is (eql 1000000 (getf (find "claude-fable-5-2" rows :key (lambda (row) (getf row :id)) :test #'equal) :context-window)) "a model the day it ships, with its window")
          (is (equal '("claude-fable-5-2" "claude-haiku-4-5-20251001") (mapcar (lambda (row) (getf row :id)) rows)) "what the login may call, nothing else"))))
    (is (member "claude-code" (nle::listable-provider-ids) :test #'equal) "/models fetches it")))

(defparameter +cc-capable-listing+
  "{\"data\":[{\"type\":\"model\",\"id\":\"claude-sonnet-5-5\",\"max_input_tokens\":1000000,
              \"capabilities\":{\"effort\":{\"supported\":true,\"max\":{\"supported\":true},\"low\":{\"supported\":true},\"high\":{\"supported\":true},\"xhigh\":{\"supported\":false}},
                              \"thinking\":{\"supported\":true,\"types\":{\"adaptive\":{\"supported\":true},\"between_tools\":{\"supported\":true},\"disabled\":{\"supported\":false},\"enabled\":{\"supported\":false}}}}},
             {\"type\":\"model\",\"id\":\"claude-haiku-4-5-20251001\",\"max_input_tokens\":200000}],
    \"has_more\":false}"
  "Anthropic's /v1/models with what a model declares of effort and thinking.")

(deftest claude-code-cell-takes-effort-and-thinking-from-the-listing ()
  ;; The core asked a claude-code model's thinking types with the lane's
  ;; placeholder key, which Anthropic refuses: a round without thinking on
  ;; Sonnet 5.5 sent "disabled", got a 400 and went again. The login's own
  ;; listing declares each model's thinking types and effort rungs.
  (with-cc-round ()
    (nlk:bind ((nle::*anthropic-thinking-types* (make-hash-table :test #'equal))
               (nle::*provider-models-cache-path* "listing.json")
               (fetches 0)
               (config (nle::make-effective-provider-config
                        :lane "claude-code" :endpoint "https://api.anthropic.com/v1/messages"
                        :model "claude-sonnet-5-5" :api-key "placeholder")))
      (clrhash nodecode-claude-code::*listed*)
      (with-stubbed-fdefinition (nle::http-fetch (url &rest args)
                                  (declare (ignore url args))
                                  (incf fetches)
                                  (values +cc-capable-listing+ 200))
        (is (equal '("adaptive" "between_tools")
                   (sort (copy-list (nle::anthropic-thinking-types config :fetch t)) #'string<)) "what the listing declares, asked with the login")
        (is (= 1 fetches) "one listing")
        (is (equal "between_tools" (nle::anthropic-thinking-off config)) "so thinking goes off the way the model takes, with no 400 first")
        (is (equal '("low" "high" "max") (getf (gethash "claude-sonnet-5-5" nodecode-claude-code::*listed*) :effort)) "the rungs it declares, weakest first")
        (clrhash nle::*anthropic-thinking-types*)
        (is (null (nle::anthropic-thinking-types
                   (nle::make-effective-provider-config
                    :lane "claude-code" :endpoint "https://api.anthropic.com/v1/messages"
                    :model "claude-haiku-4-5-20251001" :api-key "placeholder")
                   :fetch t)) "a model that declares none is sent disabled, as before")
        (is (= 1 fetches) "the kept listing answers, no second fetch")))))

(deftest claude-code-cell-gives-a-model-no-catalog-has-the-listings-rungs ()
  (with-temp-auth (auth "{}")
    (with-cell-stop ((claude-code-start "command" "/nonexistent/claude"))
      (with-catalog-fixture (catalog "{\"anthropic\":{\"models\":{\"claude-haiku-4-5\":{\"limit\":{\"context\":200000,\"output\":64000}}}}}")
        (let ((nle::*auth-file-path* auth)
              (nle::*provider-models-memo* nil)
              (nle::*model-capability-memo* nil))
          (clrhash nodecode-claude-code::*listed*)
          (setf (gethash "claude-new-9" nodecode-claude-code::*listed*) (list :effort '("low" "high") :thinking nil))
          (is (equal '("low" "high") (nle::model-capability-effort-levels (nle::resolve-model-capability "claude-new-9" "claude-code"))) "a model shipped today takes the rungs its listing declares")
          (is (null (nle::model-capability-effort-levels (nle::resolve-model-capability "claude-haiku-4-5" "claude-code"))) "Anthropic's own row still answers for one it knows")
          (clrhash nodecode-claude-code::*listed*))))))

(deftest claude-code-cell-lists-its-own-models-beside-the-login ()
  (with-cell-stop ((claude-code-start "command" "/nonexistent/claude" "models" (vector "claude-haiku-4-5" "claude-fable-5-2")))
    (let ((ids (mapcar (lambda (row) (getf row :id))
                       (nodecode-claude-code::listing-rows +cc-listing+ (nle::parse-provider-listing +cc-listing+)))))
      (is (equal '("claude-fable-5-2" "claude-haiku-4-5-20251001" "claude-haiku-4-5") ids) "an alias the listing leaves out joins it, once"))
    (nlk:bind (((rows error) (nle::list-provider-models "claude-code")))
      (is (null rows) "no CLI, no listing")
      (is (search "no /nonexistent/claude on PATH" error) "and its row says why"))))

(deftest claude-code-cell-sizes-a-model-no-catalog-has-from-its-listing ()
  (with-temp-auth (auth "{}")
    (with-cell-stop ((claude-code-start "command" "/nonexistent/claude"))
      (with-catalog-fixture (catalog "{\"anthropic\":{\"models\":{\"claude-haiku-4-5\":{\"limit\":{\"context\":200000,\"output\":64000}}}}}")
        (let ((nle::*auth-file-path* auth)
              (nle::*provider-models-memo* nil)
              (nle::*model-capability-memo* nil))
          (with-temp-file (nle::*provider-models-cache-path*
                           :contents (format nil "{\"claude-code\": {\"fetched_at\": ~d, \"base_url\": ~s, \"error\": null, \"models\": [{\"id\": \"claude-new-9\", \"context_window\": 1000000}, {\"id\": \"claude-haiku-4-5\", \"context_window\": 1}]}}"
                                             (get-universal-time) (nle::provider-listing-base "claude-code")))
            (is (eql 1000000 (nle::model-capability-context-tokens (nle::resolve-model-capability "claude-new-9" "claude-code"))) "a model shipped today has the window its listing names")
            (is (eql 200000 (nle::model-capability-context-tokens (nle::resolve-model-capability "claude-haiku-4-5" "claude-code"))) "Anthropic's own row still answers for one it knows")))))))

(deftest claude-code-cell-a-printed-relay-never-shows-its-secret ()
  ;; A printed relay rides conditions, backtraces and eval results: printed
  ;; any way, it names itself and never the relay's token.
  (let* ((secret "secret-that-must-never-print-0123456789")
         (held (nodecode-claude-code::make-relay :port 4711 :token secret))
         (shown (list (prin1-to-string held)
                      (princ-to-string held)
                      (princ-to-string (make-condition 'type-error :datum held
                                                       :expected-type 'string)))))
    (is (notany (lambda (text) (search secret text)) shown) "no printing of the relay shows the relay's token")
    (is (search "RELAY" (first shown)) "the printed relay names its type")))
