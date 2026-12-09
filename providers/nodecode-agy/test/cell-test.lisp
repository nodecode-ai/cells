;;;; cell-test.lisp --- nodecode-agy tests against a scripted ACP server.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Exercises lifecycle, config validation, ACP + loopback MCP tool round-trips,
;;;; image handoff, side-call isolation, history trimming, /agy dialog, and
;;;; the workspace PreToolUse gate completely offline with test/fake-agy.py.

(in-package #:nodecode.test)

(define-test-slice "agy" "AGY-CELL-" :start nodecode-agy::start-cell)

(define-cell-lifecycle-tests "agy"
  (:hooks 'nle::models-catalog-table :credential 'nle::configured-provider-inventory
          'nle::model-price 'nle::complete)
  (:refused ("command" "")
            ("arguments" #(123))
            ("allow_builtin" #(456))
            ("idle_seconds" 10)
            ("handoff_seconds" 5)
            ("handoff_seconds" 176)))

(defun agy-fake-path ()
  (namestring (asdf:system-relative-pathname "nodecode-agy" "test/fake-agy.py")))

(defun agy-read-log (path)
  (when (probe-file path)
    (loop for line in (uiop:read-file-lines path)
          when (plusp (length (string-trim '(#\Space #\Tab #\Return) line)))
            collect (nlk:decode-json line))))

(defmacro with-agy-cell ((log-var &key (allow-builtin #("search_web" "update_steps"))) &body body)
  (let ((home (gensym "HOME"))
        (cfg (gensym "CFG")))
    `(with-temp-workspace (,home)
       (let* ((,log-var (merge-pathnames "fake-agy.jsonl" ,home))
              (nlk:*home* ,home)
              (,cfg (nlk:json-object
                     "agy" (nlk:json-object
                            "command" (agy-fake-path)
                            "arguments" (vector "--log" (namestring ,log-var))
                            "allow_builtin" ,allow-builtin
                            "idle_seconds" 30
                            "handoff_seconds" 15))))
         (declare (ignorable ,log-var))
         (unwind-protect
              (progn
                (nodecode-agy::start-cell ,cfg)
                ,@body)
           (ignore-errors (nodecode-agy::stop-cell)))))))

(defun agy-test-context (session-id model effort messages &key (system "You are Nodecode.") (tools #()))
  (let ((pc (nle::make-effective-provider-config
             :provider "agy" :lane "agy" :endpoint "acp://agy" :api-key ""
             :model model :reasoning-effort effort)))
    (nle::make-compiled-turn-context
     :session-id session-id
     :provider-config pc
     :system-prompt system
     :messages (coerce messages 'vector)
     :tools tools)))

(defun agy-eval-tool ()
  (nlk:json-object
   "type" "function"
   "function" (nlk:json-object
               "name" "eval"
               "description" "Evaluate a Common Lisp form."
               "parameters" (nlk:json-object
                             "type" "object"
                             "properties" (nlk:json-object "form" (nlk:json-object "type" "string"))
                             "required" #("form")))))

(deftest agy-cell-round-learns-roster-and-drops-prompt-counts ()
  (with-agy-cell (log)
    (let* ((msgs (list (nlk:json-object "role" "user" "content" "hello world")))
           (ctx (agy-test-context "sess-1" "gemini-4-neon" "xhigh" msgs))
           (text-chunks '())
           (thought-chunks '()))
      (multiple-value-bind (message usage finish)
          (nodecode-agy::stream-round
           ctx
           :on-part (lambda (part)
                      (case (nle::stream-part-kind part)
                        (:text-delta (push part text-chunks))
                        (:reasoning-delta (push part thought-chunks)))))
        (is (equal "stop" finish) "round ends cleanly on end_turn")
        (is (search "hello world" (nlk:json-value message :string "content")) "answer text returned")
        (is (search "thinking on gemini-4-neon" (nlk:json-value message :string "reasoning_content")) "thought returned")
        (is (plusp (length text-chunks)) "text streamed")
        (is (plusp (length thought-chunks)) "reasoning streamed")
        (is (eql 19 (nle::provider-usage-output-tokens usage)) "output tokens kept")
        (is (null (nle::provider-usage-input-tokens usage)) "turn-summed prompt tokens omitted")
        (is (assoc "fake-custom-model" nodecode-agy::*roster* :test #'string=) "roster updated from session/new")
        (let ((events (agy-read-log log)))
          (is (find "session/new" events :key (lambda (e) (nlk:json-value e :string "method")) :test #'equal) "session/new called")
          (is (some (lambda (e)
                      (and (equal "session/set_config_option" (nlk:json-value e :string "method"))
                           (equal "thought_level" (nlk:json-value e :string "configId"))
                           (equal "xhigh" (nlk:json-value e :string "value"))))
                    events) "xhigh effort applied"))))))

(deftest agy-cell-mcp-tool-round-trip-and-resume ()
  (with-agy-cell (log)
    (let* ((u1 (nlk:json-object "role" "user" "content" "tool please"))
           (ctx1 (agy-test-context "sess-tool" "gemini-4-neon" "high" (list u1)
                                   :tools (vector (agy-eval-tool)))))
      (multiple-value-bind (msg1 usage1 finish1)
          (nodecode-agy::stream-round ctx1 :on-part (lambda (&rest _) (declare (ignore _))))
        (declare (ignore usage1))
        (is (equal "tool_calls" finish1) "first round ends on held MCP tool call")
        (let* ((calls (nlk:json-value msg1 :array "tool_calls"))
               (call (and (plusp (length calls)) (aref calls 0)))
               (call-id (and call (nlk:json-value call :string "id")))
               (tool-name (and call (nlk:json-value call :string "function" "name"))))
          (is (equal "eval" tool-name) "eval tool call surfaced to nodecode")
          (let* ((events (agy-read-log log))
                 (listed (find "tools/list" events :key (lambda (e) (nlk:json-value e :string "mcp")) :test #'equal))
                 (new (find "session/new" events :key (lambda (e) (nlk:json-value e :string "method")) :test #'equal))
                 (eager-tools (and listed (nlk:json-value listed :array "eager")))
                 (eager-servers (and new (nlk:json-value new :array "eagerMcpServers"))))
            (is (find "eval" eager-tools :test #'equal) "eval declared eagerly, not behind call_mcp_tool")
            (is (equalp #("nodecode") eager-servers) "session/new names nodecode eager"))
          (let* ((tr (nlk:json-object "role" "tool" "tool_call_id" call-id "content" "42"))
                 (ctx2 (agy-test-context "sess-tool" "gemini-4-neon" "high" (list u1 msg1 tr)
                                         :tools (vector (agy-eval-tool)))))
            (multiple-value-bind (msg2 usage2 finish2)
                (nodecode-agy::stream-round ctx2 :on-part (lambda (&rest _) (declare (ignore _))))
              (declare (ignore usage2))
              (is (equal "stop" finish2) "second round finishes after MCP answer")
              (is (equal "tool returned: 42" (nlk:json-value msg2 :string "content")) "tool result flowed back into same agy turn")
              ;; Restart agy process and confirm the next round resumes the saved session.
              (nodecode-agy::stop-agent)
              (let* ((ctx3 (agy-test-context "sess-tool" "gemini-4-neon" "high"
                                             (list u1 msg1 tr msg2 (nlk:json-object "role" "user" "content" "after restart")))))
                (multiple-value-bind (msg3 _ finish3)
                    (nodecode-agy::stream-round ctx3 :on-part (lambda (&rest _) (declare (ignore _))))
                  (declare (ignore _))
                  (is (equal "stop" finish3) "post-restart turn completes")
                  (is (search "after restart" (nlk:json-value msg3 :string "content")) "answer returned after resume")
                  (let* ((resume (find "session/resume" (agy-read-log log)
                                       :key (lambda (e) (nlk:json-value e :string "method")) :test #'equal))
                         (eager-servers (and resume (nlk:json-value resume :array "eagerMcpServers"))))
                    (is resume "saved session resumed after restart")
                    (is (equalp #("nodecode") eager-servers) "session/resume names nodecode eager")))))))))))

(deftest agy-cell-image-handoff-delivers-pixels-as-next-prompt ()
  (with-agy-cell (log)
    (let* ((u1 (nlk:json-object "role" "user" "content" "image please"))
           (ctx1 (agy-test-context "sess-img" "gemini-4-neon" "low" (list u1)
                                   :tools (vector (agy-eval-tool)))))
      (multiple-value-bind (msg1 _ finish1)
          (nodecode-agy::stream-round ctx1 :on-part (lambda (&rest _) (declare (ignore _))))
        (declare (ignore _))
        (is (equal "tool_calls" finish1) "image tool requested")
        (let* ((call-id (nlk:json-value (aref (nlk:json-value msg1 :array "tool_calls") 0) :string "id"))
               (img-part (nlk:json-object "type" "image_url"
                                          "image_url" (nlk:json-object "url" "data:image/png;base64,iVBORw0KGgo=")))
               (txt-part (nlk:json-object "type" "text" "text" "screenshot attached"))
               (tr (nlk:json-object "role" "tool" "tool_call_id" call-id "content" (vector txt-part img-part)))
               (ctx2 (agy-test-context "sess-img" "gemini-4-neon" "low" (list u1 msg1 tr)
                                       :tools (vector (agy-eval-tool)))))
          (multiple-value-bind (msg2 _ finish2)
              (nodecode-agy::stream-round ctx2 :on-part (lambda (&rest _) (declare (ignore _))))
            (declare (ignore _))
            (is (equal "stop" finish2) "image prompt finished")
            (is (equal "saw 1 image(s) with mime image/png" (nlk:json-value msg2 :string "content")) "image pixels delivered on follow-up ACP prompt")
            (is (some (lambda (e) (equal "image-handoff" (nlk:json-value e :string "mcp")))
                      (agy-read-log log)) "MCP tool call received image handoff text")))))))

(deftest agy-cell-side-call-uses-ephemeral-session ()
  (with-agy-cell (log)
    (let ((ctx-main (agy-test-context "sess-shared" "gemini-4-neon" "low"
                                      (list (nlk:json-object "role" "user" "content" "main message"))))
          (ctx-side (agy-test-context "sess-shared" "gemini-4-carbon" "low"
                                      (list (nlk:json-object "role" "user" "content" "side title")))))
      (nodecode-agy::stream-round ctx-main :on-part (lambda (&rest _) (declare (ignore _))))
      (let ((nodecode-agy::*side-call* t))
        (multiple-value-bind (msg _ finish)
            (nodecode-agy::stream-round ctx-side :on-part (lambda (&rest _) (declare (ignore _))))
          (declare (ignore _))
          (is (equal "stop" finish) "side call finished")
          (is (search "side title" (nlk:json-value msg :string "content")) "side call answered")))
      (let* ((events (agy-read-log log))
             (news (remove-if-not (lambda (e) (equal "session/new" (nlk:json-value e :string "method"))) events))
             (closes (remove-if-not (lambda (e) (equal "session/close" (nlk:json-value e :string "method"))) events)))
        (is (= 2 (length news)) "side call opened its own agy session")
        (is (= 1 (length closes)) "ephemeral side-call session closed after finishing")))))

(deftest agy-cell-history-cap-preserves-newest-message ()
  (with-agy-cell (log)
    (let* ((huge (make-string 220000 :initial-element #\a))
           (msgs (list (nlk:json-object "role" "user" "content" huge)
                       (nlk:json-object "role" "assistant" "content" "ok")
                       (nlk:json-object "role" "user" "content" "HISTORY-MARKER-END")))
           (ctx (agy-test-context "sess-cap" "gemini-4-neon" "low" msgs)))
      (multiple-value-bind (msg _ finish)
          (nodecode-agy::stream-round ctx :on-part (lambda (&rest _) (declare (ignore _))))
        (declare (ignore _))
        (is (equal "stop" finish) "capped prompt finished")
        (is (search "tail=HISTORY-MARKER-END" (nlk:json-value msg :string "content")) "newest user message survived history trimming")))))

(deftest agy-cell-pretooluse-gate-allows-mcp-and-configured-builtins-only ()
  (with-agy-cell (log :allow-builtin #("search_web" "has'quote"))
    (let* ((ws (nodecode-agy::ensure-workspace))
           (agents (merge-pathnames ".agents/" ws))
           (gate (merge-pathnames "gate.py" agents))
           (hooks-text (uiop:read-file-string (merge-pathnames "hooks.json" agents))))
      (is (not (search "has'quote" hooks-text)) "allow_builtin never interpolated into hooks.json command")
      (flet ((run-gate (tool-name)
               (let ((out (uiop:run-program
                           (list (or (nodecode-agy::find-python-command) "python3") (namestring gate))
                           :input (make-string-input-stream
                                   (nlk:encode-json-object (nlk:json-object "toolCall" (nlk:json-object "name" tool-name))))
                           :output :string)))
                 (nlk:decode-json out))))
        (is (equal "allow" (nlk:json-value (run-gate "mcp_nodecode_abc_eval") :string "decision")) "mcp_nodecode_* allowed")
        (is (equal "allow" (nlk:json-value (run-gate "search_web") :string "decision")) "configured built-in allowed")
        (is (equal "allow" (nlk:json-value (run-gate "has'quote") :string "decision")) "special-char built-in allowed safely via allowed.json")
        (is (equal "deny" (nlk:json-value (run-gate "run_command") :string "decision")) "unlisted built-in denied")))))

(deftest agy-cell-command-dialog-and-reset ()
  (with-agy-cell (log)
    (multiple-value-bind (text dialog) (nodecode-agy::agy-command "" "sess-cmd")
      (is (search "agy acp" text) "bare /agy reports status")
      (is (and (listp dialog) (equal "Antigravity (agy)" (getf dialog :title))) "bare /agy returns interactive dialog"))
    (is (search "no agy conversation" (nodecode-agy::agy-command "reset" "sess-cmd")) "reset on unused session")
    (is (search "agy stopped" (nodecode-agy::agy-command "restart" "sess-cmd")) "restart answers cleanly")))
