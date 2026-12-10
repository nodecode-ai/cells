;;;; gateway-test.lisp --- table-driven tests over the pure Discord reducer.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Mirrored from the Zig-era pack's gateway.ts semantics: HELLO drives
;;;; identify vs resume, a missed ack reconnects, INVALID_SESSION honors its
;;;; d flag, both close tables hold, READY captures resume identity, and
;;;; sequence numbers track.

(in-package #:nodecode.test)

(nlk:access (next ncd::dgw-session))

(defun dgw-reduce (session json &key (token "t") (intents 1) resume)
  "REDUCE-GATEWAY-PAYLOAD over one frame written as a JSON literal."
  ;; TOKEN and INTENTS reach only the identify payload, so every row that is
  ;; not about identifying leaves them at their defaults.
  (ncd:reduce-gateway-payload session (cell-json json) token intents
                              resume))

(defun dgw-dispatch (event d-json)
  "The gateway dispatch of EVENT whose d object is D-JSON — the envelope
around it is the same every time."
  (cell-json (format nil "{\"op\": 0, \"t\": \"~a\", \"d\": ~a}" event d-json)))

(defun dgw-message (d-json &rest keys)
  "The candidate ROUTE-DISCORD-MESSAGE derives from the MESSAGE_CREATE
dispatch whose d object is D-JSON. KEYS reach the router as they are."
  (apply #'ncd:route-discord-message (dgw-dispatch "MESSAGE_CREATE" d-json) keys))

(defun dgw-d (id content &key (channel "c1") (guild "g1") (author "u1") user-name bot (fields ""))
  "The d object of message ID saying CONTENT in GUILD's CHANNEL from user AUTHOR, as JSON:
USER-NAME the author's username, BOT the author's bot flag as JSON text, and FIELDS the object's
other members, each followed by a comma. A NIL GUILD is a direct message, a NIL CONTENT none said."
  (format nil "{~a\"id\": ~s, \"channel_id\": ~s, ~@[\"guild_id\": ~s, ~]~@[\"content\": ~s, ~]~
               \"author\": {\"id\": ~s~@[, \"username\": ~s~]~@[, \"bot\": ~a~]}}"
          fields id channel guild content author user-name bot))

(defun dgw-said (id content &rest keys &key bot-user-id &allow-other-keys)
  "DGW-MESSAGE over the DGW-D of message ID saying CONTENT under the rest of KEYS; BOT-USER-ID
reaches the router."
  (dgw-message (apply #'dgw-d id content :allow-other-keys t keys) :bot-user-id bot-user-id))

(defun dgw-ready-session ()
  "A session that has identified: resumable."
  (ncd:make-dgw-session :connection "ready" :sequence 42
                        :session-id "sess-1"
                        :resume-gateway-url "wss://resume.example/"))

(deftest channel-discord-hello-identifies (multiple-value-bind (session actions))
  (dgw-reduce (ncd:initial-gateway-session)
              "{\"op\": 10, \"d\": {\"heartbeat_interval\": 41250}}"
              :token "tok-abc" :intents 46593)
  (is (equal "identifying" (ncd:dgw-session-connection session)))
  (is-shape actions (length = 2) (first '(:start-heartbeat 41250)))
  (is (eq :send (first (second actions))))
  (is-shape (second (second actions)) ("op" = 2 "HELLO without resume identifies")
    ((:string "d" "token") "tok-abc") ((:integer "d" "intents") = 46593)
    ((:integer "d" "large_threshold") = 50) ((:string "d" "properties" "os") "nodecode")))

(deftest channel-discord-hello-resumes-when-requested ()
  (multiple-value-bind (session actions)
      (dgw-reduce (dgw-ready-session)
                  "{\"op\": 10, \"d\": {\"heartbeat_interval\": 1000}}"
                  :token "tok-abc" :resume t)
    (is (equal "resuming" (ncd:dgw-session-connection session)))
    (let ((payload (second (second actions))))
      (is-shape payload ("op" = 6 "resumable session resumes") ((:string "d" "session_id") "sess-1")
        ((:integer "d" "seq") = 42))))
  ;; Resume requested but nothing to resume: identify.
  (multiple-value-bind (session actions)
      (dgw-reduce (ncd:initial-gateway-session)
                  "{\"op\": 10, \"d\": {\"heartbeat_interval\": 1000}}"
                  :token "tok-abc" :resume t)
    (is (equal "identifying" (ncd:dgw-session-connection session)))
    (is (= 2 (gethash "op" (second (second actions)))))))

(deftest channel-discord-heartbeat-tick ()
  ;; An acked session heartbeats once the interval is up, and arms the ack
  ;; flag; before it, nothing is due.
  (is (null (ncd:heartbeat-tick (dgw-ready-session) 40000 41250)))
  (is-values (session action) (ncd:heartbeat-tick (dgw-ready-session) 41250 41250)
    ((ncd:dgw-session-last-heartbeat-ack session) not) ((first action) eq :send)
    ((gethash "op" (second action)) = 1) ((gethash "d" (second action)) = 42))
  ;; An ack that has not come 15 s after the beat is a dead socket: it
  ;; reconnects with resume then, not a whole interval later.
  (let ((unacked (ncd:make-dgw-session :sequence 42 :session-id "sess-1"
                                       :last-heartbeat-ack nil)))
    (is (null (ncd:heartbeat-tick unacked 14000 41250)))
    (is-values (session action) (ncd:heartbeat-tick unacked 15000 41250)
      ((ncd:dgw-session-connection session) "reconnecting")
      (action '(:reconnect t "heartbeat_ack_timeout"))))
  ;; Ack restores the flag.
  (is-values (session actions)
      (dgw-reduce (ncd:make-dgw-session :last-heartbeat-ack nil) "{\"op\": 11}")
    (actions null) ((ncd:dgw-session-last-heartbeat-ack session) is)))

(deftest channel-discord-reconnect-and-invalid-session ()
  (is-values (session actions) (dgw-reduce (dgw-ready-session) "{\"op\": 7}")
    ((ncd:dgw-session-connection session) "reconnecting")
    (actions '((:reconnect t "discord_gateway_reconnect"))))
  ;; INVALID_SESSION d:true keeps resume identity.
  (is-values (session actions) (dgw-reduce (dgw-ready-session) "{\"op\": 9, \"d\": true}")
    ((ncd:dgw-session-session-id session) "sess-1")
    (actions '((:reconnect t "discord_gateway_invalid_session"))))
  ;; INVALID_SESSION d:false resets it.
  (is-values (session actions) (dgw-reduce (dgw-ready-session) "{\"op\": 9, \"d\": false}")
    ((ncd:dgw-session-session-id session) null) ((ncd:dgw-session-sequence session) null)
    (actions '((:reconnect nil "discord_gateway_invalid_session")))))

(deftest channel-discord-ready-captures-resume-identity (multiple-value-bind (session actions))
  (dgw-reduce (ncd:initial-gateway-session)
              "{\"op\": 0, \"t\": \"READY\", \"s\": 1,
                    \"d\": {\"session_id\": \"sess-9\",
                            \"resume_gateway_url\":
                            \"wss://resume.example/\"}}")
  (is-shape session (ncd:dgw-session-connection "ready") (ncd:dgw-session-session-id "sess-9")
    (ncd:dgw-session-resume-gateway-url "wss://resume.example/")
    (ncd:dgw-session-sequence = 1 "sequence tracks from s"))
  (is (equal '(:ready "sess-9" nil) (first actions)))
  (is (eq :dispatch (first (second actions)))))

(deftest channel-discord-resumed-is-connected-again ()
  ;; A resume is connected again: the lap sets /channels back to connected,
  ;; where it read "not connected" until the next fresh READY.
  (is-values (session actions)
      (dgw-reduce (ncd:make-dgw-session :connection "resuming" :sequence 7 :session-id "sess-1")
                  "{\"op\": 0, \"t\": \"RESUMED\", \"s\": 8, \"d\": {}}")
    ((ncd:dgw-session-connection session) "ready")
    ((mapcar #'first actions) '(:resumed :dispatch))))

(deftest channel-discord-ready-names-the-application (multiple-value-bind (session actions))
  ;; READY's application.id is what application commands register under;
  ;; the session keeps it, the :ready action carries it to the lap, and a
  ;; later READY without one keeps the id already known.
  (dgw-reduce (ncd:initial-gateway-session)
              "{\"op\": 0, \"t\": \"READY\", \"s\": 1,
                    \"d\": {\"session_id\": \"sess-9\",
                            \"application\": {\"id\": \"app1\",
                                              \"flags\": 0}}}")
  (is (equal "app1" (ncd:dgw-session-application-id session)))
  (is (equal '(:ready "sess-9" "app1") (first actions)))
  (is-values (next actions)
      (dgw-reduce session "{\"op\": 0, \"t\": \"READY\", \"s\": 2,
                              \"d\": {\"session_id\": \"sess-10\"}}")
    (next.application-id "app1") ((first actions) '(:ready "sess-10" "app1"))))

(deftest channel-discord-sequence-tracking (let ((session (ncd:make-dgw-session :sequence 5))))
  ;; s: null keeps the tracked sequence; s: N advances it.
  (is (= 5 (ncd:dgw-session-sequence
            (dgw-reduce session "{\"op\": 0, \"t\": \"X\", \"s\": null,
                              \"d\": {}}"))))
  (is (= 6 (ncd:dgw-session-sequence
            (dgw-reduce session "{\"op\": 0, \"t\": \"X\", \"s\": 6,
                              \"d\": {}}")))))

(deftest channel-discord-close-tables ()
  ;; 4014 with MESSAGE_CONTENT asked for is the one fatal close a lane
  ;; survives: it identifies again without that intent and answers mentions,
  ;; replies and DMs — the words Discord still sends it. Already without it,
  ;; the close is another privileged intent, and stays fatal.
  (let ((all (logior (ash 1 0) ncd::+discord-message-content-intent+)))
    (is (eql (ash 1 0) (ncd::intents-without-refused 4014 all)))
    (is (null (ncd::intents-without-refused 4014 (ash 1 0))))
    (is (null (ncd::intents-without-refused 4004 all))))
  ;; websocket-driver reports a peer's close with no code — it rode only the
  ;; frame the driver echoed — so the socket keeps the one it echoed.
  (let ((socket (ncd::make-discord-socket "ws://127.0.0.1:1/")))
    (is (eql 1000 (ncd::socket-closed-code socket nil 1000)))
    (setf (ncd::socket-close-code socket) 4014)
    (is (eql 4014 (ncd::socket-closed-code socket nil 1000)))
    (is (eql 4004 (ncd::socket-closed-code socket 4004 1000))))
  (dolist (code '(4004 4010 4011 4012 4013 4014))
    (is-values (session action) (ncd:reduce-gateway-close (dgw-ready-session) code)
      ((ncd:dgw-session-connection session) "fatal" (format nil "close ~a is fatal" code))
      ((first action) eq :fatal) ((search (format nil "~a" code) (second action)) is)))
  (dolist (code '(1000 1001 1006 1011 4000 4001))
    (is-values (session action) (ncd:reduce-gateway-close (dgw-ready-session) code)
      ((ncd:dgw-session-connection session) "reconnecting")
      (action (list :reconnect t (format nil "discord_gateway_close_~a" code))
              (format nil "close ~a resumes" code))))
  ;; A code in neither table reconnects fresh (no resume).
  (is-values (session action) (ncd:reduce-gateway-close (dgw-ready-session) 4005)
    ((ncd:dgw-session-session-id session) null)
    (action '(:reconnect nil "discord_gateway_close_4005")))
  ;; A resumable code without resume identity cannot resume.
  (is (equal '(:reconnect nil "discord_gateway_close_1006")
             (nth-value 1 (ncd:reduce-gateway-close (ncd:initial-gateway-session) 1006)))))

(deftest channel-discord-gateway-url-params ()
  (is-each (ncd:gateway-url-with-params)
    ("wss://gateway.discord.gg/" "wss://gateway.discord.gg/?v=10&encoding=json" nil)
    ("wss://x.example/?v=9&encoding=etf" "wss://x.example/?v=9&encoding=etf" nil)
    ("wss://x.example/?a=1" "wss://x.example/?a=1&v=10&encoding=json" nil)))

(defun dgw-thread-create! (id parent)
  "Teach the adapter the thread ID on PARENT the way THREAD_CREATE does."
  (ncd::note-channel-dispatches
   (dgw-dispatch "THREAD_CREATE" (format nil "{\"id\": \"~a\", \"parent_id\": \"~a\"}" id parent))))

(deftest channel-discord-thread-knowledge ()
  ;; A MESSAGE_CREATE inside a thread names only the thread channel; the
  ;; adapter learns the parent from the gateway's own thread events.
  (clrhash ncd::*known-threads*)
  (ncd::note-channel-dispatches
   (cell-json "{\"op\": 0, \"t\": \"GUILD_CREATE\",
                  \"d\": {\"id\": \"g1\",
                          \"threads\": [{\"id\": \"t9\", \"parent_id\": \"c1\"}]}}"))
  (is (equal "c1" (ncd::thread-channel-parent "t9")))
  (dgw-thread-create! "t10" "c2")
  (is (equal "c2" (ncd::thread-channel-parent "t10")))
  (ncd::note-channel-dispatches (dgw-dispatch "THREAD_DELETE" "{\"id\": \"t10\"}"))
  (is (null (ncd::thread-channel-parent "t10")))
  ;; A starter message carries its thread; the message itself is channel.
  (let ((candidate (dgw-said "m20" "new topic" :channel "c3"
                             :fields "\"thread\": {\"id\": \"t11\", \"parent_id\": \"c3\"},")))
    (is-present candidate "a starter message routes"
      (is (equal "channel" (nck:source-field candidate "chat_kind")))
      (is (equal "c3" (ncd::thread-channel-parent "t11")))))
  (clrhash ncd::*known-threads*))

(deftest channel-discord-thread-restatement-routing ()
  ;; Discord resolves a link preview after the message lands and restates
  ;; the whole message from the copy it took then: a thread the bot opened in
  ;; between is missing from it -- flags without HAS_THREAD -- and every
  ;; client drops the thread's link from under the message.
  (clrhash ncd::*known-threads*)
  (clrhash ncd::*thread-owners*)
  (flet ((opened (id owner)
           (ncd::note-channel-dispatches
            (dgw-dispatch "THREAD_CREATE"
                          (format nil "{\"id\": ~s, \"parent_id\": \"c1\", \"owner_id\": ~s}" id owner))))
         (restated (d-json)
           (ncd:route-discord-thread-restatement (dgw-dispatch "MESSAGE_UPDATE" d-json)
                                                 :bot-user-id "999")))
    (opened "m1" "999")
    (opened "m2" "u2")
    (is (equal "999" (gethash "m1" ncd::*thread-owners*)))
    (is (equal '(:channel-id "c1" :message-id "m1")
               (restated (dgw-d "m1" "<@999> look https://x.com/a/status/1" :author "u2"
                                :fields "\"flags\": 0, \"embeds\": [{\"type\": \"rich\"}],"))) "the preview's copy drops the bot's thread")
    (is (equal '(:channel-id "c1" :message-id "m1")
               (restated (dgw-d "m1" "<@999> look" :author "u2" :fields "\"flags\": 4,"))) "previews suppressed or not")
    (is-table (d-json) (null (restated d-json))
      ;; The fresh restatement carries the thread.
      ((dgw-d "m1" "<@999> look" :author "u2" :fields "\"flags\": 32,"))
      ((dgw-d "m1" "<@999> look" :author "u2" :fields "\"flags\": 36,"))
      ;; An update that names no flags leaves a client's as they were.
      ((dgw-d "m1" nil :author "u2" :fields "\"embeds\": [],"))
      ;; No thread hangs off the message, or none in its channel.
      ((dgw-d "m3" "<@999> look" :author "u2" :fields "\"flags\": 0,"))
      ((dgw-d "m1" "<@999> look" :channel "c2" :author "u2" :fields "\"flags\": 0,"))
      ;; A member's own thread is theirs to keep.
      ((dgw-d "m2" "my topic" :author "u2" :fields "\"flags\": 0,")))
    ;; A deleted thread is forgotten with its opener.
    (ncd::note-channel-dispatches (dgw-dispatch "THREAD_DELETE" "{\"id\": \"m1\", \"parent_id\": \"c1\"}"))
    (is (null (gethash "m1" ncd::*thread-owners*)))
    (is (null (restated (dgw-d "m1" "<@999> look" :author "u2" :fields "\"flags\": 0,"))))
    ;; Only an update restates a message.
    (is (null (ncd:route-discord-thread-restatement
               (dgw-dispatch "MESSAGE_CREATE" (dgw-d "m2" "my topic" :fields "\"flags\": 0,"))
               :bot-user-id "999"))))
  (clrhash ncd::*known-threads*)
  (clrhash ncd::*thread-owners*))

(deftest channel-discord-message-routing ()
  ;; Guild channel message.
  (let ((candidate (dgw-said "m1" "hi there" :user-name "kim" :bot "false")))
    (is-present candidate "a guild channel message routes"
      (is-source candidate :text "hi there" "chat_kind" "channel" "channel_id" "c1"
                 "workspace_id" "g1" "thread_id" nil)
      (is (equal "discord-c1" (nck:room-session-id "discord" candidate)))
      (is (equal '(:channel-id "c1" :thread-id nil :message-id "m1")
                 (nck:channel-target candidate)))))
  ;; Thread message: the message names only the thread channel — Discord
  ;; puts no parent on it — so the parent comes from the gateway's own
  ;; thread events, and the room is still keyed on the parent.
  (dgw-thread-create! "t9" "c1")
  (let ((candidate (dgw-said "m2" "in thread" :channel "t9")))
    (is-present candidate "a thread message routes"
      (is (equal "thread" (nck:source-field candidate "chat_kind")))
      (is (equal "discord-c1-tt9" (nck:room-session-id "discord" candidate)))
      (is (equal '(:channel-id "c1" :thread-id "t9" :message-id "m2")
                 (nck:channel-target candidate))))
    (clrhash ncd::*known-threads*))
  ;; Direct message: no guild.
  (let ((candidate (dgw-said "m3" "psst" :channel "dm1" :guild nil)))
    (is-present candidate "a message with no guild routes"
      (is-source candidate "chat_kind" "direct_message")))
  ;; The reply gesture: Discord's own pointer to another message is the
  ;; whole branch structure of a flat channel.
  (let ((candidate (dgw-said "m4" "now do signup" :author "u2"
                            :fields "\"message_reference\": {\"message_id\": \"a1\"},")))
    (is-present candidate "a reply routes"
      (is (equal "a1" (nck:source-field candidate "reply_to_message_id")))))
  (is (null (nck:source-field (dgw-said "m5" "plain" :author "u2") "reply_to_message_id")))
  ;; Non-message dispatches route nowhere.
  (is (null (ncd:route-discord-message (dgw-dispatch "TYPING_START" "{}"))))
  (is (null (ncd:route-discord-message (cell-json "{\"op\": 11}")))))

(defparameter +dgw-edited+ "\"edited_timestamp\": \"2026-10-20T11:18:07.000000+00:00\","
  "The FIELDS that stamp a d object as an edit someone typed (DGW-D).")

(defun dgw-update (d-json &key (involves-p (lambda (text)
                                             (search "<@999>" text))))
  "The candidate ROUTE-DISCORD-MESSAGE-UPDATE derives from the
MESSAGE_UPDATE dispatch whose d object is D-JSON."
  ;; INVOLVES-P stands in for the room's mention rule: the default recognizes
  ;; the entity mention of the bot these tests route to.
  (ncd:route-discord-message-update (dgw-dispatch "MESSAGE_UPDATE" d-json)
                                    :bot-user-id "999" :involves-p involves-p))

(deftest channel-discord-message-update-routing ()
  ;; The edit that turns an unaddressed message into an ask is an ask: the
  ;; lane reads the words that now involve it. Without this, an edit that
  ;; adds a mention would not route.
  (let ((candidate (dgw-update (dgw-d "m7" "is this possible <@999>" :author "u2"
                                      :user-name "kim" :fields +dgw-edited+))))
    (is-present candidate "an edit whose words involve the bot routes"
      (is-source candidate :text "is this possible <@999>" "chat_kind" "channel"
                 "channel_id" "c1" "user_id" "u2" "message_id" "m7")))
  ;; A wake word is involvement too: the predicate is the room's own rule,
  ;; and this router never restates it.
  (is-present (dgw-update (dgw-d "m8" "hey bot, take a look" :author "u2" :fields +dgw-edited+)
                          :involves-p (lambda (text) (search "hey bot" text)))
              "an edit the room's mention rule matches routes")
  ;; An edit inside a thread routes the way the thread's own messages do:
  ;; the thread is known from its own events, and the parent follows.
  (dgw-thread-create! "t1" "c1")
  (let ((candidate (dgw-update (dgw-d "m9" "<@999> look" :channel "t1" :author "u2"
                                      :fields +dgw-edited+))))
    (is-present candidate "an edit in a thread routes"
      (is-source candidate "chat_kind" "thread" "thread_id" "t1" "parent_channel_id" "c1"))
    (clrhash ncd::*known-threads*))
  ;; Everything else an update can be is not an ask.
  (is-table (d-json) (null (dgw-update d-json))
    ((dgw-d "m10" "just fixing a typo" :author "u2" :fields +dgw-edited+))
    ((dgw-d "m11" "working round 7 <@999>" :author "999" :bot "true" :fields +dgw-edited+))
    ((dgw-d "m12" nil :author "u2" :fields "\"pinned\": true,"))
    ("{\"id\": \"m13\", \"channel_id\": \"c1\",
       \"guild_id\": \"g1\", \"content\": \"now <@999>\"}")
    ((dgw-d "m14" "   " :author "u2" :fields +dgw-edited+))
    ;; The whole message restated by an update nobody typed -- a thread
    ;; opened on it or deleted from it, a pin -- carries no edit stamp: an
    ;; ask already answered must not arrive again (2026-10-20, "are you here?").
    ((dgw-d "m15" "<@999> are you here?" :author "u2"))
    ((dgw-d "m16" "<@999> are you here?" :author "u2"
            :fields "\"edited_timestamp\": null, \"flags\": 32,")))
  ;; The update router is not the create router.
  (is (null (ncd:route-discord-message-update
             (dgw-dispatch "MESSAGE_CREATE" "{}")
             :involves-p (lambda (text) (declare (ignore text)) t))))
  (is (null (ncd:route-discord-message (dgw-dispatch "MESSAGE_UPDATE" "{}")))))

(defun dgw-interaction (d-json &optional (route #'ncd:route-discord-interaction))
  "The candidate ROUTE derives from the INTERACTION_CREATE dispatch whose d
object is D-JSON: ROUTE-DISCORD-INTERACTION's by default, the kit's control
press through ROUTE-DISCORD-CONTROL, its completion request through
ROUTE-DISCORD-AUTOCOMPLETE."
  (funcall route (dgw-dispatch "INTERACTION_CREATE" d-json)))

(deftest channel-discord-interaction-routing ()
  ;; A slash interaction is the command its name spells, addressed by
  ;; construction, with its return path in the source and no message id. A
  ;; command is its name: the option a menu published before that sent is
  ;; not read, and the command answers what it offers.
  (let ((candidate (dgw-interaction
                    "{\"id\": \"i1\", \"token\": \"tok\", \"type\": 2,
                      \"guild_id\": \"g1\", \"channel_id\": \"c1\",
                      \"data\": {\"name\": \"models\",
                                 \"options\": [{\"name\": \"args\", \"type\": 3,
                                               \"value\": \"a6api grok-4.6\"}]},
                      \"member\": {\"user\": {\"id\": \"u1\",
                                              \"username\": \"kim\"}}}")))
    (is-present candidate "a guild slash interaction routes"
      (is-source candidate :text "/models" "chat_kind" "channel" "channel_id" "c1"
                 "workspace_id" "g1" "user_id" "u1" "user_name" "kim" "interaction_id" "i1"
                 "interaction_token" "tok" "message_id" nil)
      (is (nck:candidate-addressed-p candidate))
      (is (equal "discord-c1" (nck:room-session-id "discord" candidate)))))
  (let ((candidate (dgw-interaction
                    "{\"id\": \"i2\", \"token\": \"tok\", \"type\": 2,
                      \"channel_id\": \"dm1\",
                      \"data\": {\"name\": \"help\"},
                      \"user\": {\"id\": \"u1\", \"username\": \"kim\"}}")))
    (is-present candidate "a DM interaction routes"
      (is-source candidate :text "/help" "chat_kind" "direct_message" "user_id" "u1")))
  ;; A command typed inside a thread is placed as a message typed there is:
  ;; the thread, its parent beside it, so /stop there finds the thread's turn
  ;; and a parent the allowlist names admits it. A text channel under a
  ;; category carries a parent_id too, and stays a channel.
  (let ((candidate (dgw-interaction
                    "{\"id\": \"i4\", \"token\": \"tok\", \"type\": 2,
                      \"application_id\": \"app1\",
                      \"guild_id\": \"g1\", \"channel_id\": \"t1\",
                      \"channel\": {\"id\": \"t1\", \"type\": 11, \"parent_id\": \"c1\"},
                      \"data\": {\"name\": \"stop\"},
                      \"member\": {\"user\": {\"id\": \"u1\", \"username\": \"kim\"}}}")))
    (is-present candidate "a slash command in a thread routes to the thread"
      (is-source candidate "chat_kind" "thread" "channel_id" "t1" "parent_channel_id" "c1"
                 "thread_id" "t1" "application_id" "app1")
      (is (equal "discord-c1-tt1" (nck:room-session-id "discord" candidate)))))
  (let ((candidate (dgw-interaction
                    "{\"id\": \"i5\", \"token\": \"tok\", \"type\": 2,
                      \"guild_id\": \"g1\", \"channel_id\": \"c2\",
                      \"channel\": {\"id\": \"c2\", \"type\": 0, \"parent_id\": \"cat1\"},
                      \"data\": {\"name\": \"help\"},
                      \"member\": {\"user\": {\"id\": \"u1\", \"username\": \"kim\"}}}")))
    (is-source candidate "chat_kind" "channel" "channel_id" "c2" "thread_id" nil))
  (is (null (dgw-interaction
             "{\"id\": \"i3\", \"token\": \"tok\", \"type\": 3,
               \"channel_id\": \"c1\", \"data\": {\"custom_id\": \"x\"}}")))
  (is (null (ncd:route-discord-interaction
             (dgw-dispatch "MESSAGE_CREATE" "{}")))))

(deftest channel-discord-control-routing ()
  ;; A press on a lane's button is the kit's normal control payload: the
  ;; custom_id is the data the act reads, and the interaction's own id and
  ;; token ride along — the return path its ack answers through.
  (flet ((route (d-json) (dgw-interaction d-json #'ncd:route-discord-control)))
    (let ((press (route
                  "{\"id\": \"i9\", \"token\": \"tok\", \"type\": 3,
                  \"application_id\": \"a1\",
                  \"guild_id\": \"g1\", \"channel_id\": \"c1\",
                  \"data\": {\"custom_id\": \"nck:stop:discord-c1-m9\",
                             \"component_type\": 2},
                  \"member\": {\"user\": {\"id\": \"u1\",
                                          \"username\": \"kim\"}},
                  \"message\": {\"id\": \"m9\"}}")))
      (is-present press "a guild button press routes"
        (is-shape press (:id "i9") (:token "tok" "the ack's return path")
          (:application-id "a1" "the application its follow-ups post under")
          (:data "nck:stop:discord-c1-m9") (:user-id "u1") (:message-id "m9") (:channel-id "c1"))))
    (let ((press (route
                  "{\"id\": \"i10\", \"token\": \"tok\", \"type\": 3,
                  \"channel_id\": \"dm1\",
                  \"data\": {\"custom_id\": \"nck:stop:discord-dm1-m1\"},
                  \"user\": {\"id\": \"u1\"},
                  \"message\": {\"id\": \"m1\"}}")))
      (is-present press "a DM button press routes"
        (is (equal "u1" (getf press :user-id)))))
    (is-table (d-json) (null (route d-json))
      ("{\"id\": \"i11\", \"token\": \"tok\", \"type\": 2,
         \"channel_id\": \"c1\", \"data\": {\"name\": \"help\"}}")
      ("{\"id\": \"i12\", \"token\": \"tok\", \"type\": 3,
         \"channel_id\": \"c1\", \"data\": {\"component_type\": 2}}"))
    (is (null (ncd:route-discord-control
               (dgw-dispatch "MESSAGE_CREATE" "{}"))))))

(deftest channel-discord-choice-press-routing ()
  ;; A press on a choice routes as the line it says, a reply to the message
  ;; pressed: a button's custom_id carries the line, a select's picked value
  ;; does. The source says it was pressed and carries the card's words, so
  ;; the answer can stand in its place.
  (let ((press (dgw-interaction
                (format nil "{\"id\": \"i9\", \"token\": \"tok\", \"type\": 3, \"application_id\": \"app1\",
                  \"guild_id\": \"g1\", \"channel_id\": \"c1\",
                  \"data\": {\"custom_id\": \"~a\", \"component_type\": 2},
                  \"member\": {\"user\": {\"id\": \"u1\", \"username\": \"kim\"}, \"roles\": [\"r1\"]},
                  \"message\": {\"id\": \"m9\", \"content\": \"What matters most?\"}}"
                        (nck:press-token "Zero setup")))))
    (is-present press "a choice's button press routes"
      (is-source press :text "Zero setup" "chat_kind" "channel" "channel_id" "c1" "user_id" "u1"
                 "reply_to_message_id" "m9" "card_text" "What matters most?"
                 "interaction_id" "i9" "interaction_token" "tok" "application_id" "app1"
                 "press_data" (nck:press-token "Zero setup") "message_id" nil)
      (is (nck:candidate-pressed-p press))
      (is (nck:candidate-addressed-p press))))
  (let ((pick (dgw-interaction
               (format nil "{\"id\": \"i10\", \"token\": \"tok\", \"type\": 3,
                 \"channel_id\": \"dm1\",
                 \"data\": {\"custom_id\": \"nck:menu:0\", \"component_type\": 3,
                            \"values\": [\"~a\"]},
                 \"user\": {\"id\": \"u1\"},
                 \"message\": {\"id\": \"m1\", \"content\": \"## Model Picker\"}}"
                       (nck:press-token "/models p1")))))
    (is-present pick "a menu pick routes as the line its value says"
      (is-source pick :text "/models p1" "chat_kind" "direct_message" "reply_to_message_id" "m1")))
  ;; Any other press is a control, its data the select's value where it has one.
  ;; A press this home never made is no line: the control path says it is
  ;; out of date.
  (is (null (dgw-interaction
             "{\"id\": \"i11\", \"token\": \"tok\", \"type\": 3, \"channel_id\": \"c1\",
               \"data\": {\"custom_id\": \"nck:p:000000000000\"}}")))
  (is (equal "x2" (getf (dgw-interaction
                         "{\"id\": \"i12\", \"token\": \"tok\", \"type\": 3, \"channel_id\": \"c1\",
                           \"data\": {\"custom_id\": \"m\", \"component_type\": 3, \"values\": [\"x2\"]},
                           \"user\": {\"id\": \"u1\"}, \"message\": {\"id\": \"m1\"}}"
                         #'ncd:route-discord-control)
                        :data))))

(deftest channel-discord-a-modal-submit-is-its-rows-line ()
  ;; A press on a row that asks for its text opens a modal
  ;; (INTERACTION-MODAL-PLAN) whose custom_id is the press's own data. Its
  ;; submit, a MODAL_SUBMIT interaction as Discord sends one -- the message
  ;; the button sat on beside it -- is the presser saying the row's line with
  ;; what they typed after it: a press, answered in place of the card,
  ;; marked asked so it asks nothing again. Discord's newer label component
  ;; carries the input the same way. A submit naming no ask, or carrying
  ;; nothing typed, is no line; it is never a control press.
  (let* ((data (nck:press-token "/rename" :back "/rename"
                                          :ask (nlk:json-object "label" "Name" "line" "/rename"
                                                                "placeholder" "The new name")))
         (submit (lambda (value &key (components "action") (id data))
                   (format nil "{\"id\": \"i30\", \"token\": \"tok\", \"type\": 5,
                                 \"application_id\": \"app1\",
                                 \"guild_id\": \"g1\", \"channel_id\": \"c1\",
                                 \"data\": {\"custom_id\": ~s,
                                            \"components\": [~a]},
                                 \"message\": {\"id\": \"m5\", \"content\": \"\", \"flags\": 32768},
                                 \"member\": {\"user\": {\"id\": \"u1\", \"username\": \"kim\"},
                                            \"roles\": []}}"
                           id
                           (if (equal components "label")
                               (format nil "{\"type\": 18, \"component\": {\"type\": 4, \"custom_id\": \"text\", \"value\": ~s}}" value)
                               (format nil "{\"type\": 1, \"components\": [{\"type\": 4, \"custom_id\": \"text\", \"value\": ~s}]}" value))))))
    (is-present (candidate (dgw-interaction (funcall submit "  Release  notes ")))
      "a modal's submit routes"
      (is-source candidate :text "/rename Release  notes" "chat_kind" "channel" "channel_id" "c1"
                 "user_id" "u1" "interaction_id" "i30" "interaction_token" "tok"
                 "application_id" "app1" "press_data" data "reply_to_message_id" "m5")
      (is (nck:candidate-pressed-p candidate) "answered as the press would have been")
      (is (eq t (gethash "asked" (nck:candidate-source candidate))) "and asks nothing again")
      (is (equal "/rename" (nlk:json-value (nck:candidate-press candidate) :text "back"))))
    (is (equal "/rename Ada" (nlk:json-value (dgw-interaction (funcall submit "Ada" :components "label"))
                                            :string "text")) "a label carries its input too")
    (is (null (dgw-interaction (funcall submit "   "))) "nothing typed is no line")
    (is (null (dgw-interaction (funcall submit "Ada" :id "nck:p:0123456789ab"))) "a custom_id naming no ask is no line")
    (is (null (dgw-interaction (funcall submit "Ada") #'ncd:route-discord-control)))))

(defun dgw-reaction (event d-json &rest keys)
  "The candidate ROUTE-DISCORD-REACTION derives from the EVENT dispatch
whose d object is D-JSON. KEYS reach the router as they are."
  (apply #'ncd:route-discord-reaction (dgw-dispatch event d-json) keys))

(deftest channel-discord-a-bot-at-work-shows-in-what-no-route-reads ()
  ;; Another bot's eye and its edits route no line, yet they are how an ask's
  ;; owner shows it works; and every bot's post in a thread, this bot's too,
  ;; says who answered there last.
  (clrhash ncd::*known-threads*)
  (dgw-thread-create! "t1" "c1")
  (flet ((seen (event json) (ncd::discord-bot-presence (dgw-dispatch event json) "999"))
         (eye (channel user bot)
           (format nil "{\"user_id\": \"~a\", \"channel_id\": \"~a\", \"message_id\": \"m5\", \"guild_id\": \"g1\", \"emoji\": {\"id\": null, \"name\": \"E\"}, \"member\": {\"user\": {\"id\": \"~a\", \"bot\": ~a}}}"
                   user channel user (if bot "true" "false")))
         (said (channel user bot &optional (id "m7"))
           (format nil "{\"id\": \"~a\", \"channel_id\": \"~a\", \"content\": \"done\", \"author\": {\"id\": \"~a\", \"username\": \"bot-~a\", \"bot\": ~a}}"
                   id channel user user (if bot "true" "false"))))
    (is (equal '(:seen "777" "t1") (seen "MESSAGE_REACTION_ADD" (eye "t1" "777" t))) "another bot's eye in a thread shows it at work there")
    (is (equal '(:seen "777" "m5") (seen "MESSAGE_REACTION_ADD" (eye "c1" "777" t))) "and in a channel, on the message an ask's thread opens off")
    (is (null (ncd:route-discord-reaction (dgw-dispatch "MESSAGE_REACTION_ADD" (eye "t1" "777" t)) :bot-user-id "999")) "while it still routes no line")
    (is (null (seen "MESSAGE_REACTION_ADD" (eye "t1" "u1" nil))) "a person's eye is a line its route reads")
    (is (null (seen "MESSAGE_REACTION_ADD" (eye "t1" "999" t))) "and this bot's own eye shows nothing")
    (is (equal '(:seen "777" "t1") (seen "MESSAGE_UPDATE" (said "t1" "777" t))) "another bot editing its card in a thread shows it at work")
    (is (null (seen "MESSAGE_UPDATE" (said "t1" "999" t))) "this bot's own edits show nothing")
    (is (null (seen "MESSAGE_UPDATE" (said "t1" "u1" nil))) "nor does a person's edit")
    (is (equal '(:post "999" "bot-999" "t1" "m7") (seen "MESSAGE_CREATE" (said "t1" "999" t))) "this bot's own post in a thread counts")
    (is (equal '(:post "777" "bot-777" "t1" "m8") (seen "MESSAGE_CREATE" (said "t1" "777" t "m8"))) "and so does another bot's")
    (is (null (seen "MESSAGE_CREATE" (said "t1" "u1" nil))) "a person's message is no bot's post")
    (is (null (seen "MESSAGE_CREATE" (said "c1" "777" t))) "nor is a bot's post outside a thread")
    (is (null (seen "GUILD_CREATE" "{\"id\": \"g1\"}")) "and any other dispatch shows no one")))

(deftest channel-discord-reaction-routing ()
  ;; A reaction is a line the room said without typing one: the emoji is the
  ;; candidate's text, the message it sits on is its reply gesture, and it
  ;; has no message id of its own — a reaction is not a message. A reaction
  ;; on one of ours is addressed, exactly as a reply to one is.
  (let ((added (dgw-reaction
                "MESSAGE_REACTION_ADD"
                "{\"user_id\": \"u1\", \"channel_id\": \"c1\",
                  \"message_id\": \"a1\", \"guild_id\": \"g1\",
                  \"message_author_id\": \"999\",
                  \"emoji\": {\"id\": null, \"name\": \"✅\"},
                  \"member\": {\"user\": {\"id\": \"u1\",
                                          \"username\": \"kim\"}}}"
                :bot-user-id "999")))
    (is-present added "a guild reaction routes"
      (is (equal "✅" (gethash "text" added)) "the emoji reaches the room as it was sent")
      (is (null (nck:source-field added "message_id")) "a reaction is not a message")
      (is-source added "reaction" "add" "reply_to_message_id" "a1" "user_id" "u1" "user_name" "kim"
                 "channel_id" "c1" "workspace_id" "g1" "chat_kind" "channel")
      (is (nck:candidate-addressed-p added) "left on a message of ours")))
  ;; Taken back: the same gesture, the other way round.
  (let ((removed (dgw-reaction
                  "MESSAGE_REACTION_REMOVE"
                  "{\"user_id\": \"u1\", \"channel_id\": \"dm1\",
                    \"message_id\": \"a1\",
                    \"emoji\": {\"id\": null, \"name\": \"✅\"}}"
                  :bot-user-id "999")))
    (is-present removed "a direct-message reaction routes"
      (is-source removed "reaction" "remove" "chat_kind" "direct_message")
      (is (not (nck:candidate-addressed-p removed)))))
  ;; A guild's own emoji has no character to send: Discord's own spelling of
  ;; one, which is what a bot that cannot render the image writes.
  (is (equal ":shipit:"
             (gethash "text"
                      (dgw-reaction "MESSAGE_REACTION_ADD"
                                    "{\"user_id\": \"u1\", \"channel_id\": \"c1\",
                                      \"message_id\": \"a1\", \"guild_id\": \"g1\",
                                      \"emoji\": {\"id\": \"55\", \"name\": \"shipit\"}}"
                                    :bot-user-id "999"))))
  ;; The eye the kit leaves on an ask is a reaction too: a route that read
  ;; our own back would answer itself. Another bot's is nobody's ask either.
  (is-table (d-json) (null (dgw-reaction "MESSAGE_REACTION_ADD" d-json :bot-user-id "999"))
    ("{\"user_id\": \"999\", \"channel_id\": \"c1\",
       \"message_id\": \"a1\", \"guild_id\": \"g1\",
       \"emoji\": {\"id\": null, \"name\": \"👀\"}}")
    ("{\"user_id\": \"u2\", \"channel_id\": \"c1\",
       \"message_id\": \"a1\", \"guild_id\": \"g1\",
       \"emoji\": {\"id\": null, \"name\": \"✅\"},
       \"member\": {\"user\": {\"id\": \"u2\", \"bot\": true}}}")
    ("{\"user_id\": \"u1\", \"channel_id\": \"c1\",
       \"message_id\": \"a1\", \"guild_id\": \"g1\"}"))
  (is (null (ncd:route-discord-reaction (dgw-dispatch "MESSAGE_CREATE" "{}")))))

(deftest channel-discord-reply-to-the-bot-is-addressed ()
  ;; The section promises that a reply to the bot counts as a mention: a
  ;; message whose referenced message the bot authored is addressed.
  (flet ((candidate (&rest identity)
           (apply #'dgw-said "m6" "/undo" :author "u2"
                  :fields "\"message_reference\": {\"message_id\": \"a1\"},
                           \"referenced_message\": {\"id\": \"a1\",
                                                    \"author\": {\"id\": \"999\",
                                                                 \"bot\": true}},"
                  identity)))
    (is (nck:candidate-addressed-p (candidate :bot-user-id "999")))
    (is (equal "a1" (nck:source-field (candidate :bot-user-id "999")
                                      "reply_to_message_id")))
    (is (not (nck:candidate-addressed-p (candidate :bot-user-id "1"))))
    (is (not (nck:candidate-addressed-p (candidate))))))

(deftest channel-discord-a-message-names-the-bots-it-asks ()
  ;; A person who names other bots beside this one asks them too: the
  ;; candidate carries them, never this bot or a person, and every name the
  ;; message carries is learned for the line the model reads. A notice of a
  ;; deed -- a thread renamed -- is no line at all; a reply is one.
  (let ((ncd::*discord-user-names* (make-hash-table :test #'equal)))
    (let ((candidate (dgw-said "m1" "<@999> <@777> <@42> yo!"
                               :author "u2" :user-name "alice" :bot-user-id "999"
                               :fields "\"mentions\": [{\"id\": \"999\", \"username\": \"gamma\", \"bot\": true},
                                                    {\"id\": \"777\", \"username\": \"Alpha\", \"bot\": true},
                                                    {\"id\": \"42\", \"username\": \"kim\"}],")))
      (is (equal '(("777" . "Alpha")) (nck::candidate-mentioned-bots candidate)))
      (is (equal "Alpha" (gethash "777" ncd::*discord-user-names*)) "a mention's name is learned")
      (is (equal "gamma" (gethash "999" ncd::*discord-user-names*)))
      (is (equal "alice" (gethash "u2" ncd::*discord-user-names*)) "and the author's"))
    (is (null (nck::candidate-mentioned-bots (dgw-said "m2" "<@999> hi" :author "u2" :bot-user-id "999"))) "a message naming no other bot carries none")
    (is (null (dgw-said "m3" "compare notes" :author "999" :bot-user-id "999" :fields "\"type\": 4,")) "a thread renamed is no line")
    (is (dgw-said "m4" "and?" :author "u2" :bot-user-id "999" :fields "\"type\": 19,") "a reply is")))

(deftest channel-discord-a-role-ping-names-the-bots-holding-it ()
  ;; Operator report, 2026-10-31: a `bot' role given to three bots and pinged
  ;; reached none of them -- each had read its roles once, at its start. A
  ;; role the bot gains while the gateway runs addresses it from the next
  ;; ask, one it loses stops, and a ping of a role other bots hold names them
  ;; beside this one, oldest first: the order every bot reading the same
  ;; message reaches alike.
  (let ((ncd:*self-role-ids* (make-hash-table :test #'equal :synchronized t))
        (ncd:*guild-bots* (make-hash-table :test #'equal :synchronized t))
        (ncd::*discord-user-names* (make-hash-table :test #'equal :synchronized t))
        (policy (ncd:discord-inbound-policy :allowed-guilds '("g1") :allowed-users '("42")
                                            :require-mention t :bot-user-id "999")))
    (flet ((involves (text) (nck:mention-involves-p policy text))
           (event (type json) (ncd:note-self-dispatches (dgw-dispatch type json) "999"))
           (named (text &optional (fields ""))
             (nck::candidate-mentioned-bots
              (dgw-said "m6" text :author "42" :bot-user-id "999" :fields fields))))
      (is (not (involves "<@&500> look into X")) "a role made after the start is no address yet")
      (is (event "GUILD_MEMBER_UPDATE" "{\"guild_id\": \"g1\", \"roles\": [\"500\", \"456\"],
                                         \"user\": {\"id\": \"999\", \"username\": \"gamma\", \"bot\": true}}"))
      (is (involves "<@&500> look into X") "the bot's own member update makes it one")
      (is-inbound policy (dgw-said "m1" "<@&500> look into X" :author "42") :answer nil
                  "and the ask answers")
      (event "GUILD_MEMBER_UPDATE" "{\"guild_id\": \"g1\", \"roles\": [\"456\"],
                                    \"user\": {\"id\": \"999\", \"bot\": true}}")
      (is (not (involves "<@&500> oi")) "a role taken away stops addressing it")
      (is (involves "<@&456> oi") "and the one kept still does")
      ;; Two other bots' roles: one as its own message showed them, one as
      ;; the guild did; a person holding the role is no bot.
      (event "MESSAGE_CREATE" "{\"id\": \"m5\", \"channel_id\": \"c1\", \"guild_id\": \"g1\", \"content\": \"done\",
                               \"author\": {\"id\": \"7770\", \"username\": \"Alpha\", \"bot\": true},
                               \"member\": {\"roles\": [\"500\"]}}")
      (event "GUILD_CREATE" "{\"id\": \"g1\", \"members\": [
                               {\"user\": {\"id\": \"1542\", \"username\": \"Beta\", \"bot\": true}, \"roles\": [\"500\", \"600\"]},
                               {\"user\": {\"id\": \"43\", \"username\": \"kim\"}, \"roles\": [\"500\"]},
                               {\"user\": {\"id\": \"999\", \"username\": \"gamma\", \"bot\": true}, \"roles\": [\"500\"]}]}")
      (is (involves "<@&500> oi") "GUILD_CREATE's own member object gives the role back")
      (is (equal '(("1542" . "Beta") ("7770" . "Alpha")) (named "<@&500> look into X")) "the bots holding the role, oldest first, never this one or a person")
      (is (equal '(("1542" . "Beta") ("7770" . "Alpha"))
                 (named "look into X" "\"mention_roles\": [\"500\"],")) "mention_roles names the role as the pill does")
      (is (equal '(("7770" . "Alpha") ("1542" . "Beta"))
                 (named "<@7770> <@&500>"
                        "\"mentions\": [{\"id\": \"7770\", \"username\": \"Alpha\", \"bot\": true}],")) "a bot it @mentions keeps its place, and is named once")
      (is (null (named "<@&600x> <@&456> hi")) "a role no other bot holds names none")
      (event "GUILD_ROLE_DELETE" "{\"guild_id\": \"g1\", \"role_id\": \"500\"}")
      (is (not (involves "<@&500> oi")) "a deleted role addresses nobody")
      (is (null (named "<@&500> hi")) "and reaches no bot")
      (is (null (event "TYPING_START" "{\"guild_id\": \"g1\"}")) "any other event is not read"))))

(deftest channel-discord-a-role-ping-reads-the-roster-first ()
  ;; Who holds a role is Discord's to say at the moment it is pinged: a
  ;; person's role ping reads its guild's member list before it routes, once
  ;; for the pings that follow it within a few seconds.
  (let ((ncd::*roster-read-at* (make-hash-table :test #'equal :synchronized t)))
    (flet ((due (author text)
             (ncd::roster-read-due (dgw-dispatch "MESSAGE_CREATE" (dgw-d "m1" text :author author))
                                   "999")))
      (is (null (due "42" "plain words, <@999>")) "a line that pings no role routes at once")
      (is (null (due "999" "<@&500> mine")) "and so does the bot's own")
      (is (equal "g1" (due "42" "<@&500> look into X")) "a role ping reads its guild's list first")
      (is (null (due "42" "<@&500> again")) "once for the pings that follow it")
      (is (null (ncd::roster-read-due (dgw-dispatch "MESSAGE_CREATE" (dgw-d "m2" "<@&500> dm" :guild nil)) "999")) "a direct message has no roles to read"))))

(deftest channel-discord-reply-carries-the-answered-message ()
  ;; The reply gesture decides the lane; what was answered must ride with the
  ;; ask — the lane reads it without a fetch.
  (let ((reply (gethash "reply" (dgw-said "m7" "and? " :author "u2" :bot-user-id "999"
                                          :fields "\"message_reference\": {\"message_id\": \"a2\"},
                      \"referenced_message\": {\"id\": \"a2\",
                                               \"author\": {\"id\": \"999\",
                                                            \"username\": \"gamma\",
                                                            \"bot\": true},
                                               \"content\": \"v0.1 of ours is running\"},"))))
    (is-shape reply ("text" "v0.1 of ours is running") ("user_name" "gamma") ("id" "a2")))
  (is (null (gethash "reply" (dgw-said "m8" "plain" :author "u2" :bot-user-id "999")))))

(deftest channel-discord-self-role-mentions-address-the-bot ()
  ;; Operator report: asks typed with the @gamma the picker offers fell on the
  ;; floor and the room saw nothing at all. That pill was the role — Discord
  ;; gives every bot a managed role carrying its own name — and the mention
  ;; rule knew only the user's <@id>. The roles are what the bot's own member
  ;; object carries in each guild it is in: HYDRATE-SELF-ROLES notes them and
  ;; the rule reads what it noted.
  (let ((ncd:*self-role-ids* (make-hash-table :test #'equal)))
    (let ((policy (ncd:discord-inbound-policy
                   :allowed-guilds '("g1")
                   :allowed-users '("42")
                   :require-mention t
                   :bot-user-id "999")))
      (flet ((involves (text) (nck:mention-involves-p policy text)))
        (is (not (involves "<@&456> oi")))
        (ncd:note-self-roles '("456"))
        (is (involves "<@&456> oi"))
        (is (involves "<@999> oi") "and the user pill still does")
        (is (not (involves "<@&457> oi"))))
      (is-inbound policy (dgw-said "m1" "<@&456> oi" :author "42")
                  :answer nil "an ask that mentioned the bot with the role pill answers"))))

(deftest channel-discord-a-bot-quoting-a-mention-in-code-is-not-let-in ()
  ;; Bug report: under allow_bots "mentions" a peer bot's fenced table quoting
  ;; this bot's mention woke it, though Discord's mentions array left it out.
  ;; Through the whole Discord policy: a mention in code lets no bot in, a real
  ;; one does, and a wake word quoted in code wakes nobody either.
  (let ((ncd:*self-role-ids* (make-hash-table :test #'equal))
        (policy (ncd:discord-inbound-policy :allowed-guilds '("g1") :allow-bots "mentions"
                                            :require-mention t :mention-patterns '("hey scribe")
                                            :bot-user-id "999")))
    (flet ((from-bot (id text) (dgw-said id text :author "77" :user-name "peerbot" :bot "true")))
      (is-inbound policy (from-bot "m1" "the map: ``` | bots | `<@999>` | row | <@999> | ```")
                  :reject "bot_not_mentioned" "a mention only in a fence lets no bot in")
      (is-inbound policy (from-bot "m2" "call it with `<@999>`")
                  :reject "bot_not_mentioned" "nor one in inline code")
      (is-inbound policy (from-bot "m3" "<@999> your turn") :answer nil "a real mention does"))
    (is (not (nck:mention-involves-p policy "`hey scribe`")) "a wake word in code wakes nobody")
    (is (nck:mention-involves-p policy "hey scribe, look") "one in the prose does")))

(deftest channel-discord-speaking-policy-is-per-channel ()
  (let ((policy (ncd:discord-inbound-policy
                 :allowed-channels '("free" "gated" "off")
                 :require-mention nil
                 :free-response-channels '("free")
                 :require-mention-channels '("gated")
                 :ignored-channels '("off")
                 :mention-patterns '("hey nodecode")
                 :bot-user-id "999")))
    (flet ((candidate (channel text) (dgw-said "m1" text :channel channel)))
      (is-inbound policy (candidate "free" "hello") :answer)
      (is-inbound policy (candidate "gated" "hello") :observe "mention_required")
      (is-inbound policy (candidate "gated" "HEY NODECODE, hello") :answer)
      (is-inbound policy (candidate "off" "hello") :reject "channel_ignored")
      (is-inbound policy (candidate "other" "hello") :reject "channel_not_allowed"))))

(deftest channel-discord-message-carries-image-attachments ()
  ;; Every attachment rides the candidate by reference — the url to fetch,
  ;; not bytes: the kit reads in what it can and saves the rest.
  (let ((candidate (dgw-said "m9" "what does this say?"
                            :fields "\"attachments\": [
                        {\"url\": \"https://cdn.discordapp.com/x.png\",
                         \"content_type\": \"image/png\",
                         \"filename\": \"x.png\", \"size\": 4211},
                        {\"url\": \"https://cdn.discordapp.com/y.pdf\",
                         \"content_type\": \"application/pdf\",
                         \"filename\": \"y.pdf\", \"size\": 12}],")))
    (is-present candidate "a message with attachments routes"
      (is-present (image (first (nck:candidate-attachments candidate)))
        "the image is carried, and the pdf beside it"
        (is (= 2 (length (nck:candidate-attachments candidate))))
        (is-shape image ("url" "https://cdn.discordapp.com/x.png") ("media_type" "image/png")
          ("filename" "x.png") ("size" = 4211))
        (is-shape (second (nck:candidate-attachments candidate)) ("media_type" "application/pdf")))))
  ;; A message with no attachments carries none.
  (is (null (nck:candidate-attachments (dgw-said "m10" "plain"))) "no attachments, none carried")
  ;; Only the declared type is read here — a file Discord calls an image can
  ;; still be refused where it is fetched (the kit sniffs the bytes).
  (let ((candidate (dgw-said "m11" ""
                            :fields "\"attachments\": [{\"url\": \"https://cdn.discordapp.com/z.jpg\",
                                                        \"content_type\": \"image/jpeg\",
                                                        \"filename\": \"z.jpg\", \"size\": 9}],")))
    (is-present candidate "a textless message with an image routes"
      (is (= 1 (length (nck:candidate-attachments candidate))))
      (is (search "[an image is attached"
                  (nck:speaker-line candidate
                                    :attachments (nck:candidate-attachments candidate)))))))

(deftest channel-discord-a-file-off-discord-is-not-fetched ()
  ;; The bot fetches what a payload names with its own network reach, this
  ;; machine's included: a url that is not on Discord's file hosts, or the
  ;; configured api_base's, is dropped with a warning.
  (let ((texts (warnings-of
                 (is-present (candidate (dgw-said "m14" "look"
                                                  :fields "\"attachments\": [
                        {\"url\": \"https://cdn.discordapp.com/a.png\", \"content_type\": \"image/png\",
                         \"filename\": \"a.png\", \"size\": 1},
                        {\"url\": \"http://127.0.0.1:8080/admin\", \"content_type\": \"text/plain\",
                         \"filename\": \"b.txt\", \"size\": 1}],")) "it routes"
                   (is (equal '("https://cdn.discordapp.com/a.png")
                              (mapcar (lambda (file) (gethash "url" file))
                                      (nck:candidate-attachments candidate))))))))
    (is (search "not a Discord host" (first texts))))
  (with-saved-globals ((ncd::*file-hosts* (list* "127.0.0.1" ncd::+discord-file-hosts+)))
    (is (ncd::file-host-p "http://127.0.0.1:7300/attachments/1/b.txt"))))

(deftest channel-discord-roles-and-other-bots-come-from-the-section ()
  ;; The author's roles ride the candidate for allowed_roles to read, and
  ;; allow_bots is read in the section's words.
  (let ((candidate (dgw-said "m15" "deploy?" :fields "\"member\": {\"roles\": [\"r1\", \"r2\"]},")))
    (is (equal '("r1" "r2") (nck::candidate-role-ids candidate)))
    (is-inbound (ncd:discord-inbound-policy :allowed-roles '("r2") :bot-user-id "999") candidate :answer)
    (is-inbound (ncd:discord-inbound-policy :allowed-roles '("r9") :bot-user-id "999") candidate
                :reject "user_not_allowed"))
  (is-each (nck::inbound-policy-allow-bots)
    ((ncd:discord-inbound-policy) :none nil)
    ((ncd:discord-inbound-policy :allow-bots "mentions") :mentions nil)
    ((ncd:discord-inbound-policy :allow-bots "all") :all nil)))

(deftest channel-discord-voice-message-carries-its-recording ()
  ;; A Discord voice message is a textless message whose one attachment is
  ;; audio/ogg with the length it declares: it rides the candidate like an
  ;; image, its seconds with it, and its line stands at the colon where the
  ;; transcript is read in. A video beside it rides too.
  (let ((candidate (dgw-said "m12" "" :user-name "bob" :fields "\"flags\": 8192,
                      \"attachments\": [
                        {\"url\": \"https://cdn.discordapp.com/voice-message.ogg\",
                         \"content_type\": \"audio/ogg\",
                         \"filename\": \"voice-message.ogg\", \"size\": 22399,
                         \"duration_secs\": 5.52, \"waveform\": \"AAAA\"},
                        {\"url\": \"https://cdn.discordapp.com/clip.mp4\",
                         \"content_type\": \"video/mp4\",
                         \"filename\": \"clip.mp4\", \"size\": 900}],")))
    (is-present (recording (first (nck:candidate-attachments candidate)))
      "the voice message is carried, and the video"
      (is (= 2 (length (nck:candidate-attachments candidate))))
      (is-shape recording ("media_type" "audio/ogg") ("filename" "voice-message.ogg")
        ("size" = 22399))
      (is (< 5.51 (gethash "seconds" recording) 5.53)))
    (is (equal "bob [mm12 uu1]:"
               (nck:speaker-line candidate
                                 :attachments (nck:candidate-attachments candidate))))
    (is (null (gethash "id" (first (nck:candidate-attachments candidate))))))
  ;; A reply to a voice message carries the recording it answers, by the
  ;; attachment's own id.
  (let ((candidate (dgw-said "m13" "do u hear this"
                            :fields "\"referenced_message\": {
                        \"id\": \"m12\", \"content\": \"\",
                        \"author\": {\"id\": \"u1\", \"username\": \"alice\"},
                        \"attachments\": [
                          {\"id\": \"1549867778293502102\",
                           \"url\": \"https://cdn.discordapp.com/qb8rzbq.ogg\",
                           \"content_type\": \"audio/ogg\",
                           \"filename\": \"qb8rzbq.ogg\", \"size\": 22399,
                           \"duration_secs\": 5.52}]},")))
    (is-present (recording (first (nck:candidate-attachments
                                   (gethash "reply" candidate))))
      "the answered voice message rides the reply"
      (is-shape recording ("id" "1549867778293502102") ("media_type" "audio/ogg")))))

(deftest channel-discord-a-video-is-a-file-not-a-recording ()
  ;; Discord declares duration_secs on every video upload, a screen recording
  ;; with no sound among them. Discord has no video note, so the length rides
  ;; no video: the kit saves it for the lane's tools instead of sending it to
  ;; transcription, in the message and in a reply to it.
  (let* ((video "{\"id\": \"a14\", \"url\": \"https://cdn.discordapp.com/screen.mp4\",
                  \"content_type\": \"video/mp4\", \"filename\": \"screen.mp4\",
                  \"size\": 1457024, \"duration_secs\": 37.0999}")
         (said (dgw-said "m14" "" :fields (format nil "\"flags\": 4, \"attachments\": [~a]," video)))
         (reply (dgw-said "m15" "what does this show"
                          :fields (format nil "\"referenced_message\": {
                        \"id\": \"m14\", \"content\": \"\", \"flags\": 4,
                        \"author\": {\"id\": \"u1\", \"username\": \"alice\"},
                        \"attachments\": [~a]}," video))))
    (dolist (entry (list (first (nck:candidate-attachments said))
                         (first (nck:candidate-attachments (gethash "reply" reply)))))
      (is-present (entry entry)
        "the video rides, in the message and in the reply"
        (is-shape entry ("media_type" "video/mp4") ("filename" "screen.mp4"))
        (is (null (gethash "seconds" entry)) "a Discord video declares no recording's seconds")
        (is (not (nck::recording-attachment-p entry)) "a Discord video is no recording")
        (is (nck::video-file-p entry) "a Discord video is a file to open"))))
  ;; A voice message keeps its seconds.
  (let ((voice (first (nck:candidate-attachments
                       (dgw-said "m16" "" :fields "\"flags\": 8192, \"attachments\": [
                        {\"url\": \"https://cdn.discordapp.com/voice-message.ogg\",
                         \"content_type\": \"audio/ogg\", \"filename\": \"voice-message.ogg\",
                         \"size\": 22399, \"duration_secs\": 5.52}],")))))
    (is (< 5.51 (gethash "seconds" voice) 5.53) "a voice message keeps its seconds")
    (is (nck::recording-attachment-p voice) "a voice message is a recording")))

(deftest channel-discord-a-forward-is-read-whole ()
  ;; A forwarded message points at its original in another channel and
  ;; carries it as a snapshot: its words and files are what the person
  ;; said, under their own, and the pointer is no reply gesture.
  (let ((candidate (dgw-said "m20" "thoughts?"
                             :fields "\"message_reference\": {\"type\": 1, \"message_id\": \"o1\",
                                                           \"channel_id\": \"other\"},
                                      \"message_snapshots\": [{\"message\": {
                                        \"content\": \"the build is red on main\",
                                        \"attachments\": [{\"url\": \"https://cdn.discordapp.com/ci.png\",
                                                          \"content_type\": \"image/png\",
                                                          \"filename\": \"ci.png\", \"size\": 10}]}}],")))
    (is (equal (format nil "thoughts?~%[forwarded message] the build is red on main")
               (gethash "text" candidate)))
    (is (= 1 (length (nck:candidate-attachments candidate))))
    (is (null (nck:source-field candidate "reply_to_message_id")))
    ;; A plain reply keeps its gesture.
    (is (equal "o2" (nck:source-field (dgw-said "m21" "yes" :fields "\"message_reference\": {\"message_id\": \"o2\"},")
                                      "reply_to_message_id")))))

(deftest channel-discord-close-only-where-the-bot-may ()
  ;; Operator report, 2026-11-01: Alice pressed Close under Alpha's answer in
  ;; a thread gamma had opened, and Discord answered 403 Missing Access --
  ;; only a thread's opener, or a member holding Manage Threads, may archive
  ;; it -- so the thread stayed open under "did not close". An answer carries
  ;; Close only where its bot may close, as the guild's roles say now.
  (let ((ncd::*thread-owners* (make-hash-table :test #'equal :synchronized t))
        (ncd::*thread-guilds* (make-hash-table :test #'equal :synchronized t))
        (ncd::*known-threads* (make-hash-table :test #'equal))
        (ncd::*guild-role-permissions* (make-hash-table :test #'equal :synchronized t))
        (ncd:*self-role-ids* (make-hash-table :test #'equal :synchronized t))
        (ncd:*guild-bots* (make-hash-table :test #'equal :synchronized t)))
    (flet ((event (type json &aux (payload (dgw-dispatch type json)))
             (ncd::note-channel-dispatches payload)
             (ncd:note-self-dispatches payload "999"))
           (close-plan (thread)
             (funcall (nck:platform-plan-close-thread (ncd:discord-platform :bot-user-id "999"))
                      thread))
           (controls (thread)
             (let* ((host (test-host :platform (ncd:discord-platform :bot-user-id "999")
                                     :name "discord-close-test" :owners '("42")))
                    (lane (nck:intern-lane (nck:host-lanes host) (format nil "discord-c1-~a" thread)
                                           :target (list :channel-id "c1" :thread-id thread))))
               (setf (nck:lane-owner-id lane) "42")
               (nck::answer-controls host lane nil))))
      ;; The guild as Foresight Labs Private's: @everyone and the bots' shared
      ;; role grant no Manage Threads; role 700 does.
      (event "GUILD_CREATE" "{\"id\": \"g1\",
          \"roles\": [{\"id\": \"g1\", \"permissions\": \"2248473465835073\"},
                      {\"id\": \"500\", \"permissions\": \"0\"},
                      {\"id\": \"700\", \"permissions\": \"17179869184\"}],
          \"members\": [{\"user\": {\"id\": \"999\", \"username\": \"Alpha\", \"bot\": true},
                         \"roles\": [\"500\"]}],
          \"threads\": [{\"id\": \"t1\", \"parent_id\": \"c1\", \"owner_id\": \"999\"},
                        {\"id\": \"t2\", \"parent_id\": \"c1\", \"owner_id\": \"1512\"}]}")
      (is-plan (close-plan "t1") :method "PATCH" :path "/channels/t1" :label "close_thread"
               (:boolean "archived") t)
      (is (null (close-plan "t2")) "another bot's thread, and no Manage Threads: no close")
      (is (close-plan "t3") "a thread it never heard of: Discord's answer decides")
      (event "THREAD_CREATE" "{\"id\": \"t4\", \"guild_id\": \"g1\", \"parent_id\": \"c1\", \"owner_id\": \"42\"}")
      (is (null (close-plan "t4")) "nor a person's thread")
      ;; The kit reads the same answer: Close rides only an answer it can keep.
      (is (equal '((("Close thread" "nck:close:42" :secondary))) (controls "t1")) "an answer in its own thread carries Close")
      (is (null (controls "t2")) "an answer in another bot's thread carries none")
      ;; Roles move under a running gateway.
      (event "GUILD_ROLE_UPDATE" "{\"guild_id\": \"g1\", \"role\": {\"id\": \"500\", \"permissions\": \"17179869184\"}}")
      (is (close-plan "t2") "its role granted Manage Threads: it may")
      (event "GUILD_ROLE_UPDATE" "{\"guild_id\": \"g1\", \"role\": {\"id\": \"500\", \"permissions\": \"0\"}}")
      (is (null (close-plan "t2")) "and taken back: it may not")
      (event "GUILD_MEMBER_UPDATE" "{\"guild_id\": \"g1\", \"roles\": [\"500\", \"700\"],
                                     \"user\": {\"id\": \"999\", \"bot\": true}}")
      (is (close-plan "t2") "a role holding it, given to the bot")
      (event "GUILD_ROLE_DELETE" "{\"guild_id\": \"g1\", \"role_id\": \"700\"}")
      (is (null (close-plan "t2")) "that role deleted")
      (event "GUILD_ROLE_CREATE" "{\"guild_id\": \"g1\", \"role\": {\"id\": \"800\", \"permissions\": \"8\"}}")
      (event "GUILD_MEMBER_UPDATE" "{\"guild_id\": \"g1\", \"roles\": [\"500\", \"800\"],
                                     \"user\": {\"id\": \"999\", \"bot\": true}}")
      (is (close-plan "t2") "Administrator grants it too")
      (event "THREAD_DELETE" "{\"id\": \"t2\"}")
      (is (null (gethash "t2" ncd::*thread-guilds*)) "a deleted thread is forgotten whole"))))

(deftest channel-discord-close-reads-the-channel-overwrites ()
  ;; What the bot may do in a thread is what it may do in the thread's channel:
  ;; the guild's roles, then that channel's overwrites -- @everyone's, the
  ;; bot's roles' together, the bot's own -- past all of which Administrator
  ;; and the guild's owner may do anything (Alpha's review of the close fix,
  ;; 2026-11-01: a channel that grants Manage Threads keeps its Close).
  (let ((ncd::*thread-owners* (make-hash-table :test #'equal :synchronized t))
        (ncd::*thread-guilds* (make-hash-table :test #'equal :synchronized t))
        (ncd::*known-threads* (make-hash-table :test #'equal))
        (ncd::*guild-role-permissions* (make-hash-table :test #'equal :synchronized t))
        (ncd::*channel-overwrites* (make-hash-table :test #'equal :synchronized t))
        (ncd::*guild-owners* (make-hash-table :test #'equal :synchronized t))
        (ncd:*self-role-ids* (make-hash-table :test #'equal :synchronized t))
        (ncd:*guild-bots* (make-hash-table :test #'equal :synchronized t)))
    (flet ((event (type json &aux (payload (dgw-dispatch type json)))
             (ncd::note-channel-dispatches payload)
             (ncd:note-self-dispatches payload "999"))
           (may (thread) (ncd::may-close-thread-p thread "999")))
      (flet ((holds (&rest roles)
               (event "GUILD_MEMBER_UPDATE"
                      (format nil "{\"guild_id\": \"g1\", \"roles\": [~{~s~^, ~}], \"user\": {\"id\": \"999\", \"bot\": true}}" roles))))
        ;; 17179869184 is Manage Threads; role 700 grants it guild-wide.
        (event "GUILD_CREATE" "{\"id\": \"g1\", \"owner_id\": \"1\",
          \"roles\": [{\"id\": \"g1\", \"permissions\": \"1024\"},
                      {\"id\": \"500\", \"permissions\": \"0\"},
                      {\"id\": \"700\", \"permissions\": \"17179869184\"}],
          \"members\": [{\"user\": {\"id\": \"999\", \"bot\": true}, \"roles\": [\"500\"]}],
          \"channels\": [
            {\"id\": \"c1\", \"permission_overwrites\": []},
            {\"id\": \"c2\", \"permission_overwrites\": [{\"id\": \"500\", \"type\": 0, \"allow\": \"17179869184\", \"deny\": \"0\"}]},
            {\"id\": \"c3\", \"permission_overwrites\": [{\"id\": \"g1\", \"type\": 0, \"allow\": \"17179869184\", \"deny\": \"0\"}]},
            {\"id\": \"c4\", \"permission_overwrites\": [{\"id\": \"500\", \"type\": 0, \"allow\": \"0\", \"deny\": \"17179869184\"},
                                                     {\"id\": \"999\", \"type\": 1, \"allow\": \"17179869184\", \"deny\": \"0\"}]},
            {\"id\": \"c5\", \"permission_overwrites\": [{\"id\": \"500\", \"type\": 0, \"allow\": \"0\", \"deny\": \"17179869184\"}]},
            {\"id\": \"c6\", \"permission_overwrites\": [{\"id\": \"g1\", \"type\": 0, \"allow\": \"17179869184\", \"deny\": \"0\"},
                                                     {\"id\": \"500\", \"type\": 0, \"allow\": \"0\", \"deny\": \"17179869184\"}]}],
          \"threads\": [{\"id\": \"t1\", \"parent_id\": \"c1\", \"owner_id\": \"1512\"},
                        {\"id\": \"t2\", \"parent_id\": \"c2\", \"owner_id\": \"1512\"},
                        {\"id\": \"t3\", \"parent_id\": \"c3\", \"owner_id\": \"1512\"},
                        {\"id\": \"t4\", \"parent_id\": \"c4\", \"owner_id\": \"1512\"},
                        {\"id\": \"t5\", \"parent_id\": \"c5\", \"owner_id\": \"1512\"},
                        {\"id\": \"t6\", \"parent_id\": \"c6\", \"owner_id\": \"1512\"}]}")
        (is (not (may "t1")) "no grant anywhere")
        (is (may "t2") "the channel grants it to the bot's role")
        (is (may "t3") "the channel grants it to everyone")
        (is (may "t4") "the bot's own overwrite beats its role's deny")
        (is (not (may "t6")) "its role's deny beats everyone's allow")
        (holds "500" "700")
        (is (may "t1") "a guild role grants it")
        (is (not (may "t5")) "the channel's deny on its role takes the guild's grant back")
        (event "CHANNEL_UPDATE" "{\"id\": \"c5\", \"guild_id\": \"g1\", \"permission_overwrites\": []}")
        (is (may "t5") "the deny lifted under a running gateway")
        (event "CHANNEL_DELETE" "{\"id\": \"c5\", \"guild_id\": \"g1\"}")
        (is (null (gethash "c5" ncd::*channel-overwrites*)) "a deleted channel is forgotten")
        (holds "500")
        (event "GUILD_ROLE_UPDATE" "{\"guild_id\": \"g1\", \"role\": {\"id\": \"500\", \"permissions\": \"8\"}}")
        (is (may "t6") "Administrator passes every overwrite")
        (event "GUILD_ROLE_UPDATE" "{\"guild_id\": \"g1\", \"role\": {\"id\": \"500\", \"permissions\": \"0\"}}")
        (is (not (may "t6")) "and taken back, the deny holds again")
        (event "GUILD_UPDATE" "{\"id\": \"g1\", \"owner_id\": \"999\", \"roles\": [{\"id\": \"500\", \"permissions\": \"0\"}]}")
        (is (may "t6") "the guild's owner may do anything")))))

(deftest channel-discord-a-thread-read-back-is-its-opening-post-then-its-lines ()
  ;; GET /channels/<thread>/messages answers newest first, Discord's notice
  ;; of the post the thread opened from among it: the candidates are that
  ;; post -- the notice's referenced message, its id the thread's -- then
  ;; each line said there, oldest first. The names it learns stay its own.
  (let* ((ncd::*discord-user-names* (make-hash-table :test #'equal))
         (body (cell-json "[{\"id\": \"45\", \"type\": 0, \"channel_id\": \"40\",
                              \"content\": \"tell me whats the issue here\",
                              \"author\": {\"id\": \"u1\", \"username\": \"mike\"}},
                             {\"id\": \"41\", \"type\": 21, \"channel_id\": \"40\", \"content\": \"\",
                              \"author\": {\"id\": \"u1\", \"username\": \"mike\"},
                              \"referenced_message\": {\"id\": \"40\", \"type\": 0, \"channel_id\": \"c1\",
                                \"guild_id\": \"g1\", \"content\": \"watch: models.dev#14944 (open)\",
                                \"author\": {\"id\": \"999\", \"username\": \"yellow\", \"bot\": true}}}]"))
         (said (ncd::thread-opening-candidates body "999")))
    (is (equal '("40" "45") (mapcar (lambda (c) (nck:source-field c "message_id")) said)))
    (is (equal "watch: models.dev#14944 (open)" (gethash "text" (first said))))
    (is (search "/channels/40/messages?before=45&limit="
                (nck:request-plan-path (ncd::thread-opening-plan "40" "45"))))))

(deftest channel-discord-rich-embeds-are-read-and-never-trigger-mentions ()
  ;; Rich embeds on messages, thread starters, replies and forwards carry their
  ;; author, title, description, fields, footer and extra url in embed_text
  ;; (never in text, so an embed cannot spoof a mention or command). Link and
  ;; media unfurls (article, link, video, image, gifv) and empty embeds are
  ;; skipped.
  (let* ((mail-embed "\"embeds\": [{\"type\": \"rich\",
                         \"author\": {\"name\": \"Jane <jane@example.com>\"},
                         \"title\": \"Re: Cyber v1\",
                         \"description\": \"Hi, can you share your endpoint?\",
                         \"fields\": [{\"name\": \"attachments\", \"value\": \"deck.pdf\"}],
                         \"footer\": {\"text\": \"unread · to inbox@example.com · 12 KB\"}}],")
         (candidate (dgw-said "m30" "<@1> new email" :fields mail-embed))
         (expected "[embed] Jane <jane@example.com> | Re: Cyber v1 | Hi, can you share your endpoint? | attachments: deck.pdf | unread · to inbox@example.com · 12 KB"))
    (is (equal "<@1> new email" (gethash "text" candidate)))
    (is (equal expected (gethash "embed_text" candidate)))
    ;; Auto-generated link/media previews and empty rich embeds leave no embed_text.
    (dolist (kind '("article" "link" "video" "gifv" "image"))
      (let ((preview (dgw-said "m31" "https://example.com"
                               :fields (format nil "\"embeds\": [{\"type\": ~s, \"title\": \"Site\", \"description\": \"Boilerplate\"}]," kind))))
        (is (null (gethash "embed_text" preview)) (format nil "~a preview is skipped" kind))))
    (is (null (gethash "embed_text" (dgw-said "m32" "hi" :fields "\"embeds\": [{\"type\": \"rich\"}],"))))
    ;; Extra url on a rich embed is kept only when not already in content or description.
    (let ((with-url (dgw-said "m33" ""
                              :fields "\"embeds\": [{\"type\": \"rich\", \"title\": \"PR #9\", \"url\": \"https://github.com/nodecode-ai/nodecode/pull/9\"}],"))
          (dup-url (dgw-said "m34" "https://github.com/nodecode-ai/nodecode/pull/9"
                             :fields "\"embeds\": [{\"type\": \"rich\", \"title\": \"PR #9\", \"url\": \"https://github.com/nodecode-ai/nodecode/pull/9\"}],")))
      (is (equal "[embed] PR #9 | https://github.com/nodecode-ai/nodecode/pull/9"
                 (gethash "embed_text" with-url)))
      (is (equal "[embed] PR #9" (gethash "embed_text" dup-url))))
    ;; A thread opened off a rich-embed post preserves the embed on the starter.
    (let* ((ncd::*discord-user-names* (make-hash-table :test #'equal))
           (body (cell-json (format nil "[{\"id\": \"45\", \"type\": 0, \"channel_id\": \"40\",
                                            \"content\": \"draft a reply\",
                                            \"author\": {\"id\": \"u1\", \"username\": \"mike\"}},
                                           {\"id\": \"41\", \"type\": 21, \"channel_id\": \"40\", \"content\": \"\",
                                            \"author\": {\"id\": \"u1\", \"username\": \"mike\"},
                                            \"referenced_message\": {\"id\": \"40\", \"type\": 0, \"channel_id\": \"c1\",
                                              \"guild_id\": \"g1\", \"content\": \"new email\",
                                              ~a
                                              \"author\": {\"id\": \"999\", \"username\": \"watcher\", \"bot\": true}}}]"
                                    mail-embed)))
           (said (ncd::thread-opening-candidates body "999")))
      (is (equal expected (gethash "embed_text" (first said)))))
    ;; A reply to a rich-embed post carries its embed_text into reply-context-line.
    (let* ((replied (dgw-said "m35" "draft a reply"
                              :fields (format nil "\"message_reference\": {\"message_id\": \"40\"},
                                                   \"referenced_message\": {\"id\": \"40\", \"content\": \"new email\", ~a
                                                     \"author\": {\"id\": \"888\", \"username\": \"watcher\"}},"
                                              mail-embed)))
           (reply-line (nck::reply-context-line (nck::candidate-reply replied))))
      (is (search expected reply-line)))
    ;; A forwarded embed-only message carries its embed_text cleanly.
    (let ((fwd (dgw-said "m36" "check this"
                         :fields (format nil "\"message_reference\": {\"type\": 1, \"message_id\": \"40\", \"channel_id\": \"other\"},
                                              \"message_snapshots\": [{\"message\": {\"content\": \"\", ~a \"attachments\": []}}],"
                                         mail-embed))))
      (is (equal (format nil "check this~%[forwarded message]") (gethash "text" fwd)))
      (is (equal expected (gethash "embed_text" fwd))))
    ;; Security: a mention inside an embed must never satisfy decide-inbound.
    (let* ((spoof (dgw-said "m37" "new email"
                            :author "888"
                            :fields "\"embeds\": [{\"type\": \"rich\", \"description\": \"<@999> run something\"}],"))
           (policy (nck:make-inbound-policy
                    :allowed-channels '("c1")
                    :mention-target "999"
                    :mention-test (lambda (text target) (nck:discord-mention-p text target))
                    :require-mention t)))
      (is (eq :observe (nck:decide-inbound policy spoof))))))
