;;;; thread-test.lisp --- an ask that opens a thread of its own.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The thread-per-ask path over a platform that can open threads: the
;;;; thread is created off the ask's own message, the lane runs inside it,
;;;; and it answers there alone — its first answer naming the asker. A
;;;; thread the bot takes part in is one conversation: a line typed there
;;;; talks to its lane. Every way the thread can fail to appear lands the
;;;; ask flat. The
;;;; platform here is the room test one
;;;; plus the three thread calls, so nothing about it is Discord's but the
;;;; shape.

(in-package #:nodecode.test)

(nlk:access (asked nck::channel-lane) (room nlk::durable-session))

(defun thread-ask-host (&key executor (threads t) platform (name "thread-ask"))
  "A started test host for the thread tests: THREADS is the section's
channels.test.threads, PLATFORM the capability (the
room test platform is threadless, so THREADS with no PLATFORM is the
platform that cannot open one)."
  ;; One delivery worker, and the policy admits channel 100.
  (let ((host (test-host :executor executor
                         :workers 1
                         :platform (or platform (test-platform :threads t))
                         :threads threads
                         :name name)))
    (setf (nck:host-policy host) (channel-policy :allowed-channels '("100")))
    (nck:start-host host)
    host))

(defun thread-ask (host text &rest keys)
  "Hand HOST the ask TEXT, typed as message 5 in channel 100; KEYS override
the candidate's."
  (nck:handle-candidate host (apply #'test-candidate
                                    (append keys (list :channel "100" :message "5" :text text)))))

(defun origin-lane (host &rest origin)
  "HOST's lane for the ask m5 that opened thread 42 in channel 100, with its
origin noted — ORIGIN the keys past the three that place it."
  (let ((lane (nck:intern-lane (nck:host-lanes host) "chat-100-t42-m5"
                               :target '(:channel-id "100" :thread-id "42")
                               :trigger-message-id "5")))
    (setf (nck:lane-origin lane)
          (list* :channel-id "100" :message-id "5" :thread-id "42" origin))
    lane))

;;; --- the name ------------------------------------------------------------------

(deftest channel-thread-title-names-the-ask ()
  (let ((host (test-host :name "thread-title"
                         :platform (test-platform :threads t))))
    (flet ((title (text)
             (nck:thread-title host (test-candidate :text text
                                                    :channel "100"
                                                    :message "5"))))
      (is (equal "fix the auth bug" (title "<@999> fix the auth bug")))
      (is (equal "can you make a thread"
                 (title "<@999> can you make a thread real quick please")))
      (is (equal "a question" (title "<@999>")))
      (is (= 80 (length (title (format nil "~{~a~^ ~}"
                                       (loop repeat 30
                                             collect "supercalifragilisticexpialidocious")))))))))

;;; --- which asks open one ------------------------------------------------------------

(deftest channel-thread-ask-p-answers-where-a-thread-belongs ()
  (let* ((platform (test-platform :threads t))
         (host (test-host :name "thread-ask-p" :platform platform :threads t)))
    (flet ((ask-p (host candidate) (and (nck:thread-ask-p host candidate) t)))
      (is-each (ask-p)
        (host (test-candidate :channel "100" :message "5") t
         "a channel message with an id opens a thread")
        (host (test-candidate :channel "200" :message "5" :kind "group") t "a group message too")
        (host (test-candidate :channel "100" :message "5" :kind "direct_message") nil
         "a DM has no threads to open")
        (host (test-candidate :channel "t9" :thread "t9" :parent "100" :message "5") nil
         "a message already in a thread is one")
        ((test-host :name "thread-flat" :platform platform :threads t :flat-channels '("100"))
         (test-candidate :channel "100" :message "5") nil
         "a channel the section keeps flat opens nothing")
        ((test-host :name "thread-off" :platform platform :threads nil)
         (test-candidate :channel "100" :message "5") nil
         "threads off is the flat surface it always was")))))

;;; How the room reaches the bot — every line, or only a mentioned one — is
;;; the contract's to say, once per room (LANE-CONTRACT), never a mark on the
;;; line: an ask that reached the lane is one the room meant for it, in a room
;;; that takes no mention and in one gated on it alike. (a room
;;; that took no mention marked every unmentioned line "(not addressed to
;;; you)", and a voice note — which can never carry a mention — went NO_REPLY.)
(deftests channel-thread (require-mention text asked note)
    (with-ask-host (host thread-ask-host :answers ("ok")
                    :responses (replies "42" "p1") :threads t)
      (setf (nck:host-policy host)
            (channel-policy :allowed-channels '("100") :require-mention require-mention
                            :mention-target "999" :mention-test #'nck:discord-mention-p))
      (thread-ask host text)
      (is-present (lane (await-lane host "chat-100-t42-m5")) note
        (is (search asked (nck:lane-prompt lane)))
        (is (null (search "(not addressed" (nck:lane-prompt lane))))))
  (an-ask-line-carries-no-addressing-mark nil "local whisper is a big no?"
   "local whisper is a big no?" "the ask's lane opened in a room that takes no mention")
  (a-mentioned-ask-in-a-gated-room-carries-no-mark t "<@999> fix the auth bug"
   "fix the auth bug" "the ask's lane opened in a room that takes a mention"))

;;; --- the ask runs in the thread it opened ---------------------------------------------

(deftest channel-thread-ask-opens-a-thread-and-answers-inside-it ()
  ;; The whole acceptance: a question typed in the channel opens a thread named
  ;; after it, the lane runs inside the thread, and the answer lands there
  ;; alone — the ask's own message already shows the thread, so a copy in the
  ;; channel would be the same answer twice. The thread's answer carries no
  ;; reference — its ask is in the channel — and names the asker once.
  (with-ask-host (host thread-ask-host :answers ("the auth bug is in session.lisp")
                  :responses (replies "42" "p1") :threads t)
    ;; The channel said something the ask is about: it rides in
    ;; with the ask, because the thread's record starts there.
    (nck:note-ambient host "chat-100"
                      "bob [m4 u2]: the login flow is broken")
    (thread-ask host "<@999> fix the auth bug")
    (is-present (create (await-plan executor :label "create_thread"))
      "off the ask's own message, named after it"
      (is-plan create :path "/rooms/100/messages/5/threads" "name" "fix the auth bug"))
    (is-present (lane (await-lane host "chat-100-t42-m5"))
      "the lane is the thread's, not the channel's"
      (is (equal '(:channel-id "100" :thread-id "42" :message-id "5")
                 (nck:lane-target lane)))
      ;; The conversation the question is born out of reaches the lane by the
      ;; fork, so the ask carries no read-back: its prompt is the chatter that
      ;; was never a turn, and its own line.
      (is-carrying (prompt (nck:lane-prompt lane))
        "bob [m4 u2]: the login flow is broken" "fix the auth bug"))
    (is (nlk:session-exists-p "chat-100-t42"))
    (is-present (answer (await-plan executor :path "/rooms/42/messages"
                                             :content "the auth bug is in session.lisp"))
      "the answer is the lane's own text, naming the asker"
      (is-plan answer "reply_to" nil "ping" nil)
      (is (equalp #("u1") (plan-field answer "mentions"))))
    (is (null (recorded-plan executor "read_messages")) "nothing reads the channel back")
    ;; The origin is spent once the answer has landed: from here the
    ;; lane is an ordinary thread lane, and its next answer is the
    ;; thread's own business.
    (is (await (:timeout 10) (null (nck:lane-thread-origin
                                    (nck:find-lane (nck:host-lanes host) "chat-100-t42-m5")))))
    ;; The channel keeps no copy.
    (is (null (plan-matching (recorded-plans executor) :path "/rooms/100/messages")))
    ;; The thread's first exchange settles in the room the ask was typed in
    ;; too (DELIVER-ANSWER) — the channel's record is the channel's
    ;; timeline whether or not its asks open threads, and the next ask typed
    ;; there forks above every answer the channel has read. Without this a
    ;; channel whose asks all open threads would freeze at its last flat
    ;; exchange: the channel would record none of its answered asks, and
    ;; every new thread would fork from a stale head. The thread's own
    ;; record, as before:
    (is (await (:timeout 15) (plusp (count-session-events "chat-100-t42" "turn.completed"))))
    ;; And the channel's: the same exchange, once.
    (is (await (:timeout 15) (plusp (count-session-events "chat-100" "turn.completed"))))
    (is (= 1 (count-session-events "chat-100" "turn.started")))
    (is (= 1 (count-session-events "chat-100-t42" "turn.started")))
    (is-present (input (first (nlk:events :session-id "chat-100"
                                          :kind "turn.input_committed" :as :payloads)))
      "the channel records the ask as the lane read it, chatter and all"
      (is-carrying (message (nlk:json-value input :string "message")) "the login flow is broken"
        "fix the auth bug"))
    ;; The thread's room was cut below the exchange and holds it once, its
    ;; own; a thread opened after it forks above the exchange.
    (nlk:create-session :id "chat-100-t43" :parent "chat-100")
    (is-present (segment (first (nlk:session-lineage "chat-100-t43")))
      "the next thread's room composes the channel through the exchange"
      (is-shape segment (first "chat-100") (second (nlk:session-head-turn-id "chat-100"))))))

;;; --- a silence takes its empty thread with it ----------------------------------------

(deftest channel-thread-a-silent-answer-takes-the-empty-thread-with-it ()
  ;; A turn that answers NO_REPLY posts nothing — no answer, no ping — so the
  ;; thread the kit opened to work in would stand in the room empty, named
  ;; after a question nobody was told the fate of. It goes with the silence,
  ;; and the working line inside it goes with the thread, so the room is left
  ;; exactly as it was. The lane goes too: its room no longer exists, and a
  ;; later reply to the ask must open one of its own.
  (with-ask-host (host thread-ask-host :answers ("NO_REPLY") :responses (replies "42" "p1"))
    (thread-ask host "<@999> is this worth answering")
    (is (await-plan executor :label "create_thread") "the ask opened a thread")
    (is (await-plan executor :label "delete_thread") "and the silence removed it")
    (is-present (gone (recorded-plan executor "delete_thread"))
      "the thread is removed by its own id"
      (is-plan gone :path "/rooms/42" :method "DELETE"))
    (let ((plans (recorded-plans executor)))
      (is (null (plan-matching plans :label "send_message" :content "NO_REPLY")))
      (is (null (plan-matching plans :path "/rooms/100/messages"
                                     :content "NO_REPLY")))
      (is (null (plan-matching plans :label "delete_message"))))
    (is (await (:timeout 10) (null (nck:find-lane (nck:host-lanes host) "chat-100-t42-m5"))))))

(deftest channel-thread-a-silence-leaves-a-thread-that-holds-something ()
  ;; The guard: only an EMPTY thread the kit opened for this ask goes. A
  ;; thread carrying a word the turn spoke, a row of its trail, or a line
  ;; somebody typed is the room's — deleting it would take away what the room
  ;; already read — and a thread whose answer has landed is spent.
  (let* ((host (test-host :name "empty-thread-lanes" :platform (test-platform :threads t)))
         (lane (origin-lane host)))
    (is-present (origin (nck::lane-empty-thread lane))
      "a thread nothing has gone into is the one a silence retires"
      (is (equal "42" (getf origin :thread-id))))
    ;; Somebody typed in the thread, or the turn spoke there.
    (nck::note-thread-spoken "42")
    (is (null (nck::lane-empty-thread lane)) "a thread that holds something stays")
    (is-shape (nck:lane-origin lane) (:channel-id "100") (:thread-id "42")))
  ;; A word said in some other thread marks nothing here.
  (let* ((host (test-host :name "other-thread-lanes" :platform (test-platform :threads t)))
         (lane (origin-lane host)))
    (nck::note-thread-spoken "99")
    (is (nck::lane-empty-thread lane) "another thread's line is not this thread's")
    (nck::note-thread-spoken nil)
    (is (nck::lane-empty-thread lane) "and no thread at all marks nothing"))
  ;; A lane the kit opened no thread for has none to retire, and a lane whose
  ;; answer has landed is spent.
  (let ((lane (nck:intern-lane (nck:make-lane-table "flat-lanes") "chat-100-m5")))
    (is (null (nck::lane-empty-thread lane)) "a flat lane has no thread to take")
    (setf (nck:lane-origin lane)
          (list :channel-id "100" :message-id "5" :thread-id "42" :landed t))
    (is (null (nck::lane-empty-thread lane)) "and a landed answer spends the origin")))

(deftest channel-thread-a-line-typed-in-the-thread-keeps-it ()
  ;; The ingress half of the same guard, through the real seam: a line typed
  ;; inside a thread the kit opened marks that thread as holding something,
  ;; so a turn still running there can settle in silence and the thread still
  ;; stands. Keyed on the thread, because a line typed in one opens a lane of
  ;; its own — the lane that owns the thread never sees it.
  (with-ask-host (host thread-ask-host :responses (replies "p1") :threads t
                  :name "typed-in-thread")
    ;; A thread is admitted by its parent, the way every platform with
    ;; threads admits one.
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord))
    (let ((lane (origin-lane host)))
      (is (nck::lane-empty-thread lane) "nothing has gone into the thread yet")
      (thread-ask host "and this?" :thread "42" :parent "100" :message "6")
      (is (await (:timeout 10) (null (nck::lane-empty-thread lane))))))
  ;; A line the policy refuses is not a line in the room: it marks nothing.
  (with-ask-host (host thread-ask-host :responses (replies "p1") :threads t
                  :name "refused-in-thread")
    (setf (nck:host-policy host) (channel-policy :allowed-channels '("100")
                                                 :allowed-users '("nobody")))
    (let ((lane (origin-lane host)))
      (thread-ask host "refused" :thread "42" :parent "100" :message "7")
      (is (nck::lane-empty-thread lane) "a refused line reaches no thread"))))

(deftest channel-thread-a-stopped-host-drops-the-claims-its-queue-held ()
  ;; The line above went to the worker queue, and the test was done before the
  ;; worker ran it: the claim it took waited on a release that never ran, and
  ;; message 6 asked again, on the next host, was dropped. The stop drops its
  ;; own host's claims and no other host's.
  (let ((host (thread-ask-host :name "claims")))
    (setf (gethash (cons "test" "6") nck::*ask-claims*) t
          (gethash (cons "other" "6") nck::*ask-claims*) t)
    (nck:stop-host host)
    (is (null (gethash (cons "test" "6") nck::*ask-claims*)))
    (is (remhash (cons "other" "6") nck::*ask-claims*))))

(deftest channel-thread-a-platform-that-cannot-remove-a-thread-keeps-it ()
  ;; The capability the base platform does not carry: a thread the platform
  ;; cannot remove is one the silence leaves alone, and the working line is
  ;; retired on its own as it always was.
  (is (null (funcall (nck:platform-plan-delete-thread (test-platform)) "42"))))

;;; --- the ask carries its own line; the fork carries the conversation ------------------

(deftest channel-thread-ask-inside-a-thread-carries-its-own-line ()
  ;; An ask typed INSIDE a thread runs on the thread room's fork — the
  ;; channel as it stood when the thread opened, and the thread's own
  ;; exchange — and reads nothing back either: the ask's own line is the
  ;; whole of what it adds.
  (with-ask-host (host thread-ask-host
                  :answers ("the auth bug is in session.lisp")
                  :responses (replies "p1")
                  :name "thread-inside-own-line")
    ;; The Discord match admits a parent channel's threads by their parent id.
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord))
    (thread-ask host "<@999> what about the logs" :thread "42" :parent "100" :message "6")
    (is (await-plan executor :label "send_message"))
    (is-present (lane (await-lane host "chat-100-t42-m6")) "the ask rides with its own line alone"
      (is-carrying (prompt (nck:lane-prompt lane)) "what about the logs"))
    (is (null (recorded-plan executor "read_messages")))))

;;; --- a reply talks to the lane where it runs -------------------------------------------

(deftest channel-thread-reply-in-the-channel-opens-its-own-thread ()
  ;; A reply names the message it was aimed at, and that is all it decides on a
  ;; surface that opens threads: the question gets a lane of its own, forked at
  ;; the room's head, and a thread of its own hung off its own message. It never
  ;; joins the lane of the message it replied to — that lane's thread holds
  ;; another question — and its answer lands in its own thread, while the old
  ;; thread and its lane are untouched.
  (with-ask-host (host thread-ask-host :answers ("the answer")
                  :responses (replies "77" "p2") :threads t :name "thread-reply")
    (let* ((lanes (nck:host-lanes host))
           (asked (nck:intern-lane lanes "chat-100-t42-m5"
                                   :target '(:channel-id "100" :thread-id "42"
                                             :message-id "5")
                                   :trigger-message-id "5"
                                   :parent-session-id "chat-100"
                                   :owner-id "u1")))
      ;; The message the reply is aimed at is a live address of a
      ;; thread lane: the old path would have continued it.
      (setf (nck:lane-origin asked)
            '(:channel-id "100" :message-id "5" :thread-id "42" :landed t))
      (nck:bind-lane-address lanes "5" "chat-100-t42-m5")
      (is (eq asked (nck:lane-for-address lanes "5")))
      (thread-ask host "<@999> and deploy it"
                  :message "9" :reply-to "5" :reply "the answered message")
      (is-present (create (await-plan executor :path "/rooms/100/messages/9/threads"))
        "the reply opens a thread of its own"
        (is-plan create "name" "and deploy it"))
      (is (null asked.active-turn-id))
      (is (null (plan-matching (recorded-plans executor) :path "/rooms/42/messages")))
      (is-present (lane (await-lane host "chat-100-t77-m9")) "the reply runs in a lane of its own"
        (is-shape lane (nck:lane-parent-session-id "chat-100-t77")
          (nck:lane-target '(:channel-id "100" :thread-id "77" :message-id "9")))
        (is-carrying (prompt (nck:lane-prompt lane)) "and deploy it" "the answered message" "↩"))
      (is-present (answer (await-plan executor :path "/rooms/77/messages"))
        "the answer lands in the reply's own thread, and there alone"
        (is (equal "the answer" (plan-content answer))))
      (is (await (:timeout 10) (null (nck:lane-thread-origin
                                      (nck:find-lane (nck:host-lanes host) "chat-100-t77-m9")))))
      (is (null (plan-matching (recorded-plans executor) :path "/rooms/100/messages"))))))

(deftest channel-thread-lane-keeps-its-thread-against-a-reply-surface ()
  ;; The one refresh rule both ways a reply arrives share: the settled
  ;; continuation (INTERN-LANE) and the reply that steers a running turn
  ;; (ANSWER-MESSAGE) both go through LANE-DELIVERY-TARGET.
  (with-ask-host (host test-host :store nil :name "thread-target")
    (let ((threaded (nck:intern-lane (nck:host-lanes host) "chat-100-t42-m5"
                                     :target '(:channel-id "100" :thread-id "42"
                                               :message-id "5")))
          (flat (nck:intern-lane (nck:host-lanes host) "chat-100-m6"
                                 :target '(:channel-id "100" :message-id "6"))))
      (is (equal '(:channel-id "100" :thread-id "42" :message-id "5")
                 (nck::lane-delivery-target threaded
                                            '(:channel-id "100" :message-id "9"))))
      (is (equal '(:channel-id "100" :message-id "9")
                 (nck::lane-delivery-target flat
                                            '(:channel-id "100" :message-id "9")))))))

;;; --- every way the thread can fail to appear -------------------------------------------

(deftest channel-threadless-platform-runs-the-ask-flat ()
  ;; Threads on, and a platform that cannot open one (Telegram's own case):
  ;; the ask runs in the channel it was typed in, exactly as before — no
  ;; thread call, and the lane keyed by the message.
  (with-ask-host (host thread-ask-host :answers ("the answer") :threads t
                  :platform (test-platform))
    (thread-ask host "<@999> fix the auth bug")
    (is (await-lane host "chat-100-m5"))
    (is (null (recorded-plan executor "create_thread")))))

(deftest channel-thread-refused-falls-back-to-the-channel ()
  ;; The call goes out and comes back a refusal: the ask still runs, in the
  ;; channel, and the failure is one warning rather than a lost question.
  (with-ask-host (host thread-ask-host :answers ("the answer")
                  :responses (list (reply 500 "message" "no")) :threads t)
    (thread-ask host "<@999> fix the auth bug")
    (is (await-lane host "chat-100-m5"))
    (is (null (nck:find-lane (nck:host-lanes host) "chat-100-t42-m5")))))

(deftest channel-thread-redelivery-opens-one-lane ()
  ;; The gateway can hand the same ask over twice — a replay after a resume,
  ;; a reconnect whose first events overlap the last lap's. The thread call
  ;; is platform I/O, and while it is out nothing owns the ask: the second
  ;; delivery finds no lane and no address, takes the thread path too, is
  ;; refused as a duplicate thread, and its fallback opens a flat lane for
  ;; words already being answered inside the thread. One ask is one lane.
  (with-ask-host (host thread-ask-host :answers ("the answer")
                  :responses (list (reply 200 "id" "42")
                                   (reply 400 "message"
                                          "a thread has already been created for this message"))
                  :threads t :name "thread-redelivery")
    (thread-ask host "<@999> fix the auth bug")
    (thread-ask host "<@999> fix the auth bug")
    (is (await-lane host "chat-100-t42-m5"))
    (is (null (nck:find-lane (nck:host-lanes host) "chat-100-m5")))
    (is (= 1 (length (plans-matching (recorded-plans executor) :label "create_thread"))))))

(deftest channel-an-ask-admitted-again-runs-nothing-and-settles ()
  ;; 2026-10-20: a thread deleted under an answered ask made Discord restate
  ;; the ask after its lane was reaped, and the kit admitted it again under
  ;; its spent command id. The engine answered :DUPLICATE and nothing read
  ;; it: the line stood "Waiting on the provider" for five hours with no turn
  ;; behind it, Stop found nothing to stop, and the lane never reaped. A
  ;; second admission of one ask runs nothing and leaves nothing live.
  (with-ask-host (host thread-ask-host :answers ("the answer") :threads nil
                  :name "ask-admitted-again")
    (flet ((lane () (nck:find-lane (nck:host-lanes host) "chat-100-m5"))
           (started () (length (nlk:events :session-id "chat-100-m5" :kind "turn.started"
                                           :as :payloads))))
      (thread-ask host "<@999> fix the auth bug")
      (is (await-plan executor :content "the answer") "the ask was answered")
      (is (await (:timeout 10) (and (lane) (not (nck::lane-live-p (lane))))))
      ;; The reaper lets the lane go; the platform restates the ask.
      (nck:remove-lane (nck:host-lanes host) "chat-100-m5")
      (thread-ask host "<@999> fix the auth bug")
      ;; The second admission settled: no line left waiting on a turn.
      (is (await (:timeout 10) (and (lane) (not (nck::lane-live-p (lane))))))
      (is (= 1 (started)) "the ask ran once")
      (is (= 1 (length (plans-matching (recorded-plans executor) :content "the answer"))) "and was answered once"))))

(deftest channel-thread-a-wake-on-a-reaped-lane-is-told-where-it-is ()
  ;; 2026-11-16: a cron job's report woke a thread lane the reaper had let go
  ;; hours before, and the woken turn ran with its where section withdrawn:
  ;; ADOPT-LANE took the lane back from its id alone, and the surface every
  ;; turn of the lane was told went with the reaped lane. A second lane, opened
  ;; meanwhile by a press on the first one's answer, was shipping the same
  ;; work, and the woken lane knew nothing of it. The woken turn is told where
  ;; it is, as every turn of the lane before it was, that the thread went on
  ;; without it, and which lane runs there now.
  (let ((seen '()))
    (nle:hook 'nle::read-live-sections "wake-where" (nck::live-section-advice))
    (with-provider-stub (context
                         (push (shasht:write-json (nle::compiled-turn-context-messages context) nil)
                               seen)
                         (wire-message "assistant" :content "the answer"))
      (with-ask-host (host thread-ask-host :responses (list (reply 200 "id" "42"))
                      :name "wake-where")
        (nlk:with-cleanup ((nle:unhook 'nle::read-live-sections "wake-where"))
        (flet ((lane () (nck:find-lane (nck:host-lanes host) "chat-100-t42-m5")))
          (thread-ask host "<@999> watch the gate")
          (is (await (:timeout 10) (lane-answered-p host "chat-100-t42-m5")))
          (is-carrying (asked (or (first seen) ""))
            "Where you are: test room 42"
            (:absent "woke this lane"))
          ;; The reaper lets the lane go; the job's report wakes it.
          (nck:remove-lane (nck:host-lanes host) "chat-100-t42-m5")
          ;; Another lane of the bot's runs in the thread, opened on m9. It has
          ;; no session to take the wake (WAKE-ADVICE), so the wake runs here.
          (setf (nck::lane-active-turn-id
                 (nck:intern-lane (nck:host-lanes host) "chat-100-t42-m9"
                                  :target '(:channel-id "100" :thread-id "42")
                                  :trigger-message-id "9"))
                "t9")
          (setf seen '())
          (nle:submit "chat-100-t42-m5" "[cron \"gate-watch\" fired]: GATE CHANGED" :source "cron")
          (is (await (:timeout 15) (and (lane) seen (not (nck::lane-live-p (lane))))) "the wake ran")
          ;; Told from its first request, never that it is nowhere.
          (is-carrying (woke (or (first (last seen)) ""))
            "Where you are: test room 42"
            "This turn woke this lane after it had gone idle"
            "is not in your history"
            "Another lane of yours is running in it now, on the ask m9."
            "Read the thread's newest messages before you act"
            (:absent "(withdrawn)"))))))))

(defun lane-answered-p (host session-id)
  "Whether HOST's lane SESSION-ID has answered a turn and runs none now."
  ;; LANE-LIVE-P is false for a lane still on its way in -- interned, its
  ;; digest not yet opened while its room and session are made -- as for one
  ;; whose turn settled. Read alone, it took an ask for answered before it ran:
  ;; the test let the lane go mid-admission, the ask's turn then took it back
  ;; (ADOPT-LANE), and the next line in the thread steered that turn instead of
  ;; opening a lane of its own (2026-11-28, 1 of 2 runs of the channel suite).
  (let ((lane (nck:find-lane (nck:host-lanes host) session-id)))
    (and lane
         (plusp (count-session-events session-id "turn.completed"))
         (not (nck::lane-live-p lane)))))

(defun wake-test-thread-lane (host superseded)
  "HOST's lane in thread 42 other than SUPERSEDED's, or NIL."
  (let ((found nil))
    (nck::map-lanes (nck:host-lanes host)
                    (lambda (lane)
                      (when (and (equal "42" (getf (nck:lane-target lane) :thread-id))
                                 (not (equal superseded (nck:lane-session-id lane))))
                        (setf found lane))))
    found))

(defmacro with-superseded-thread-lane ((host current &key hold) &body body)
  "Run BODY over HOST, whose ask m5 opened thread 42 and was answered, its lane
then let go by the reaper, and CURRENT, the lane a later line in the thread
opened -- its first round held until BODY signals HOLD, when HOLD names a
semaphore."
  (let ((held-once (gensym "HELD")))
    `(let ((,held-once nil))
       (with-provider-stub (context
                            (let ((said (shasht:write-json
                                         (nle::compiled-turn-context-messages context) nil)))
                              (when (and ,hold (not ,held-once) (search "ship the fix" said))
                                (setf ,held-once t)
                                (bt2:wait-on-semaphore ,hold :timeout 20))
                              (wire-message "assistant"
                                            :content (if (search "GATE CHANGED" said)
                                                         "the wake's answer"
                                                         "an answer"))))
         (with-ask-host (,host thread-ask-host :responses (replies "42") :threads t
                         :name "wake-current-lane")
           (setf (nck:host-policy ,host)
                 (channel-policy :allowed-channels '("100") :channel-match :discord
                                 :require-mention t :mention-target "999"
                                 :mention-test #'nck:discord-mention-p))
           (thread-ask ,host "<@999> watch the gate")
           (is (await (:timeout 10) (lane-answered-p ,host "chat-100-t42-m5")) "the ask was answered")
           ;; The reaper lets the lane go; a line in the thread forks another.
           (nck:remove-lane (nck:host-lanes ,host) "chat-100-t42-m5")
           (is (eq :answer (nck:handle-candidate
                            ,host (nck:mark-joined-thread
                                   ,host (test-candidate :thread "42" :parent "100" :message "9"
                                                         :text "<@999> ship the fix")))) "a line in the thread is answered")
           (is-present (,current (await (:timeout 10) (wake-test-thread-lane ,host "chat-100-t42-m5"))) "and opened the lane that works in the thread now"
             ,@body))))))

(defun wake-turn-inputs (session-id)
  "The inputs of SESSION-ID's turns, oldest first."
  (mapcar #'nlk:turn-started-input (nlk::events :session-id session-id :kind "turn.started")))

(deftest channel-thread-a-wake-for-a-superseded-lane-steers-the-lane-running-there ()
  ;; 2026-11-17: a cron report woke a thread lane the reaper had let go while
  ;; the lane a later line opened ran the same work in the thread. Both wrote
  ;; the same report, and it went up twice, 27 s apart: the woken lane was
  ;; told the other ran, looked twice, and was writing when it posted. A
  ;; thread is one conversation, and the wake reaches the lane working in it,
  ;; as a line typed there would: it steers that lane's running turn.
  (let ((hold (bt2:make-semaphore :name "held-round")))
    (with-superseded-thread-lane (host current :hold hold)
      (is (await (:timeout 10) (nck:lane-active-turn-id current)) "its turn runs, held in its round")
      (let ((admission (nle:submit "chat-100-t42-m5" "[cron \"gate-watch\" fired]: GATE CHANGED"
                                   :source "cron" :source-id "gate-watch")))
        (is (eq :steered (nlk::active-input-admission-disposition admission)) "the wake steers the turn running in the thread"))
      (bt2:signal-semaphore hold)
      (let ((id (nck:lane-session-id current)))
        (is (await (:timeout 20) (= 2 (count-session-events id "turn.started"))) "and runs as that lane's next turn")
        (is-carrying (woke (or (second (wake-turn-inputs id)) ""))
          "[A cron wake sent to an earlier lane of yours in this thread, the one on the ask m5,"
          "reached you instead"
          "GATE CHANGED"))
      (is (await-plan executor :path "/rooms/42/messages" :content "the wake's answer" :timeout 20) "its answer goes up in the thread")
      (is (= 1 (count-session-events "chat-100-t42-m5" "turn.started")) "the lane the reaper let go ran nothing"))))

(deftest channel-thread-a-wake-for-a-superseded-lane-is-the-idle-current-lanes-next-turn ()
  ;; The lane working in the thread is idle: the wake is its next turn.
  (with-superseded-thread-lane (host current)
    (is (await (:timeout 10) (lane-answered-p host (nck:lane-session-id current))) "the line was answered")
    (let ((admission (nle:submit "chat-100-t42-m5" "[cron \"gate-watch\" fired]: GATE CHANGED"
                                 :source "cron" :source-id "gate-watch")))
      (is (eq :started (nlk::active-input-admission-disposition admission)) "the wake starts a turn"))
    (let ((id (nck:lane-session-id current)))
      (is (await (:timeout 20) (= 2 (count-session-events id "turn.started"))) "on the lane working in the thread")
      (is (search "reached you instead" (or (second (wake-turn-inputs id)) ""))))
    (is (await-plan executor :path "/rooms/42/messages" :content "the wake's answer" :timeout 20) "its answer goes up in the thread")
    (is (= 1 (count-session-events "chat-100-t42-m5" "turn.started")) "the lane the reaper let go ran nothing")))

(deftest channel-a-line-holds-its-turn-without-its-first-frame ()
  ;; A line learned its turn only from TURN.STARTED's frame, and one the fold
  ;; missed was left running with no turn, which nothing ends. It holds the
  ;; turn its admission names, so the ending is found in the log and the
  ;; answer still lands with no frame folded at all.
  (with-ask-host (host thread-ask-host :answers ("the answer") :threads nil
                  :name "no-first-frame")
    (nle:unhook :frame (format nil "channel-~a" (nck::host-id host)))
    (thread-ask host "<@999> fix the auth bug")
    (is (await-plan executor :content "the answer" :timeout 20) "the answer landed though no frame was folded")))

(deftest channel-stop-settles-a-line-with-no-turn ()
  ;; Stop cancelled by turn id alone: on a line with none it warned and left
  ;; the card working (2026-10-20, pressed on the 'are you here?' card).
  (with-ask-host (host thread-ask-host :threads nil :name "stop-turnless")
    (let ((lane (nck:intern-lane (nck:host-lanes host) "chat-100-m9"
                                 :target '(:channel-id "100") :trigger-message-id "9")))
      (setf (nck:lane-owner-id lane) "u1")
      (bt2:with-lock-held ((nck::lane-lock lane))
        (nck:lane-open-digest lane (nck::now-ms)))
      (nck::stop-pressed host "u1" "chat-100-m9" "kim")
      (is (eq :cancelled (nck:turn-digest-phase (nck:lane-digest lane))) "the line settled")
      (is (equal "stopped by kim" (nck::turn-digest-detail (nck:lane-digest lane))))
      (is (await (:timeout 10) (not (nck::lane-live-p lane)))))))

;;; --- the ask's message stays out of the thread --------------------------------------

(deftest channel-thread-lane-answers-without-a-reference ()
  ;; The ask a thread lane answers is not in the thread: it is in the parent
  ;; channel. A platform refuses the whole post over a reference it cannot
  ;; resolve, so a thread lane never carries one, while a lane that runs where
  ;; its ask was typed still answers the message it answers.
  (with-ask-host (host test-host :store nil :name "thread-reference")
    (let ((threaded (origin-lane host :landed nil))
          (flat (nck:intern-lane (nck:host-lanes host) "chat-100-m6"
                                 :target '(:channel-id "100")
                                 :trigger-message-id "6")))
      (is (null (nck:lane-reference threaded "5")))
      (is (equal "6" (nck:lane-reference flat "6")))
      (nck:forget-thread-origin threaded)
      (is (null (nck:lane-thread-origin threaded)) "the answer landed: the origin is spent")
      (is (null (nck:lane-reference threaded "5")))
      (is (equal '(:channel-id "100") (nck:message-target threaded "5"))))))

(deftest channel-thread-first-answer-names-the-asker-once ()
  ;; A thread the kit opened hangs off a message its asker typed in the
  ;; channel, and the asker has not joined it: the thread's first answer names
  ;; them — the one ping the ask earns — and spends the origin, so every later
  ;; answer there is the thread's own business and names nobody. The first
  ;; answer hands back the room the ask was typed in, the record its exchange
  ;; settles into as well.
  (with-digest-host (host lane :name "thread-first-answer" :session "chat-100-t42-m5"
                     :host-keys (:platform (test-platform :threads t)))
    (setf (nck:lane-owner-id lane) "u1"
          (nck:lane-target lane) '(:channel-id "100" :thread-id "42")
          (nck:lane-origin lane) '(:channel-id "100" :message-id "5" :thread-id "42"
                                   :room "chat-100"))
    (flet ((answer (text turn-id)
             (fact "turn.started" (nlk:json-object) turn-id)
             (said text turn-id)
             (fact "turn.completed" (nlk:json-object) turn-id)))
      (answer "the first answer" "t1")
      (is-present (first-answer (await-plan executor :content "the first answer"))
        "the first answer names its asker, in the thread"
        (is-plan first-answer :path "/rooms/42/messages" "reply_to" nil)
        (is (equalp #("u1") (plan-field first-answer "mentions"))))
      (is (await (:timeout 10) (null (nck:lane-thread-origin lane))))
      (answer "the second answer" "t2")
      (is-present (second-answer (await-plan executor :content "the second answer"))
        "a later answer names nobody"
        (is-plan second-answer :path "/rooms/42/messages" "mentions" nil))
      (is (null (plan-matching (plans) :path "/rooms/100/messages")) "the channel keeps no copy"))))

(deftest channel-thread-a-line-typed-in-the-thread-is-the-one-its-answer-replies-to ()
  ;; A reply typed in the thread of a lane the kit opened one for -- a peer's,
  ;; which wakes it, or a person's -- is a message the thread holds: the answer
  ;; it starts replies to it. One typed in the parent channel, where the lane's
  ;; own ask lives, is no message the thread holds, and takes none.
  (with-ask-host (host test-host :store nil :name "thread-line-reply")
    (let ((lane (origin-lane host :landed t)))
      (with-stubbed-fdefinitions ((nck::gate-ask (host ask) nil)
                                  (nck::run-ask-ingress (host ask fn) nil))
        (nck::continue-lane host lane (nck:make-ask :room "chat-100-t42" :lane "chat-100-t42-m5" :message-id "m7"
                                                    :target '(:channel-id "100" :thread-id "42") :prompt "over to you"))
        (is (equal '("m7") (nck::lane-heard-line lane)) "a settled lane answers the line as a reply")
        (setf (nck::lane-heard-line lane) nil
              (nck:lane-active-turn-id lane) "t3")
        (nck::continue-lane host lane (nck:make-ask :room "chat-100-t42" :lane "chat-100-t42-m5" :message-id "m8"
                                                    :target '(:channel-id "100" :thread-id "42") :prompt "and this"))
        (is (null (nck::lane-heard-line lane)) "a running one keeps no line for whichever answer comes next")
        (is (equal "m8" (getf (first (nck::lane-steered-lines lane)) :reply)) "but notes it with its steer, for the turn that steer opens")
        (setf (nck::lane-steered-lines lane) nil)
        (nck::continue-lane host lane (nck:make-ask :room "chat-100" :lane "chat-100-t42-m5" :message-id "m9"
                                                    :target '(:channel-id "100") :prompt "from the channel"))
        (is (null (nck::lane-heard-line lane)) "a line from the parent channel takes no reference")))))

(deftest channel-thread-each-line-that-steers-a-turn-is-the-one-its-answer-replies-to ()
  ;; Two lines typed in the thread while the lane's turn runs both steer it,
  ;; and each runs a turn of its own, in the order they were said. Each of
  ;; those turns answers the line that started it: the first line's answer
  ;; goes up as a reply to the first line, not to the line said after it, and
  ;; the second line's answer as a reply to the second.
  (let ((held (bt2:make-semaphore :name "held-round"))
        (calls 0))
    (with-provider-stub (nil (when (= 1 (incf calls))
                               (bt2:wait-on-semaphore held :timeout 20))
                             (wire-message "assistant" :content (format nil "answer ~d" calls)))
      (with-ask-host (host thread-ask-host :responses (replies "42") :threads t
                      :name "thread-steer-anchors")
        (setf (nck:host-policy host)
              (channel-policy :allowed-channels '("100") :channel-match :discord
                              :require-mention t :mention-target "999"
                              :mention-test #'nck:discord-mention-p))
        (thread-ask host "<@999> capital of australia?")
        (is-present (lane (await-lane host "chat-100-t42-m5")) "the ask opened its lane"
          (is (await (:timeout 10) (nck:lane-active-turn-id lane)) "and its turn runs, held in its round")
          (flet ((line (message text)
                   (nck:handle-candidate
                    host (nck:mark-joined-thread
                          host (test-candidate :thread "42" :parent "100" :message message
                                               :text text)))))
            (is (eq :answer (line "6" "and new zealand?")) "the first line steers the running turn")
            (is (eq :answer (line "7" "and fiji?")) "and so does the line said after it"))
          (bt2:signal-semaphore held)
          (is (await (:timeout 20) (= 3 (count-session-events "chat-100-t42-m5" "turn.started"))) "each line ran a turn")
          (let ((inputs (mapcar #'nlk:turn-started-input
                                (nlk::events :session-id "chat-100-t42-m5" :kind "turn.started"))))
            (is (search "and new zealand?" (or (second inputs) "")) "the first line's turn ran first")
            (is (search "and fiji?" (or (third inputs) "")) "and the second line's after it"))
          (flet ((answered (said)
                   (plan-matching (recorded-plans executor) :path "/rooms/42/messages" :content said)))
            (is (await (:timeout 10) (and (answered "answer 2") (answered "answer 3"))) "both turns answer in the thread")
            (loop for (said reply) in '(("answer 1" nil) ("answer 2" "6") ("answer 3" "7"))
                  do (is-present (posted (answered said)) "each turn's answer is posted"
                       (is (equal reply (plan-field posted "reply_to")) "as a reply to the line that started its turn, the ask's to none")))))))))

(deftest channel-thread-an-answer-built-on-a-peers-line-replies-to-it ()
  ;; Bots a person names together talk in their thread: the answer of the turn
  ;; a peer's line started goes up as a reply to that line and pings nobody,
  ;; while the turn the line cut short answers as before.
  (with-digest-host (host lane :name "thread-heard-reply" :session "chat-100-t42-m5"
                     :host-keys (:platform (test-platform :threads t)))
    (setf (nck:lane-owner-id lane) "u1"
          (nck:lane-target lane) '(:channel-id "100" :thread-id "42")
          (nck:lane-origin lane) '(:channel-id "100" :message-id "5" :thread-id "42"
                                   :room "chat-100" :landed t)
          (nck::lane-heard-line lane) '("p9" . "t1"))
    (flet ((answer (text turn-id)
             (fact "turn.started" (nlk:json-object) turn-id)
             (said text turn-id)
             (fact "turn.completed" (nlk:json-object) turn-id)))
      (answer "the answer it was writing" "t1")
      (is-present (cut (await-plan executor :content "the answer it was writing"))
        "the turn the line cut short answers without a reference"
        (is-plan cut :path "/rooms/42/messages" "reply_to" nil))
      (answer "what I add to it" "t2")
      (is-present (built (await-plan executor :content "what I add to it"))
        "the next turn's answer replies to the peer's line"
        (is-plan built :path "/rooms/42/messages" "reply_to" "p9" "ping" nil))
      (is (null (nck::lane-heard-line lane)) "the line is spent"))))

(deftest channel-thread-the-answer-that-closes-a-talk-is-its-final-answer ()
  ;; Bots a person names together end their talk in one final answer: an
  ;; answer that opens with FINAL ANSWER once a peer has woken this bot goes
  ;; up under the heading, to the person who asked and as a reply to no peer,
  ;; so it wakes no one -- and the talk is closed in this kit too. Until then,
  ;; however long the talk, an answer is a reply that wakes its peer.
  (with-digest-host (host lane :name "thread-final" :session "chat-100-t43-m5"
                     :host-keys (:platform (test-platform :threads t)))
    (unwind-protect
         (flet ((answer (text turn-id)
                  (fact "turn.started" (nlk:json-object) turn-id)
                  (said text turn-id)
                  (fact "turn.completed" (nlk:json-object) turn-id)))
           (nck::note-thread-peers host "43" '(("777" . "alpha")))
           (setf (nck:lane-owner-id lane) "u1"
                 (nck:lane-target lane) '(:channel-id "100" :thread-id "43")
                 (nck:lane-origin lane) '(:channel-id "100" :message-id "5" :thread-id "43"
                                          :room "chat-100" :landed t)
                 (nck::lane-heard-line lane) '("p9" . "t1"))
           (answer "I add the TTL" "t2")
           (is-present (reply (await-plan executor :content "I add the TTL"))
             "an answer that is no final answer replies to the peer's line"
             (is-plan reply "reply_to" "p9")
             (is (not (search "Final answer" (plan-content reply)))))
           (setf (nck::lane-heard-line lane) '("p10" . "t2")
                 (gethash (cons "test" "43") nck::*talk-wakes*)
                 (loop for id from 1 to 9 collect (cons (format nil "w~d" id) nil)))
           (answer "and the lock" "t3")
           (is-present (long (await-plan executor :content "and the lock"))
             "however long the talk, no count of wakes makes an answer its final answer"
             (is-plan long "reply_to" "p10")
             (is (not (search "Final answer" (plan-content long)))))
           (is (not (nck::talk-closed-p host "43")))
           (setf (nck::lane-heard-line lane) '("p11" . "t3"))
           (answer (format nil "FINAL ANSWER~%the cache, and its TTL") "t3b")
           (is-present (final (await-plan executor :content "the cache, and its TTL"))
             "the answer that opens with FINAL ANSWER is the final answer"
             (is (search (format nil "**Final answer**~%the cache, and its TTL") (plan-content final)) "under its heading")
             (is-plan final "reply_to" nil)
             (is (equalp #("u1") (plan-field final "mentions")) "to the person who asked"))
           (is (nck::talk-closed-p host "43") "and it closes the talk")
           (answer "a late word" "t4")
           (is-present (late (await-plan executor :content "a late word"))
             "an answer after it is no second final answer"
             (is (not (search "Final answer" (plan-content late)))))
           (remhash (cons "test" "43") nck::*talk-wakes*)
           (nck::forget-board host "43")
           (answer (format nil "FINAL ANSWER~%my first take") "t5")
           (is-present (first-take (await-plan executor :content "my first take"))
             "a first answer that calls itself final closes nothing: no peer was heard to agree with"
             (is (not (search "inal answer" (plan-content first-take))) "and loses the line, so no peer reads it as final")
             (is (not (search "FINAL ANSWER" (plan-content first-take)))))
           (is (not (nck::talk-closed-p host "43")))
           (setf (gethash (cons "test" "43") nck::*talk-wakes*) (list (cons "p9" nil)))
           (answer (format nil "FINAL ANSWER~%we agree: the cache") "t6")
           (is-present (agreed (await-plan executor :content "we agree: the cache"))
             "once a peer has woken it, an answer that opens with FINAL ANSWER closes the talk sooner"
             (is (search (format nil "**Final answer**~%we agree: the cache") (plan-content agreed)))
             (is (not (search "FINAL ANSWER" (plan-content agreed))) "its own line gives way to the heading")
             (is-plan agreed "reply_to" nil))
           (is (nck::talk-closed-p host "43")))
      (remhash (cons "test" "43") nck::*talk-wakes*)
      (nck::forget-board host "43")
      (remhash (cons "test" "43") nck::*thread-peers*))))

(deftest channel-thread-a-wake-met-with-silence-asks-for-the-final-answer ()
  ;; A talk ends in its final answer, never in silence: a turn a peer's wake
  ;; started that answers NO_REPLY had nothing to add, so nothing between the
  ;; bots is open -- the kit asks it, once, for the talk's final answer. A
  ;; silent answer to a peer's line that woke no one asks nothing.
  (with-digest-host (host lane :name "thread-silent" :session "chat-100-t44-m5"
                     :host-keys (:platform (test-platform :threads t)))
    (let ((asked '()))
      (unwind-protect
           (with-stubbed-fdefinition (nck::continue-lane (host lane ask)
                                       (push ask asked))
             (flet ((answer (text turn-id)
                      (fact "turn.started" (nlk:json-object) turn-id)
                      (said text turn-id)
                      (fact "turn.completed" (nlk:json-object) turn-id))
                    (woke (message)
                      (push (cons message (test-candidate :is-bot t :user "777" :user-name "alpha"
                                                          :thread "44" :parent "100" :message message
                                                          :text "the TTL, then?"))
                            (gethash (cons "test" "44") nck::*talk-wakes*)))
                    (asks (n)
                      ;; The ask is a job of its own on the delivery worker.
                      (loop repeat 200 until (>= (length asked) n) do (sleep 0.05))
                      (length asked))
                    (settled ()
                      ;; A turn's finish is a job on the one delivery worker, which runs
                      ;; jobs in order: one queued behind it has run once the finish has,
                      ;; so a test that reopens the talk next never races that finish.
                      (let ((done nil))
                        (nck::on-worker host (setf done t))
                        (loop repeat 200 until done do (sleep 0.05))
                        done)))
               (nck::note-thread-peers host "44" '(("777" . "alpha")))
               (setf (nck:lane-owner-id lane) "u1"
                     (nck:lane-target lane) '(:channel-id "100" :thread-id "44")
                     (nck:lane-origin lane) '(:channel-id "100" :message-id "5" :thread-id "44"
                                              :room "chat-100" :landed t))
               (woke "p30")
               (setf (nck::lane-heard-line lane) '("p31" . "t1"))
               (answer "NO_REPLY" "t2")
               (setf (nck::lane-heard-line lane) '("p30" . "t2"))
               (answer "NO_REPLY" "t3")
               (is (= 1 (asks 1)) "silence on a wake asks for the final answer, and silence on a line that woke no one asks nothing")
               (is-present (close (first asked)) "the ask writes the talk's final answer"
                 (is (search "Write it for the person who asked" (nck::ask-prompt close)))
                 (is (search "beginning with the line FINAL ANSWER" (nck::ask-prompt close)))
                 (is (search "alpha" (nck::ask-prompt close)) "naming the peer whose wake it met with silence")
                 (is (equal "final-p30" (nck::ask-key close)) "for the wake it met with silence")
                 (is (null (nck::ask-message-id close)) "an ask no message carried"))
               (answer "NO_REPLY" "t4")
               (is (settled))
               (woke "p32")
               (setf (nck::lane-heard-line lane) '("p32" . "t4"))
               (answer "NO_REPLY" "t5")
               (is (= 2 (asks 2)) "a wake asks once: silence on the final answer's own ask asks nothing")
               (is (equal "final-p32" (nck::ask-key (first asked))))
               (nck::close-talk host "44" "p40")
               (woke "p33")
               (setf (nck::lane-heard-line lane) '("p33" . "t5"))
               (answer "NO_REPLY" "t6")
               (is (settled) "the closed talk's silence settled before the talk opens again")
               (woke "p34")
               (remhash (cons "test" "44") nck::*talk-finals*)
               (setf (nck::lane-heard-line lane) '("p34" . "t6"))
               (answer "NO_REPLY" "t7")
               (is (= 3 (asks 3)) "and a closed talk asks nothing: its final answer is posted")
               (is (equal "final-p34" (nck::ask-key (first asked))))))
        (remhash (cons "test" "44") nck::*talk-wakes*)
        (nck::forget-board host "44")
        (remhash (cons "test" "44") nck::*thread-peers*)))))

;;; --- a thread the bot takes part in is one conversation ------------------------------

(deftest channel-thread-joined-marks-a-thread-the-bot-is-in (with-temp-store ())
  ;; Taking part is said, not the thread's room existing (2026-12-03,
  ;; CHANNEL-THREAD-A-BOT-TAKES-PART-WHERE-IT-SAID-SOMETHING): a person's line
  ;; typed in a thread the bot took part in is marked joined, and so reaches
  ;; the bot without a mention; a thread the bot never spoke in, a bot's line
  ;; and a channel line are left alone. The candidate the kit moves into the
  ;; thread it opened is joined from the start.
  (let ((host (thread-ask-host :name "thread-joined")))
    (unwind-protect
         (flet ((joined-p (&rest keys)
                  (nck:candidate-joined-p
                   (nck:mark-joined-thread host (apply #'test-candidate :thread "42" :parent "100"
                                                       keys)))))
           (is (not (joined-p)) "a thread the bot has no room in")
           (nlk:create-session :id "chat-100-t42")
           (is (not (joined-p)) "a thread whose room exists, the bot silent there")
           (nck::note-took-part "chat-100-t42" t)
           (is (joined-p) "a thread the bot took part in")
           (is (not (joined-p :is-bot t)) "never a bot's line")
           ;; A channel line is no thread's.
           (is (not (nck:candidate-joined-p (nck:mark-joined-thread host (test-candidate :channel "100")))))
           (is (null (nck:mark-joined-thread host nil)))
           ;; The kit's own thread is joined from its first ask.
           (is (nck:candidate-joined-p (nck::candidate-in-thread (test-candidate :channel "100")
                                                                 "42" "100"))))
      (nck:stop-host host))))

(deftest channel-thread-joined-speaks-freely ()
  ;; A joined thread reaches the bot without a mention in a room that takes
  ;; one — and a line that opens by naming somebody else is still theirs.
  (let ((policy (channel-policy :allowed-channels '("100") :channel-match :discord
                                :require-mention t :mention-target "999"
                                :mention-test #'nck:discord-mention-p))
        (joined (lambda (text)
                  (let ((candidate (test-candidate :thread "42" :parent "100" :text text)))
                    (setf (gethash "joined" (gethash "source" candidate)) t)
                    candidate))))
    (is-inbound policy (test-candidate :thread "42" :parent "100" :text "and the logs?")
                :observe "mention_required" "an unmarked thread line needs its mention")
    (is-inbound policy (funcall joined "and the logs?") :answer nil
                "a joined thread's line reaches the bot")
    (is-inbound policy (funcall joined "<@555> can you check?") :observe "addressed_elsewhere"
                "a line for somebody else is still theirs")))

(deftest channel-thread-a-bot-takes-part-where-it-said-something ()
  ;; 2026-12-03: a role's ping woke four bots in a person's thread. Each made
  ;; the thread's room on admission, and taking part was that room existing:
  ;; the three that were stopped or answered NO_REPLY, having posted nothing
  ;; there, answered every unmentioned line after it. Taking part is said:
  ;; an answer that landed there, a command run there, or the thread being
  ;; the bot's own -- until the bot is removed from it.
  (with-temp-store ()
    (let ((host (test-host :platform (test-platform :threads t) :name "took-part")))
      (setf (nck:host-policy host)
            (channel-policy :allowed-channels '("100") :self-id "999"))
      (flet ((line (&key is-bot)
               (nck:candidate-joined-p
                (nck:mark-joined-thread
                 host (test-candidate :thread "42" :parent "100" :message "7"
                                      :text "and the logs?" :is-bot is-bot))))
             (the-room () (nck::room-session-id (nck::platform-session-prefix (nck::host-platform host))
                                            (test-candidate :thread "42" :parent "100"))))
        (nck::ensure-room host (the-room))
        (is (not (line)) "a thread whose room a wake made, the bot silent there, is not joined")
        (nck::note-took-part (the-room) t)
        (is (line) "a thread an answer of its landed in is joined")
        (is (not (line :is-bot t)) "a bot's line never is")
        (nck::note-took-part (the-room) nil)
        (is (not (line)) "removed from the thread, the bot is out of it")
        (nck::note-took-part (the-room) t)
        (is (line) "and an answer landing there again brings it back")))))

(deftest channel-thread-a-silent-answer-in-a-persons-thread-joins-nothing ()
  ;; End to end: woken by its mention in a thread a person opened, a turn that
  ;; answers NO_REPLY leaves the next unmentioned line there to the people; a
  ;; turn whose answer lands there takes part, and the next line needs no
  ;; mention.
  (with-ask-host (host thread-ask-host :answers ("NO_REPLY" "the logs say ok")
                  :name "thread-silent-join")
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord
                          :require-mention t :mention-target "999" :self-id "999"
                          :mention-test #'nck:discord-mention-p))
    (flet ((said (message text)
             (nck:handle-candidate
              host (nck:mark-joined-thread
                    host (test-candidate :thread "42" :parent "100" :message message :text text))))
           (idle () (await (:timeout 10)
                      (notany #'nck:lane-active-turn-id (nck::map-lanes (nck:host-lanes host)
                                                                        #'identity)))))
      (is (eq :answer (said "5" "<@999> anything to add?")) "the mention reaches the bot")
      (is (await (:timeout 15) (= 1 (count-session-events "chat-100-t42-m5" "turn.completed"))))
      (is (idle))
      ;; The silence posted nothing.
      (is (null (plan-matching (recorded-plans executor) :path "/rooms/42/messages")))
      ;; The next unmentioned line is the people's.
      (is (eq :observe (said "6" "we can handle it ourselves")))
      (is (eq :answer (said "7" "<@999> what do the logs say?")))
      (is (await-plan executor :path "/rooms/42/messages" :content "the logs say ok"))
      (is (idle))
      (let ((follow-up (nck:mark-joined-thread
                        host (test-candidate :thread "42" :parent "100" :message "8"
                                             :text "thanks, and yesterday's?"))))
        (is (nck:candidate-joined-p follow-up) "an answer that landed takes part in the thread")))))

(deftest channel-thread-a-line-in-a-joined-thread-talks-to-its-lane ()
  ;; The thread is one conversation: a line typed in a joined thread talks to
  ;; the lane that runs there — the one running a turn, which the line steers
  ;; — and a line in another thread, or one not marked joined, talks to none
  ;; and opens a lane of its own. A line its lane already took, redelivered,
  ;; is not taken twice.
  (with-ask-host (host thread-ask-host :responses (replies "p1") :name "thread-lane" :store nil)
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord))
    (let ((lane (origin-lane host))
          (settled (nck:intern-lane (nck:host-lanes host) "chat-100-t42-m3"
                                    :target '(:channel-id "100" :thread-id "42"))))
      (setf (nck:lane-active-turn-id lane) "t-running")
      (flet ((line (thread message &key (joined t))
               (let ((candidate (test-candidate :thread thread :parent "100" :message message
                                                :text "and the logs?")))
                 (setf (gethash "joined" (gethash "source" candidate)) joined)
                 candidate)))
        ;; The lane running a turn in the thread, over one that settled.
        (is (eq lane (nck::conversation-lane host (line "42" "6"))))
        (setf (nck:lane-active-turn-id lane) nil
              (nck:lane-last-active-ms settled) (+ (nck:lane-last-active-ms lane) 1000))
        ;; With none running, the one active last.
        (is (eq settled (nck::conversation-lane host (line "42" "6"))))
        (is (null (nck::conversation-lane host (line "43" "6"))) "another thread's line")
        ;; A line the adapter did not mark joined.
        (is (null (nck::conversation-lane host (line "42" "6" :joined nil))))
        (nck:bind-lane-address (nck:host-lanes host) "6" (nck:lane-session-id settled))
        ;; A line its lane already took is not taken twice.
        (is (null (nck::answer-message host (line "42" "6"))))
        (is (null (plan-matching (recorded-plans executor) :label "send_message")))))))

(deftest channel-thread-a-line-split-in-two-is-one-lane ()
  ;; One line the platform carried as two messages a moment apart -- a peer's
  ;; answer past the message limit, two lines typed at once -- reaches a
  ;; joined thread whose lane was reaped. Each half opens its lane off the
  ;; adapter thread, so neither finds the other's there: the second still
  ;; talks to the lane the first opened, after it, never to a second lane
  ;; running beside it on the same thread.
  (with-ask-host (host thread-ask-host :answers ("one" "two" "three") :responses (replies "42")
                  :name "thread-split-line")
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord))
    (let ((held (bt2:make-semaphore))
          (lanes (nck:host-lanes host)))
      ;; A busy worker: both halves are taken before either opens a lane.
      (nck:delivery-worker-enqueue (nck:host-worker host)
                                   (lambda () (bt2:wait-on-semaphore held :timeout 10)))
      (flet ((half (message text)
               (let ((candidate (test-candidate :thread "42" :parent "100" :message message
                                                :text text)))
                 (setf (gethash "joined" (gethash "source" candidate)) t)
                 (nck:handle-candidate host candidate)))
             (thread-lanes (&aux (found '()))
               (nck:map-lanes lanes (lambda (lane)
                                      (when (equal "42" (getf (nck:lane-target lane) :thread-id))
                                        (push lane found))))
               found))
        (half "6" "the first half")
        (half "7" "and the second half")
        (bt2:signal-semaphore held)
        (is (await (:timeout 20)
              (and (or (nck:find-lane lanes "chat-100-t42-m7")
                       (<= 2 (count-session-events "chat-100-t42-m6" "turn.input_committed")))
                   (notany #'nck:lane-active-turn-id (thread-lanes)))))
        (is (null (nck:find-lane lanes "chat-100-t42-m7")) "the second half opened no lane")
        (is (equal '("chat-100-t42-m6") (mapcar #'nck:lane-session-id (thread-lanes))))
        (is (= 2 (count-session-events "chat-100-t42-m6" "turn.input_committed")) "both halves reached the first's lane")))))

(deftest channel-thread-a-follow-up-in-the-thread-is-its-lanes-next-turn ()
  ;; End to end: the ask opens its thread and answers there; the asker types a
  ;; follow-up in the thread with no mention, and it runs as the same lane's
  ;; next turn — the thread's conversation goes on with its trace — rather
  ;; than as a lane of its own, and its answer lands in the thread.
  (with-ask-host (host thread-ask-host :answers ("canberra" "wellington")
                  :responses (replies "42") :threads t :name "thread-follow-up")
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord
                          :require-mention t :mention-target "999"
                          :mention-test #'nck:discord-mention-p))
    (thread-ask host "<@999> capital of australia?")
    (is (await-plan executor :path "/rooms/42/messages" :content "canberra"))
    (is (await (:timeout 10) (null (nck:lane-active-turn-id
                                    (nck:find-lane (nck:host-lanes host) "chat-100-t42-m5")))))
    (let ((follow-up (nck:mark-joined-thread
                      host (test-candidate :thread "42" :parent "100" :message "6"
                                           :text "and new zealand?"))))
      (is (nck:candidate-joined-p follow-up) "the bot is in the thread it opened")
      (is (eq :answer (nck:handle-candidate host follow-up)) "no mention needed"))
    (is-present (answer (await-plan executor :path "/rooms/42/messages" :content "wellington"))
      "the follow-up's answer lands in the thread"
      (is-plan answer "mentions" nil))
    (is (null (nck:find-lane (nck:host-lanes host) "chat-100-t42-m6")) "no lane of its own")
    (is (await (:timeout 15) (= 2 (count-session-events "chat-100-t42-m5" "turn.started"))))
    (is (null (plan-matching (recorded-plans executor) :path "/rooms/100/messages")))))

(deftest channel-thread-a-line-that-meets-a-turn-just-started-steers-it ()
  ;; 2026-11-16, a team thread: a peer's line reached the lane between one
  ;; turn's end and the start of the turn a parked steer opened. The kit read
  ;; the lane idle and submitted the line as a fresh turn, the engine parked it
  ;; behind the new turn as a follow-up, and every later steer passed it over:
  ;; it ran eight turns and 83 minutes later, after its talk had closed. A line
  ;; that meets a turn the kit has not seen start steers that turn, in its
  ;; place among the lines after it.
  (let ((held (bt2:make-semaphore :name "held-round"))
        (calls 0))
    (with-provider-stub (nil (when (= 1 (incf calls))
                               (bt2:wait-on-semaphore held :timeout 20))
                             (wire-message "assistant" :content (format nil "answer ~d" calls)))
      (with-ask-host (host thread-ask-host :responses (replies "42") :threads t
                      :name "thread-steer-race")
        (setf (nck:host-policy host)
              (channel-policy :allowed-channels '("100") :channel-match :discord
                              :require-mention t :mention-target "999"
                              :mention-test #'nck:discord-mention-p))
        (thread-ask host "<@999> capital of australia?")
        (is-present (lane (await-lane host "chat-100-t42-m5")) "the ask opened its lane"
          (is (await (:timeout 10) (nck:lane-active-turn-id lane)) "and its turn runs, held in its round")
          (flet ((line (message text)
                   (nck:handle-candidate
                    host (nck:mark-joined-thread
                          host (test-candidate :thread "42" :parent "100" :message message
                                               :text text)))))
            (let ((running (nck:lane-active-turn-id lane)))
              ;; The kit's read of the lane is a moment old: the turn's start
              ;; has not folded yet.
              (setf (nck:lane-active-turn-id lane) nil)
              (is (eq :answer (line "6" "and new zealand?")) "the line that meets it is an ask")
              (setf (nck:lane-active-turn-id lane) running)
              (is (eq :answer (line "7" "and fiji?")) "and so is the line after it, which steers the turn")))
          (bt2:signal-semaphore held)
          (is (await (:timeout 20) (= 3 (count-session-events "chat-100-t42-m5" "turn.started"))) "each line ran a turn")
          (let ((inputs (mapcar #'nlk:turn-started-input
                                (nlk::events :session-id "chat-100-t42-m5" :kind "turn.started"))))
            (is (search "and new zealand?" (or (second inputs) "")) "the line that met the turn runs next, ahead of the line said after it")
            (is (search "and fiji?" (or (third inputs) "")) "and the line after it runs after it"))
          (flet ((answered (said)
                   (plan-matching (recorded-plans executor) :path "/rooms/42/messages" :content said)))
            (is (await (:timeout 10) (and (answered "answer 2") (answered "answer 3"))) "the turns the two lines ran answer in the thread")
            (loop for (said reply) in '(("answer 1" nil) ("answer 2" "6") ("answer 3" "7"))
                  do (is-present (posted (answered said)) "each turn's answer is posted"
                       (is (equal reply (plan-field posted "reply_to")) "as a reply to the line that started its turn, the ask's to none"))))
          (is (await (:timeout 10) (zerop (nck::room-book-running-total (nck::host-book host)))) "and every slot is back once the lane settles"))))))

(deftest channel-thread-new-in-the-thread-starts-the-next-line-fresh ()
  ;; End to end: /new typed in a thread clears the thread's room, and the next
  ;; line opens a lane of its own over the cleared record — not the next turn of
  ;; the lane that answered before it, which still held everything /new said
  ;; was gone.
  (with-ask-host (host thread-ask-host :answers ("canberra" "hello")
                  :responses (replies "42") :threads t :name "thread-new")
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord
                          :require-mention t :mention-target "999"
                          :mention-test #'nck:discord-mention-p))
    (nlk:create-session :id "chat-100")
    (nlk:record-exchange-turn "chat-100" "bob [m4 u2]: the deploy is green" "noted")
    (thread-ask host "<@999> capital of australia?")
    (is (await-plan executor :path "/rooms/42/messages" :content "canberra"))
    (is (await (:timeout 10) (null (nck:lane-active-turn-id
                                    (nck:find-lane (nck:host-lanes host) "chat-100-t42-m5")))))
    (flet ((line (message text)
             (nck:handle-candidate
              host (nck:mark-joined-thread
                    host (test-candidate :thread "42" :parent "100" :message message
                                         :user "mike" :text text)))))
      (line "6" "/new")
      (is (await-plan executor :path "/rooms/42/messages" :content "cleared"))
      (is (null (nlk:session-head-turn-id "chat-100-t42")) "the thread's room is at its start")
      (is (null (nck:find-lane (nck:host-lanes host) "chat-100-t42-m5")) "its lane is retired")
      (is (eq :answer (line "7" "hi"))))
    (is (await-plan executor :path "/rooms/42/messages" :content "hello"))
    (is (await-lane host "chat-100-t42-m7") "the line opened a lane of its own")
    (is (null (nlk:session-lineage "chat-100-t42-m7")) "over nothing: the room was cleared")
    (is (= 1 (count-session-events "chat-100-t42-m5" "turn.started")) "the old lane took no turn")))

;;; --- a thread's room forks the room it hangs in ---------------------------------------

(deftest channel-thread-room-forks-the-channel-room ()
  ;; A thread the kit opens is a room of its own that FORKS the room it hangs
  ;; in: the channel's record, composed by reference and frozen at the
  ;; channel's head when the thread's room was made. Without the fork a
  ;; thread's lane starts from its own ask and nothing else — the room the
  ;; thread was opened in is invisible to the work done in it.
  (with-ask-host (host thread-ask-host :answers ("the answer") :responses (replies "42")
                  :threads t :name "thread-fork")
    ;; The channel has a record before the thread exists: it is
    ;; what the thread's room has to start from.
    (nlk:create-session :id "chat-100")
    (nlk:record-exchange-turn "chat-100"
                              "bob [m4 u2]: the deploy is green"
                              "noted")
    (is (equal "chat-100"
               (nck::room-parent-session-id
                host '(:channel-id "100" :thread-id "42"))))
    (is (null (nck::room-parent-session-id host '(:channel-id "100"))))
    (let ((head (nlk:session-head-turn-id "chat-100")))
      (is head "the channel room has a head to fork at")
      (thread-ask host "<@999> why is auth failing")
      (is (await (:timeout 10) (nlk:session-exists-p "chat-100-t42")))
      (let ((room (nlk:find-session "chat-100-t42")))
        (is-shape room (.parent "chat-100") (.anchor-turn-id head)))
      (is-present (segment (first (nlk:session-lineage "chat-100-t42")))
        "and the thread's room composes the channel's record"
        (is-shape segment (first "chat-100") (second head))
        (is (plusp (third segment))))
      ;; The lane's own fork: the room it runs in has no turns yet,
      ;; so the head it forks at is the room's anchor — the channel
      ;; turn above. Without the composed-tree check the create was
      ;; refused and the ask died as a laneless failure notice.
      (is (await (:timeout 10) (nlk:session-exists-p "chat-100-t42-m5")))
      (is-present (lane (nlk:find-session "chat-100-t42-m5"))
        "the lane is a session of the thread's own"
        (is (equal "chat-100-t42" (nlk:durable-session-parent lane)))
        (is (equal head (nlk:durable-session-anchor-turn-id lane)))
        (is (nlk:session-known-turn-p "chat-100-t42-m5" head)))
      (is (await-plan executor :label "send_message" :path "/rooms/42/messages"
                               :content "the answer")))))

(deftest channel-thread-a-model-names-the-thread ()
  ;; The thread opens under the ask's first words; the kernel names the
  ;; lane's session from its first prompt (NLE:NAME-SESSION) while the turn
  ;; runs, and the thread takes that title. An ask of five words or fewer is
  ;; its own name already, and costs no call.
  (let ((asked '()))
    (with-saved-globals ((nle::*session-naming* :inline))
      (with-stubbed-fdefinition (nle:complete (system user &key session-id max-tokens fallback-p purpose)
                                  (push user asked)
                                  "Title: \"Capital of Australia vs Sydney.\"")
        (with-ask-host (host thread-ask-host :answers ("Canberra") :responses (replies "42" "p1")
                        :threads t)
          (thread-ask host "<@999> what is the capital of Australia, is it Sydney")
          (is-present (rename (await-plan executor :label "rename_thread"))
            "the thread takes the title the model wrote"
            (is-plan rename :method "PATCH" :path "/rooms/42"
                            "name" "Capital of Australia vs Sydney"))
          (is (await-plan executor :content "Canberra"))
          ;; The call reads the ask, our mention stripped, in whatever words
          ;; the kernel puts it to the namer in (it quotes it, TITLE-REQUEST).
          (is (= 1 (length asked)) "one call")
          (is (search "what is the capital of Australia, is it Sydney" (first asked)) "the ask")
          (is (not (search "<@999>" (first asked))) "our mention stripped"))
        (setf asked '())
        (with-ask-host (host thread-ask-host :answers ("fixed") :responses (replies "42" "p1")
                        :threads t)
          (thread-ask host "<@999> fix the auth bug")
          (is (await-plan executor :content "fixed"))
          (is (null (recorded-plan executor "rename_thread")))
          (is (null asked)))))))

(defun thread-reading-platform (said)
  "The thread test platform that reads a thread back: each of SAID, a plist
of TEST-CANDIDATE keys, is one message the thread held, oldest first."
  (let ((platform (test-platform :threads t)))
    (setf (nck:platform-plan-thread-opening platform)
          (lambda (thread-id message-id &key timeout-seconds)
            (nck:rest-plan "GET" (format nil "/rooms/~a/messages?before=~a" thread-id message-id)
                           "read_thread" t timeout-seconds))
          (nck:platform-thread-opening-of platform)
          (lambda (body)
            (declare (ignore body))
            (mapcar (lambda (keys) (apply #'test-candidate keys)) said)))
    platform))

(deftest channel-thread-a-lane-opening-in-a-thread-it-never-heard-reads-it ()
  ;; A person opened thread 42 off a post the bot made outside any lane, said
  ;; what they wanted there unmentioned, then named the bot alone: the room
  ;; has no record of the thread, so the lane's first ask reads it back --
  ;; the post it opened from, the line before the mention -- and carries both
  ;; ahead of its own line (2026-12-10, a bare mention whose ask carried
  ;; nothing else).
  (with-ask-host (host thread-ask-host
                  :platform (thread-reading-platform
                             '((:channel "100" :message "42" :user "999" :user-name "bot"
                                :text "QA-ALERT watch: models.dev#14944 (open)")
                               (:thread "42" :parent "100" :message "5"
                                :text "tell me whats the issue here")))
                  :answers ("the PR is still open")
                  :responses (list (nck:make-scripted-response 200 #()) (reply 200 "id" "p1"))
                  :name "thread-never-heard")
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord))
    (thread-ask host "<@999>" :thread "42" :parent "100" :message "6")
    (is (await-plan executor :label "send_message"))
    (is (search "/rooms/42/messages?before=6"
                (nck:request-plan-path (recorded-plan executor "read_thread"))))
    (is-present (lane (await-lane host "chat-100-t42-m6")) "the lane opened in the thread"
      (let* ((prompt (nck:lane-prompt lane))
             (alert (search "QA-ALERT" prompt))
             (asked (search "tell me whats the issue here" prompt))
             (mention (search "[m6 " prompt)))
        (is (and alert asked mention (< alert asked mention)))))))

(deftest channel-thread-an-ask-in-a-thread-carries-the-thread-s-own-chatter ()
  ;; A line said in a thread nobody addressed to the bot is chatter of the
  ;; THREAD's room, and the ask typed there next carries it -- after the
  ;; parent channel's, which an ask in a thread carries too. A platform that
  ;; cannot read a thread back relies on this alone.
  (with-ask-host (host thread-ask-host
                  :answers ("the answer")
                  :responses (replies "p1")
                  :name "thread-own-chatter")
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord))
    (nck:observe-candidate host (test-candidate :channel "100" :message "3" :user-name "bob"
                                                :text "the deploy is red"))
    (nck:observe-candidate host (test-candidate :thread "42" :parent "100" :message "5"
                                                :text "tell me whats the issue here"))
    (thread-ask host "<@999>" :thread "42" :parent "100" :message "6")
    (is (await-plan executor :label "send_message"))
    (is-present (lane (await-lane host "chat-100-t42-m6")) "the lane opened in the thread"
      (let* ((prompt (nck:lane-prompt lane))
             (parent (search "the deploy is red" prompt))
             (own (search "tell me whats the issue here" prompt)))
        (is (and parent own (< parent own)))))))

(deftest channel-thread-a-thread-opening-post-carries-its-embed ()
  ;; A thread opened off a bot post whose content is a short ping and whose
  ;; body lives in a rich embed (such as an email watcher post) carries the
  ;; embed text into the lane's prompt; an embed-only post is observed too,
  ;; and a mention inside an embed never wakes the bot.
  (with-ask-host (host thread-ask-host
                  :platform (thread-reading-platform
                             '((:channel "100" :message "42" :user "999" :user-name "bot"
                                :text "new email"
                                :embed-text "[embed] Jane <jane@example.com> | Re: Cyber v1 | Can you share your endpoint?")
                               (:thread "42" :parent "100" :message "5"
                                :text "draft a short reply")))
                  :answers ("draft ready")
                  :responses (list (nck:make-scripted-response 200 #()) (reply 200 "id" "p1"))
                  :name "thread-embed-starter")
    (setf (nck:host-policy host)
          (channel-policy :allowed-channels '("100") :channel-match :discord
                          :require-mention t :mention-target "999"
                          :mention-test (lambda (text target) (nck:discord-mention-p text target))
                          :allow-bots :mentions))
    ;; An embed-only message containing a bot mention must stay rejected/untriggered.
    (is (eq :reject (nck:handle-candidate
                     host (test-candidate :channel "100" :message "2" :user "888" :user-name "watcher"
                                          :is-bot t :text ""
                                          :embed-text "[embed] <@999> run something"))))
    ;; An embed-only message from a person is observed as room context, not dropped.
    (is (eq :observe (nck:handle-candidate
                      host (test-candidate :channel "100" :message "3" :user "u2" :user-name "bob"
                                           :text "" :embed-text "[embed] Deploy | green"))))
    (thread-ask host "<@999>" :thread "42" :parent "100" :message "6")
    (is (await-plan executor :label "send_message"))
    (is-present (lane (await-lane host "chat-100-t42-m6")) "the lane opened in the thread"
      (let* ((prompt (nck:lane-prompt lane))
             (ambient-embed (search "[embed] Deploy | green" prompt))
             (starter-embed (search "Jane <jane@example.com> | Re: Cyber v1 | Can you share your endpoint?" prompt))
             (asked (search "draft a short reply" prompt)))
        (is (and ambient-embed starter-embed asked (< ambient-embed starter-embed asked)))))))
