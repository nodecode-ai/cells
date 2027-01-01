;;;; delivery.lisp --- bounded queue, delivery worker, typing, lanes.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The delivery worker is where every platform REST call runs (package.lisp
;;;; topology rule): WS reader callbacks enqueue closures here and return.
;;;; The queue is bounded at 256 jobs — overflow drops the job with one loud
;;;; warning rather than ever blocking the enqueuing reader, because a reader
;;;; stalled on a full queue is exactly the peer the gateway tombstones.

(in-package #:nodecode-channel-kit)

(defun now-ms ()
  "Monotonic-enough milliseconds for throttles and typing cadence."
  (truncate (* (get-internal-real-time) 1000)
            internal-time-units-per-second))

(defun wall-ms ()
  "Milliseconds since the Unix epoch, now: the clock a restart keeps, where
NOW-MS counts from the image's own start."
  (multiple-value-bind (seconds microseconds) (sb-ext:get-time-of-day)
    (+ (* seconds 1000) (floor microseconds 1000))))

;;; --- working state -------------------------------------------------------------
;;;
;;; A host's hand-off record, its waiting asks, its press ring and an adapter's
;;; last-heard mark are working state: rewritten as they move, read back by
;;; the next start, never asked for as they were. A kernel whose state writer
;;; takes :HISTORY skips the history row for them; an older one is never
;;; passed the keyword it would refuse.

(defun takes-history-p (function)
  "Whether FUNCTION, a kernel state writer, takes :HISTORY."
  (let ((lambda-list (ignore-errors (sb-kernel:%fun-lambda-list function))))
    (and (listp lambda-list)
         (loop for parameter in (rest (member '&key lambda-list))
               until (member parameter lambda-list-keywords)
               thereis (let ((name (if (consp parameter) (first parameter) parameter)))
                         (string= "HISTORY" (if (consp name) (first name) name)))))))

(defun working-state-put (session key value-json)
  "NLK:SESSION-STATE-PUT for working state: no history row where the kernel
can skip one."
  (apply #'nlk:session-state-put session key value-json
         (and (takes-history-p #'nlk:session-state-put) '(:history nil))))

(defun working-state-delete (session key)
  "NLK:SESSION-STATE-DELETE for working state: no history row where the
kernel can skip one."
  (apply #'nlk:session-state-delete session key
         (and (takes-history-p #'nlk:session-state-delete) '(:history nil))))

;;; --- bounded work queue ---------------------------------------------------

(defstruct (work-queue (:copier nil)
                       (:constructor make-work-queue
                           (name &key (cap 256)
                            &aux (mailbox (sb-concurrency:make-mailbox :name name)))))
  name cap mailbox)

(nlk:access (queue work-queue))

(defun queue-depth (queue) (sb-concurrency:mailbox-count queue.mailbox))

(defun queue-push (queue item)
  "Enqueue ITEM; NIL + one warning per drop when the queue is full."
  ;; Never blocks: the caller may be a WS reader whose stall tombstones its
  ;; peer. The cap is a memory bound, so two pushers racing past it by one
  ;; is no harm.
  (if (< (queue-depth queue) queue.cap)
      (progn (sb-concurrency:send-message queue.mailbox item) t)
      (warn "~a queue full (~a); dropping work" queue.name queue.cap)))

(defun queue-pop (queue timeout-seconds)
  "(values ITEM FOUND-P), waiting at most TIMEOUT-SECONDS."
  ;; A mailbox refuses a zero timeout, so a pop that must not wait asks
  ;; without hanging.
  (if (plusp timeout-seconds)
      (sb-concurrency:receive-message queue.mailbox :timeout timeout-seconds)
      (sb-concurrency:receive-message-no-hang queue.mailbox)))

;;; --- delivery worker ------------------------------------------------------

(defstruct (delivery-worker (:copier nil) (:constructor %make-delivery-worker))
  (queue nil)
  (threads '() :type list)
  (stop-p nil))

(nlk:access (worker delivery-worker))

(defun start-delivery-worker (name &key tick-fn (tick-seconds 0.5) (workers 1))
  "A pool of WORKERS threads draining one bounded closure queue."
  ;; TICK-FN, when given, runs between jobs at roughly TICK-SECONDS cadence on
  ;; the FIRST thread only — the typing-refresh and card-flush seam, which
  ;; must stay single-writer. A job or tick that signals is one warning, never
  ;; a worker's death.
  ;;
  ;; More than one thread matters as soon as jobs are platform REST calls and
  ;; lanes outnumber them: with a single drainer, one call parked on its
  ;; request timeout stalls every other lane's delivery behind it. The pool
  ;; bounds that head-of-line stall at WORKERS concurrent slow calls; the
  ;; queue's own cap still bounds memory.
  (check-type workers (integer 1))
  (let* ((queue (make-work-queue name))
         (worker (%make-delivery-worker :queue queue)))
    (setf worker.threads
          (loop for index from 0 below workers
                collect
                (let ((tick-fn (and (zerop index) tick-fn))
                      (thread-name (if (zerop index)
                                       name
                                       (format nil "~a-~d" name index))))
                  (nlk:spawn thread-name
                    (let ((last-tick (now-ms)))
                      (flet ((run (thunk what)
                               (handler-case (funcall thunk)
                                 (error (condition)
                                   (warn "~a ~a signalled: ~a" thread-name what condition)))))
                        (loop
                          (when worker.stop-p (return))
                          (multiple-value-bind (job found)
                              (queue-pop queue tick-seconds)
                            (when worker.stop-p (return))
                            (when found
                              (run job "job"))
                            (when (and tick-fn
                                       (>= (- (now-ms) last-tick)
                                           (truncate (* tick-seconds 1000))))
                              (setf last-tick (now-ms))
                              (run tick-fn "tick"))))))))))
    worker))

(defun delivery-worker-enqueue (worker job)
  (queue-push worker.queue job))

(defun stop-delivery-worker (worker)
  (setf worker.stop-p t)
  ;; One message per drainer: a message wakes exactly one parked drainer,
  ;; which sees the stop and leaves it unrun, and the rest would sit out
  ;; their tick timeout before noticing the stop.
  (loop repeat (length worker.threads)
        do (sb-concurrency:send-message (work-queue-mailbox worker.queue) nil))
  (dolist (thread worker.threads)
    (ignore-errors (bt2:join-thread thread)))
  t)

;;; --- typing controller (pure state) ---------------------------------------
;;; Discord shows "is typing…" ~10s per POST; an in-flight turn re-asserts it
;;; every +TYPING-REFRESH-MS+. The cap (+TYPING-CAP-MS+) measures the turn's
;;; SILENCE, not the indicator's age: the tick hands it the surface's newest
;;; sighting (DIGEST-SEEN-MS — the same stamp the stall notice reads), beats
;;; keep going while the turn keeps producing, and stop once it has shown
;;; nothing for the cap — a wedged turn cannot type forever, and a long
;;; working one never loses its bubble mid-turn. A call still in flight is
;;; the turn working however long it shows nothing (a CI wait, a build),
;;; so it counts as seen until +TYPING-CALL-CAP-MS+ past its start
;;; (DIGEST-TYPING-SEEN-MS): a hung tool cannot type forever either.

(defparameter +typing-refresh-ms+ 8000)
(defparameter +typing-cap-ms+ 300000
  "How long a surface's turn may show nothing before its typing beat stops:
a silence cap, not an age cap — a turn that keeps producing keeps its beat
however long it runs.")
(defparameter +typing-call-cap-ms+ 3600000
  "How long one call in flight keeps its surface's beat on by itself: the
turn counts as seen while its open call is younger than this, and the
silence cap runs from the call's start once it is older: a hung tool stops
typing, a long build or CI wait keeps its bubble.")

(nlk:define-record (typing-state (:copier nil) (:export :constructor))
  (active-p nil :type boolean)
  (started-at-ms 0 :type integer)
  (last-sent-ms 0 :type integer))

(defun typing-note-started (state now)
  (setf (typing-state-active-p state) t
        (typing-state-started-at-ms state) now
        (typing-state-last-sent-ms state) 0)
  state)

(defun typing-note-stopped (state)
  (setf (typing-state-active-p state) nil)
  state)

(defun typing-due-p (state now &key (refresh-ms +typing-refresh-ms+) seen-at-ms)
  "True when a typing POST should go out now: active, within the cap of the
turn's newest sighting — SEEN-AT-MS when the caller has one (the surface's
newest production, DIGEST-SEEN-MS), the start otherwise — and REFRESH-MS
past the last send (a fresh start, last-sent 0, is immediately due)."
  ;; The refresh is the platform's: Discord shows a beat for ~10 s, Telegram
  ;; for ~5 s.
  (and (typing-state-active-p state)
       (< (- now (max (typing-state-started-at-ms state) (or seen-at-ms 0)))
          +typing-cap-ms+)
       (or (zerop (typing-state-last-sent-ms state))
           (>= (- now (typing-state-last-sent-ms state)) refresh-ms))))

(defun typing-note-sent (state now)
  (setf (typing-state-last-sent-ms state) now)
  state)

;;; --- lane registry --------------------------------------------------------
;;; One lane per deterministic session id: the platform target to deliver to,
;;; the trigger message for reply threading, and the per-turn digest. Adapters
;;; must stay independent of iteration order (MAP-LANES walks a hash table).
;;;
;;; A lane may be a fork: PARENT-SESSION-ID names the session it composes its
;;; history from and writes its settled exchange back to. The address book
;;; beside the table maps platform message ids to the lane that owns them, so
;;; a reply gesture on any message the lane produced routes back to it — the
;;; branch structure of a flat channel, without platform threads.

(nlk:define-record (channel-lane (:copier nil) (:conc-name lane-)
                                 (:constructor %make-channel-lane)
                                 (:export session-id target trigger-message-id parent-session-id
                                          owner-id last-active-ms prompt active-turn-id digest
                                          reactions lock where said))
  (session-id (error "session-id required") :type string)
  ;; Adapter-owned plist: (:channel-id ... :thread-id ...) etc.
  (target '() :type list)
  (trigger-message-id nil :type (or null string))
  ;; The session this lane forked from and writes its exchange back to.
  (parent-session-id nil :type (or null string))
  ;; The platform user whose message opened the lane: the fairness key of an
  ;; admission scheduler, and the speaker of the write-back. Never part of
  ;; the session id — provenance is data, not topology.
  (owner-id nil :type (or null string))
  ;; Newest activity, for idle reaping.
  (last-active-ms 0 :type integer)
  ;; The text the lane's current turn was asked, verbatim — the user half of
  ;; a write-back into PARENT-SESSION-ID. Set from the ask at admission and
  ;; from each TURN.STARTED after that: a steer promotes into a turn of its
  ;; own, so the lane's prompt follows the turn and never accumulates.
  (prompt nil :type (or null string))
  ;; A delivery job for this lane is already queued or running: the tick
  ;; plans at most one outstanding flush per lane, so a pool of drainers
  ;; cannot double-post one status line.
  (flush-in-flight-p nil :type boolean)
  (active-turn-id nil :type (or null string))
  ;; Per-turn delivery digest (digest.lisp): the status-line + final-answer
  ;; fold. Guarded by the lane lock.
  (digest nil)
  ;; The reactions the bot has left, platform message id -> emoji, and
  ;; whether the platform refused one — the lane then stops reacting
  ;; (host.lisp, opt-in). Guarded by the lane lock.
  (reactions '() :type list)
  (reactions-refused-p nil :type boolean)
  (lock nil)
  ;; The platform's sentence about where this lane runs — guild, channel,
  ;; thread, the bot's own id — carried here so the live-section read can
  ;; find it by session id (LANE-WHERE-SECTION). It rides BEHIND the
  ;; history: it is true of this lane alone, and every byte ahead of the
  ;; history is the prefix all the room's lanes share (nc-private#35).
  ;; Appended last: a slot appended to a structure is a redefinition a live
  ;; image takes, while one inserted among the others leaves every accessor
  ;; reading past it.
  (where nil :type (or null string))
  ;; How the newest ask was said (ASK-VOICE): its answer's voice message
  ;; turns on it (LANE-VOICE-REPLIES). Appended last, for the reason WHERE is.
  (voice nil :type (member nil :note :channel))
  ;; The agent the lane runs as (AGENT-FOR), NIL the channel itself: a reply
  ;; to the lane goes on as it, whoever wrote it. Appended last, for the
  ;; reason WHERE is.
  (agent nil :type (or null string))
  ;; The newest ask's own words (ASK-SAID): what its turn's card is named
  ;; from. Appended last, for the reason WHERE is.
  (said "" :type string)
  ;; The ids of the lane's newest turns that ended, newest first, at most
  ;; +ENDED-TURNS-KEPT+: a part one of them leaves after its end never takes
  ;; the digest (LANE-TURN-DIGEST). Guarded by the lane lock. Appended last,
  ;; for the reason WHERE is.
  (ended-turn-ids '() :type list))

(nlk:access (lane channel-lane))

(defstruct (lane-table (:copier nil)
                       (:constructor make-lane-table (name &aux (lock (bt2:make-lock :name name)))))
  (table (make-hash-table :test #'equal))
  ;; Platform message id -> session id. Every message a lane produced or was
  ;; opened by is an address for it.
  (addresses (make-hash-table :test #'equal))
  (lock nil))

(nlk:access (lanes lane-table))

(defun lane-delivery-target (lane target)
  "TARGET as LANE's refresh of where it delivers — the surface the message
that just arrived was typed on — except for a lane that answers from a
thread: it keeps the thread."
  ;; A reply to the ask that opened the thread, and a reply to the pointer
  ;; line the channel kept, are both typed in the PARENT channel; neither is
  ;; where the work runs, and letting the reply move the lane there would post
  ;; its next answer beside the ask with no thread around it. Every other lane
  ;; takes the newest target: a reply is typed on its own surface, where the
  ;; refresh changes nothing.
  (if (getf lane.target :thread-id)
      lane.target
      target))

(defun intern-lane (lanes session-id &key target trigger-message-id
                                          parent-session-id owner-id)
  "The lane for SESSION-ID, created on first sight."
  ;; TARGET and TRIGGER-MESSAGE-ID refresh on every call: replies land where
  ;; the newest triggering message came from — except that a lane that answers
  ;; from a thread keeps its thread (LANE-DELIVERY-TARGET), because the ask a
  ;; reply addresses lives outside it. PARENT-SESSION-ID and OWNER-ID are set
  ;; on creation and left alone afterwards — a lane's lineage and its opener
  ;; do not change under it.
  (bt2:with-lock-held ((lane-table-lock lanes))
    (let ((lane (alexandria:ensure-gethash session-id lanes.table
                                           (%make-channel-lane
                                            :session-id session-id
                                            :parent-session-id parent-session-id
                                            :owner-id owner-id
                                            :last-active-ms (now-ms)
                                            :lock (bt2:make-lock :name session-id)))))
      (when target
        (setf lane.target (lane-delivery-target lane target)))
      (when trigger-message-id
        (setf lane.trigger-message-id trigger-message-id))
      (setf lane.last-active-ms (now-ms))
      lane)))

(defun find-lane (lanes session-id)
  (bt2:with-lock-held ((lane-table-lock lanes))
    (gethash session-id lanes.table)))

(defun bind-lane-address (lanes address session-id)
  "Route ADDRESS — one platform message id — back to SESSION-ID's lane."
  (when (and (stringp address) (stringp session-id))
    (bt2:with-lock-held ((lane-table-lock lanes))
      (setf (gethash address lanes.addresses) session-id)))
  address)

(defun lane-for-address (lanes address)
  "The live lane owning ADDRESS, or NIL."
  ;; An address whose lane was reaped resolves to nothing — the reply opens a
  ;; fresh lane instead.
  (when (stringp address)
    (bt2:with-lock-held ((lane-table-lock lanes))
      (let ((session-id (gethash address lanes.addresses)))
        (and session-id (gethash session-id lanes.table))))))

;;; --- the ask a lane opened a thread for ---------------------------------------
;;; A lane the kit put in a thread of its own keeps the ask that opened it:
;;; the room the pointer goes to while the turn works, the room the answer
;;; surfaces in when it lands, and why that answer carries no reference of
;;; its own — the message it answers lives in the parent channel, not in the
;;; thread it hangs off. It rides a table rather than a CHANNEL-LANE slot for
;;; the reason *RECORDED-TURNS* does: lanes are live the moment their adapter
;;; runs, and the kit redefines no structure a running image already holds
;;; instances of. Spent when the answer lands, and dropped with the lane.

;;; :ROOM is the room the ask was typed in as ROOM-SESSION-ID names it — the
;;; record its exchange settles into beside the thread's own once the answer
;;; lands there (FINISH-TURN). :POINTER-ID rides while the pointer is up, and
;;; :LANDED says the answer reached the room the ask was typed in. The entry
;;; OUTLIVES both: what a thread lane is — a lane whose ask lives outside its
;;; own room — is a fact about every later post from it, not only about the
;;; first answer.
(nlk:define-side-table lane-origin (:test #'eq :synchronized t)
  "Lane -> (:channel-id :message-id :thread-id :room :landed [:note]
[:pointer-id]) for a lane the kit opened a thread for: where its ask was
typed, its message and the thread it opened — the answer landed there or
not. Empty for every lane that runs where its ask was typed.")

(defun lane-thread-origin (lane &aux (origin (lane-origin lane)))
  "The :channel-id/:message-id/:thread-id the lane still owes the ask's room
an answer for, or NIL — for a lane that never opened a thread, and for one
whose answer has landed there."
  (and origin (not (getf origin :landed)) origin))

(defun lane-reference (lane message-id)
  "MESSAGE-ID as the message a post from LANE may reference, or NIL when the
post may carry none: a lane the kit put in a thread answers from there, and
the ask it answers lives in the parent channel — or in the room the ask was
typed in, when the kit ROUTED it — neither of which is a message the thread
holds."
  ;; A platform refuses the whole post over a reference it cannot resolve, so
  ;; the line that says whose answer this is does not need one: the thread is
  ;; the lane.
  (if (lane-origin lane) nil message-id))

;;; A line typed in a lane's thread, or a peer's line in a team's thread
;;; (team.lisp HEAR-IN-RUNNING-TURN), is what the answer of the turn it
;;; starts builds on, so that answer goes up as a reply to it. The line is in
;;; the thread by construction, so the reference resolves where the lane's own
;;; ask would not. A line that reaches a settled lane is noted here, for the
;;; turn the gate admits; one that steers a running turn is noted with its
;;; steer (LANE-STEERED-LINES).
(nlk:define-side-table lane-heard-line (:test #'eq :synchronized t)
  "Lane -> (MESSAGE-ID . TURN-ID): the line the lane's next answer replies
to, from any turn but TURN-ID -- the one that was running when it came, if
any.")

(defun heard-reply (lane turn-id)
  "The message LANE's answer from TURN-ID replies to, taken: the line a turn
before it heard, the one TURN-ID was started to weigh. NIL for the turn the
line cut short, and for a lane that heard none."
  (let ((entry (lane-heard-line lane)))
    (when (and entry turn-id (not (equal (cdr entry) turn-id)))
      (setf (lane-heard-line lane) nil)
      (car entry))))

(defun take-heard-line (lane turn-id)
  "LANE's heard line, taken when it was noted while TURN-ID ran -- NIL: while
the lane was settled -- else NIL."
  (let ((entry (lane-heard-line lane)))
    (when (and entry (equal (cdr entry) turn-id))
      (setf (lane-heard-line lane) nil)
      (car entry))))

;;; Lines that steer one running turn each run a turn of their own, in the
;;; order they were said (NLK::DEQUEUE-NEXT-TURN), and each of those turns
;;; answers its own line. A steer is known by the command id the kit submits
;;; it under, which the engine keeps as the prompt id of the input that starts
;;; its turn, so a turn finds its line however many steers wait behind it. One
;;; slot per lane, overwritten by each steer, let the first line's answer
;;; reply to the line said after it, and the second line's to none.
(nlk:define-side-table lane-steered-lines (:test #'eq :synchronized t)
  "Lane -> the lines that steered its running turn and have not started their
own, oldest first: each a plist (:COMMAND ID :ASK MESSAGE-ID :REPLY
MESSAGE-ID :TURN TURN-ID), the turn set once the steer's input opens it.")

(defvar *steered-lines-lock* (bt2:make-lock :name "steered lines")
  "Guards each read and write of LANE-STEERED-LINES: the transport thread
notes a steer, the publishing thread binds and takes it.")

(defun note-steered-line (lane command-id ask-id reply-id)
  "Note that LANE's running turn is steered under COMMAND-ID: the turn the
steer opens answers ASK-ID, as a reply to REPLY-ID; either may be NIL."
  (bt2:with-lock-held (*steered-lines-lock*)
    (setf (lane-steered-lines lane)
          (append (remove command-id (lane-steered-lines lane)
                          :key (lambda (line) (getf line :command)) :test #'equal)
                  (list (list :command command-id :ask ask-id :reply reply-id :turn nil)))))
  command-id)

(defun forget-steered-line (lane command-id)
  "Drop LANE's steer COMMAND-ID, which opens no turn: the engine refused it,
or the turn it was to cut had ended and the ask went through the gate."
  (bt2:with-lock-held (*steered-lines-lock*)
    (setf (lane-steered-lines lane)
          (remove command-id (lane-steered-lines lane)
                  :key (lambda (line) (getf line :command)) :test #'equal)))
  nil)

(defun bind-steered-line (lane prompt-id turn-id)
  "TURN-ID starts from LANE's input PROMPT-ID: when that input is a steer of
the kit's, the turn is the one that answers its line."
  (when (and prompt-id turn-id)
    (bt2:with-lock-held (*steered-lines-lock*)
      (setf (lane-steered-lines lane)
            (mapcar (lambda (line)
                      (if (equal prompt-id (getf line :command))
                          (list* :turn turn-id line)
                          line))
                    (lane-steered-lines lane))))))

(defun take-steered-line (lane turn-id)
  "=> the plist of the line that steered LANE into TURN-ID, taken, or NIL
for a turn no steer of the kit's opened."
  (when turn-id
    (bt2:with-lock-held (*steered-lines-lock*)
      (let ((line (find turn-id (lane-steered-lines lane)
                        :key (lambda (line) (getf line :turn)) :test #'equal)))
        (when line
          (setf (lane-steered-lines lane) (remove line (lane-steered-lines lane))))
        line))))

(nlk:define-side-table digest-heard-line (:weakness :key :synchronized t)
  "Turn digest -> the line its turn was steered in by, which its answer
replies to (TAKE-STEERED-LINE).")

(defun forget-thread-origin (lane)
  "The answer landed in the ask's room: the lane owes nothing more."
  ;; Everything the origin says stays, because a thread lane keeps answering
  ;; without a reference.
  (nlk:when-let (origin (lane-origin lane))
    (setf (lane-origin lane) (list* :landed t origin)))
  nil)

(defun note-thread-spoken (thread-id)
  "Something the room can read reached the thread THREAD-ID: a word the turn
said out loud or a line somebody typed."
  ;; Whatever lane the kit opened that thread for holds something now, and a
  ;; silent answer never takes it away (LANE-EMPTY-THREAD) — the alternative
  ;; deletes what the room already read.
  ;;
  ;; Keyed on the THREAD and not on a lane because a line typed in a thread
  ;; opens a lane of its own: the lane that owns the thread is never the lane
  ;; the line arrives on. One entry per thread lane, so the walk is the table.
  (when thread-id
    (loop for lane being the hash-keys of *lane-origin*
            using (hash-value origin)
          when (and (equal thread-id (getf origin :thread-id))
                    (not (getf origin :spoken)))
            ;; Rewritten in the table for the FORGET-THREAD-ORIGIN reason: SETF
            ;; over the local would leave the table saying it is still empty.
            do (setf (lane-origin lane) (list* :spoken t origin))))
  nil)

(defun lane-empty-thread (lane &aux (origin (lane-origin lane)))
  "The origin of a thread the kit opened for LANE's ask that nothing but
chrome ever went into, or NIL."
  ;; A thread carrying a landed answer, a word the turn spoke or a line
  ;; somebody typed is not empty; neither is a lane the kit never opened a
  ;; thread for. What a silent answer retires (RETIRE-THREAD).
  ;; A thread the lane took rather than opened (:TAKEN) is its opener's, and
  ;; another bot's answer may already be in it: never this lane's to remove.
  (and origin
       (not (getf origin :landed))
       (not (getf origin :spoken))
       (not (getf origin :taken))
       (getf origin :thread-id)
       origin))

;;; --- the files a turn handed to its answer ------------------------------------
;;; ANSWER-FILE (host.lisp) records here, and the terminal delivery takes
;;; what its own turn recorded: an answer carries the files its turn handed
;;; over, wherever the answer lands. A table rather than a lane slot for the
;;; LANE-ORIGIN reason: lanes are live the moment their adapter runs,
;;; and the kit redefines no structure a running image already holds
;;; instances of.

(defvar *answer-files* (make-hash-table :test #'equal :synchronized t)
  "Session id -> ((TURN-ID . (PATHNAME ...)) ...): the files each running
turn handed to its answer with ANSWER-FILE, in the order they were handed,
plus :STEERED while a cut turn hands its files to the turn that replaces it.")

(defvar *answer-choices* (make-hash-table :test #'equal :synchronized t)
  "Session id -> ((TURN-ID . (LABEL ...)) ...): the choices each running turn
handed to its answer with ANSWER-CHOICES, the last set handed, plus :STEERED
while a cut turn hands its choices to the turn that replaces it.")

(defvar *answer-waits-origins* (make-hash-table :test #'equal :synchronized t)
  "Session id -> ((TURN-ID . (ORIGIN-TURN-ID ...)) ...): predecessor turn ids
whose steered or silent waiting handover continues into TURN-ID, so an
ANSWER-WAITS mark placed before the handover still rides the delivered answer.")

(defun normalize-turn-buckets (raw value-key)
  "RAW as an alist ((TURN-ID . VALUE) ...), upgrading a legacy single-turn
plist (:turn-id ID VALUE-KEY VALUE) left in place across a live patch."
  (cond ((null raw) nil)
        ((and (consp raw) (keywordp (car raw)))
         (let ((turn-id (getf raw :turn-id))
               (value (getf raw value-key)))
           (and value (list (cons turn-id value)))))
        (t raw)))

(defun store-turn-buckets (table session-id buckets)
  (if buckets
      (setf (gethash session-id table) buckets)
      (remhash session-id table)))

(defun peek-turn-bucket (table session-id turn-id value-key)
  (sb-ext:with-locked-hash-table (table)
    (let ((buckets (normalize-turn-buckets (gethash session-id table) value-key)))
      (cdr (assoc turn-id buckets :test #'equal)))))

(defun put-turn-bucket (table session-id turn-id value value-key)
  (sb-ext:with-locked-hash-table (table)
    (let* ((buckets (normalize-turn-buckets (gethash session-id table) value-key))
           (rest (remove turn-id buckets :key #'car :test #'equal)))
      (store-turn-buckets table session-id (cons (cons turn-id value) rest))
      value)))

(defun take-turn-bucket (table session-id turn-id value-key)
  (sb-ext:with-locked-hash-table (table)
    (let* ((buckets (normalize-turn-buckets (gethash session-id table) value-key))
           (entry (assoc turn-id buckets :test #'equal)))
      (when entry
        (store-turn-buckets table session-id (remove entry buckets :test #'eq)))
      (cdr entry))))

(defun move-turn-bucket (table session-id from-key to-key value-key combine)
  (sb-ext:with-locked-hash-table (table)
    (let* ((buckets (normalize-turn-buckets (gethash session-id table) value-key))
           (source (assoc from-key buckets :test #'equal)))
      (when source
        (let* ((without-source (remove source buckets :test #'eq))
               (target (assoc to-key without-source :test #'equal))
               (rest (if target (remove target without-source :test #'eq) without-source))
               (merged (if target
                           (funcall combine (cdr source) (cdr target))
                           (cdr source))))
          (store-turn-buckets table session-id (cons (cons to-key merged) rest))
          merged)))))

(defun take-answer-files (lane turn-id)
  "The files LANE's TURN-ID handed to its answer, in the order they were
handed -- NIL when it handed none."
  ;; Taken strictly for TURN-ID: an overlapping turn's delivery on another
  ;; worker thread cannot wipe files belonging to a different turn.
  (take-turn-bucket *answer-files* lane.session-id turn-id :files))

(defun add-answer-files (lane turn-id paths)
  "Hand PATHS to the answer LANE's TURN-ID delivers, after the files that turn
handed already. => every file the answer now carries, in the order handed."
  (sb-ext:with-locked-hash-table (*answer-files*)
    (let* ((buckets (normalize-turn-buckets (gethash lane.session-id *answer-files*) :files))
           (entry (assoc turn-id buckets :test #'equal))
           (files (append (cdr entry) paths))
           (rest (if entry (remove entry buckets :test #'eq) buckets)))
      (store-turn-buckets *answer-files* lane.session-id (cons (cons turn-id files) rest))
      files)))

(defun set-answer-choices (lane turn-id labels)
  "Hand LABELS to the answer LANE's TURN-ID delivers, replacing any earlier
choices on that same turn without touching other turns."
  (put-turn-bucket *answer-choices* lane.session-id turn-id labels :labels))

(defun take-answer-choices (lane turn-id)
  "The choices LANE's TURN-ID handed to its answer, or NIL -- taken, as files
are (TAKE-ANSWER-FILES)."
  (take-turn-bucket *answer-choices* lane.session-id turn-id :labels))

(defun disown-answer-handoffs (lane turn-id)
  "Hand TURN-ID's undelivered files, choices and waiting-mark provenance on
LANE to the successor turn (a steer, or a wake taking over a silent
background-pending turn)."
  (when turn-id
    (let ((session lane.session-id))
      (move-turn-bucket *answer-files* session turn-id :steered :files
                        (lambda (incoming existing) (append existing incoming)))
      (move-turn-bucket *answer-choices* session turn-id :steered :labels
                        (lambda (incoming existing) (declare (ignore existing)) incoming))
      (sb-ext:with-locked-hash-table (*answer-waits-origins*)
        (let* ((buckets (normalize-turn-buckets (gethash session *answer-waits-origins*) :origins))
               (entry (assoc turn-id buckets :test #'equal))
               (without-turn (if entry (remove entry buckets :test #'eq) buckets))
               (steered (assoc :steered without-turn :test #'eq))
               (rest (if steered (remove steered without-turn :test #'eq) without-turn))
               (origins (append (cdr steered) (cdr entry) (list turn-id))))
          (store-turn-buckets *answer-waits-origins* session
                              (cons (cons :steered origins) rest)))))))

(defun adopt-answer-handoffs (lane turn-id)
  "Claim any files, choices and waiting-mark provenance a cut predecessor turn
handed on for LANE's TURN-ID."
  (when turn-id
    (let ((session lane.session-id))
      (move-turn-bucket *answer-files* session :steered turn-id :files
                        (lambda (handed existing) (append handed existing)))
      (move-turn-bucket *answer-choices* session :steered turn-id :labels
                        (lambda (handed existing) (or existing handed)))
      (move-turn-bucket *answer-waits-origins* session :steered turn-id :origins
                        (lambda (handed existing) (append handed existing))))))

(defun drop-answer-handoffs (lane turn-id)
  "Drop undelivered files, choices and waiting-mark provenance belonging to
TURN-ID on LANE (e.g. a failed or cancelled turn) so they cannot leak."
  (when turn-id
    (take-turn-bucket *answer-files* lane.session-id turn-id :files)
    (take-turn-bucket *answer-choices* lane.session-id turn-id :labels)
    (take-turn-bucket *answer-waits-origins* lane.session-id turn-id :origins)))

;;; An answer that waits on the person it answers -- a question, a go or no-go --
;;; is marked so by its turn (ANSWER-WAITS; choices on it mark it too), never
;;; guessed from its words: a fact in the session's log (NLE:ANSWER-WAITS),
;;; which every listing of sessions reads. The mark is written down beside the
;;; messages the answer posted as, too, so whoever reads the room's newest
;;; message reads whether it waits: a reply after it moves the room on, and
;;; the mark with it.

(defun answer-mark-with-origins (lane turn-id origins)
  (multiple-value-bind (question turn) (and (nlk:store-open-p) (nlk:session-waits lane.session-id))
    (cond ((and question (equal turn turn-id))
           (values t (and (plusp (length question)) question) nil))
          ((and question (member turn origins :test #'equal))
           (values t (and (plusp (length question)) question) t))
          (t (values nil nil nil)))))

(defun answer-mark (lane turn-id)
  "(values WAITS-P QUESTION INHERITED-P) of the mark LANE's TURN-ID (or a
steered predecessor that handed off to it) put on its answer (ANSWER-WAITS:
the session's newest, NLK:SESSION-WAITS), QUESTION NIL for the answer's own
last line."
  (answer-mark-with-origins
   lane turn-id
   (peek-turn-bucket *answer-waits-origins* lane.session-id turn-id :origins)))

(defun take-answer-mark (lane turn-id)
  "Like ANSWER-MARK, consuming TURN-ID's handover provenance once."
  (answer-mark-with-origins
   lane turn-id
   (take-turn-bucket *answer-waits-origins* lane.session-id turn-id :origins)))

(defun mark-choices-waiting (lane turn-id &optional question)
  "Mark LANE's TURN-ID answer as waiting in the session store -- for choices,
or to carry forward a QUESTION placed on a steered predecessor turn."
  ;; As NOTE-ANSWER-WAITING: the answer has posted, and a store that refuses
  ;; the mark costs the listing one ball, never the answer.
  (when (nlk:store-open-p)
    (nlk:with-handlers ((error (condition)
                          (warn "could not mark ~a waiting: ~a" lane.session-id condition)))
      (nle:answer-waits :question question :session lane.session-id :turn turn-id))))

(defun waiting-key (room message-id)
  "The state key the mark on MESSAGE-ID, posted in ROOM, is written under."
  (format nil "waiting:~a:~a" room message-id))

(defun note-answer-waiting (host room message-ids question)
  "Write down that the answer HOST posted in ROOM as MESSAGE-IDS waits on the
person it answers, on QUESTION -- or, with none, on its own last line."
  ;; The answer has posted: a store that refuses the mark costs the board one
  ;; line, never the answer's card.
  (when (nlk:store-open-p)
    (nlk:with-handlers ((error (condition)
                          (warn "~a could not mark ~a waiting: ~a" (host-id host) room condition)))
      (let ((json (nlk:encode-json-object (nlk:json-object "question" (or question "")))))
        (dolist (id message-ids)
          (working-state-put (format nil "channel-~a" (host-id host)) (waiting-key room id) json))))))

(defun answer-waiting (host room message-id)
  "What the answer HOST posted in ROOM as MESSAGE-ID waits on: the question
its turn named, \"\" for its own last line, or NIL when it waits on nobody."
  (let ((json (and (nlk:store-open-p)
                   (nlk:session-state-get (format nil "channel-~a" (host-id host))
                                          (waiting-key room message-id)))))
    (and json (or (nlk:json-value (nlk:decode-json json) :string "question") ""))))

;;; Discord takes ten attachments on one message and refuses a plan that names
;;; more, so no delivery builds one.
(defparameter +answer-file-count-cap+ 10
  "Files one answer's message carries.")

(defparameter +answer-file-byte-cap+ (* 8 1024 1024)
  "Largest file one answer attaches, in bytes — under Discord's default
upload allowance of 10 MiB, so one oversize file cannot take a whole answer
down with it. A larger file stays on the host for POST-FILE.")

(defun attachable-file-size (pathname)
  "PATHNAME's size in bytes when it names an existing regular file; NIL for
a directory, a missing path, or anything unreadable."
  ;; LSTAT keeps the check off the file's contents — a submodule or a dangling
  ;; path never rides an answer.
  (nlk:with-handlers ((error () nil))
    (let ((stat (sb-posix:lstat (namestring pathname))))
      (when (sb-posix:s-isreg (sb-posix:stat-mode stat))
        (sb-posix:stat-size stat)))))

(defun riding-answer-files (paths &aux (files '()) (refusals '()))
  "(values FILES REFUSALS) for PATHS handed to one answer, in the order
handed: FILES the ones its message carries, and a (PATH KIND WHY) in REFUSALS
for each one it does not -- KIND :GONE, :SIZE or :COUNT."
  ;; The one judge of what rides: ANSWER-FILE asks it before it takes a file,
  ;; so its receipt never names a file the delivery then drops, and the
  ;; delivery asks it again for a file that changed in between. Existing
  ;; regular files only, never more than one message's practical cap; a file
  ;; handed twice rides once.
  (dolist (path paths)
    (let* ((probe (ignore-errors (probe-file path)))
           (size (and probe (attachable-file-size probe))))
      (cond ((null size)
             (push (list path :gone "is gone or names no file") refusals))
            ((> size +answer-file-byte-cap+)
             (push (list path :size (format nil "is ~:d bytes, over the ~:d one answer attaches"
                                            size +answer-file-byte-cap+))
                   refusals))
            ((member probe files :test #'equal) nil)
            ((>= (length files) +answer-file-count-cap+)
             (push (list path :count (format nil "would be one past the ~d files one answer carries"
                                             +answer-file-count-cap+))
                   refusals))
            (t (setf files (append files (list probe)))))))
  (values files (nreverse refusals)))

(defun handed-answer-files (lane turn-id)
  "The files LANE's TURN-ID handed to its answer so far, left in place --
what TAKE-ANSWER-FILES would take."
  (peek-turn-bucket *answer-files* lane.session-id turn-id :files))

(defun collect-answer-files (lane turn-id)
  "The files one answer carries: what the turn handed with ANSWER-FILE —
the model's explicit choice, in the order handed."
  ;; TAKEN, so an answer carries its files once. ANSWER-FILE refused at the
  ;; hand-over what would not ride; a file that changed since is warned of.
  (multiple-value-bind (files refusals) (riding-answer-files (take-answer-files lane turn-id))
    (loop for (path nil why) in refusals
          do (warn "~a answer file ~a ~a" lane.session-id path why))
    files))

;;; A lane is a fork frozen at its room's head, so a head move on the room — a
;;; /new, an /undo, a rewind from a shell — leaves it composing a record the
;;; room no longer holds. A settled one is dropped at once (RETIRE-ROOM-LANES);
;;; one still running answers its turn and goes with the next reap, and until
;;; then no line talks to it without a reply gesture (CONVERSATION-LANE). A
;;; table rather than a slot, for the LANE-ORIGIN reason.
(nlk:define-side-table lane-retired (:test #'eq :synchronized t)
  "Lane -> T once its room's head moved under it.")

(nlk:define-side-table lane-woken (:test #'eq :synchronized t)
  "Lane -> T while it runs on a turn that took it back after the reaper let it
go (ADOPT-LANE), until an ask comes to it again (LANE-WOKEN-NOTE).")

(defun remove-lane (lanes session-id)
  "Drop the lane and every address that routed to it."
  (bt2:with-lock-held ((lane-table-lock lanes))
    (let ((addresses lanes.addresses) (lane (gethash session-id lanes.table)))
      (when lane
        ;; The lane is being reaped: forget its thread origin entirely.
        (forget-lane-origin lane)
        (forget-lane-retired lane)
        (forget-lane-woken lane)
        (remhash lane.session-id *answer-files*)
        (remhash lane.session-id *answer-choices*)
        (remhash lane.session-id *answer-waits-origins*))
      (remhash session-id lanes.table)
      ;; Removing the entry the walk stands on is the one change a walk allows.
      (loop for address being the hash-keys of addresses
              using (hash-value owner)
            when (equal owner session-id) do (remhash address addresses))))
  t)

(defun lane-count (lanes)
  (bt2:with-lock-held ((lane-table-lock lanes))
    (hash-table-count lanes.table)))

(defun map-lanes (lanes function)
  "Call FUNCTION with each lane."
  ;; Iteration order is unspecified; callers stay order-independent. The
  ;; lanes are taken under the table lock and called outside it.
  (mapc function (bt2:with-lock-held ((lane-table-lock lanes))
                   (loop for lane being the hash-values of lanes.table collect lane)))
  (values))
