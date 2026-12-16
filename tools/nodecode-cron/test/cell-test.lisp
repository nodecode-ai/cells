;;;; cell-test.lisp --- lifecycle, the registry row, the fire, the outcome.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; What is proved here is the cell's own wiring: the config surface, the
;;;; hooks and /cron, the registry round trip through a real store, that
;;;; a due job fires once through the stubbed ingress with the schedule
;;;; advanced first, that the outcome read off the :frame point lands on the
;;;; record and the board, that SILENT settles quietly, that lateness within
;;;; grace fires and beyond it misses, that a fire runs under its job's
;;;; timeout as its turn's budget, that a duplicate admission is recorded and not retried, that
;;;; a job whose fires keep failing pauses itself and tells its origin once, that
;;;; a job's own session is refused the scheduling verbs, and that an answer
;;;; is sent to the session that scheduled the job as its next request --
;;;; one user message, the fire line then the answer -- held on the row
;;;; while the ingress refuses it.

(in-package #:nodecode.test)

(nlk:access (job nodecode-cron::job))

(defun cron-add (schedule prompt &rest keys &key origin &allow-other-keys)
  "ADD-JOB behind the test's clock unless the caller names one, scheduled from
session ORIGIN when given."
  (let ((nlk:*scribe-session-id* (or origin nlk:*scribe-session-id*)))
    (apply #'nodecode-cron::add-job schedule prompt
           (append (alexandria:remove-from-plist keys :origin) (list :now +cron-now+)))))

;;; --- lifecycle ---------------------------------------------------------------------

(define-cell-lifecycle-tests "cron"
  (:config "timeout_minutes" 3)
  (:hooks :frame 'nle:turn-budget)
  (:help :cron)
  (:command "cron")
  (:running (is (equal nodecode-cron::+primer+ (nle:help :cron)))
            (is (= 3 (nodecode-cron::setting :timeout-minutes)) "timeout_minutes is read")
            (is (= 3 (nodecode-cron::setting :pause-after-failures)) "pause_after_failures defaults to 3")
            (is (bt2:thread-alive-p (nlk:worker-thread nodecode-cron::*worker*)) "the ticker runs"))
  (:stopped (is (null nodecode-cron::*worker*) "and the ticker is gone"))
  (:refused ("timeout_minutes" 0))
  (:idle cron:cron-error (cron:jobs) (cron:add "30m" "x")))

;;; --- the registry -----------------------------------------------------------------------

(deftest cron-cell-registry-round-trips-through-the-store (with-cron-runtime (:store t))
  (let ((job (cron-add "every day at 9am" "Summarize the inbox"
                       :name "Inbox digest" :timeout-minutes 3)))
    (is-shape job (.id "inbox-digest" "the id is the name's slug") (.session "cron-inbox-digest"))
    (is (nlk:on-standby-p "cron-inbox-digest"))
    (is-shape job (.next-at = (cron-local 2026 9 5 9 0)) (.timeout = 180))
    (is (nlk:session-state-get "cron" "jobs") "the registry row exists")
    ;; A second job with the same name gets the next id.
    (is (equal "inbox-digest-2"
               (nodecode-cron::job-id (cron-add "30m" "again" :name "Inbox digest"))))
    (setf nodecode-cron::*jobs* '())
    (is (= 2 (nodecode-cron::load-jobs)) "reloading reads both back")
    (let ((back (nodecode-cron::find-job "inbox-digest")))
      (is-present back "the first job came back"
        (is (equal "Summarize the inbox" (nodecode-cron::job-prompt back)))
        (is (equal "every day at 9am"
                   (nodecode-cron::schedule-display (nodecode-cron::job-schedule back))))
        (is (equal '((0) (9) t t t)
                   (nodecode-cron::schedule-fields (nodecode-cron::job-schedule back))))
        (is-shape back (nodecode-cron::job-next-at = (cron-local 2026 9 5 9 0))
          (nodecode-cron::job-state eq :active) (nodecode-cron::job-timeout = 180))))
    (with-stubbed-fdefinitions ((get-universal-time () +cron-now+))
      (is (search
           "inbox-digest  active  every day at 9am  next 2026-09-05 09:00 (in 23h)  last never fired"
           (cron:jobs))))
    (is (search "prompt: Summarize the inbox" (cron:show "inbox-digest")))
    (is (search "has not run yet" (cron:runs "inbox-digest")))
    (is (search "removed" (cron:remove "inbox-digest-2")))
    (setf nodecode-cron::*jobs* '())
    (is (= 1 (nodecode-cron::load-jobs)) "the removal was written")))

(deftest cron-cell-list-answers-what-jobs-does (with-cron-runtime (:store t))
  (is (eq :external (nth-value 1 (find-symbol "LIST" '#:nodecode-cron))) "cron:list reads in any package")
  (is (not (eq 'cron:list 'cl:list)) "and shadows CL:LIST inside the cell only")
  (is (equal (cron:jobs) (cron:list)) "with no jobs")
  (cron-add "every day at 9am" "Summarize the inbox" :name "Inbox digest")
  (cron-add "30m" "Check the queue" :name "queue")
  (with-stubbed-fdefinitions ((get-universal-time () +cron-now+))
    (is (equal (cron:jobs) (cron:list)) "(cron:list) answers what (cron:jobs) does")
    (is (equal (cron:jobs) (eval (read-from-string "(cron:list)"))) "as a model's eval form reads it")
    (is (search "inbox-digest  active  every day at 9am" (cron:list)))))

(defun cron-row (key)
  "(values TEXT VER) of the registry row KEY."
  (nlk:session-state-get "cron" key))

(defun cron-row-ver (key)
  (nth-value 1 (cron-row key)))

(defun cron-row-jobs (key)
  "The job objects the registry row KEY lists."
  (coerce (nlk:json-array (nlk:decode-json (cron-row key)) "jobs") 'list))

(defun cron-row-entry (id)
  "Job ID's entry in the jobs row."
  (find id (cron-row-jobs "jobs") :key (lambda (entry) (nlk:json-value entry :string "id")) :test #'equal))

(defun cron-job-texts ()
  "Every job as the JSON text it persists as, oldest first."
  (mapcar (lambda (job) (nlk:encode-json-object (nodecode-cron::job-json job)))
          (reverse nodecode-cron::*jobs*)))

(deftest cron-cell-registry-keeps-each-job-in-rows-of-its-own (with-cron-runtime (:store t :submits t))
  (let ((long (format nil "Summarize the inbox. ~a" (make-string 6000 :initial-element #\p))))
    (cron-add "every day at 9am" long :name "Inbox digest")
    (cron-add "30m" "Check the queue" :name "queue")
    (let ((document (nlk:decode-json (cron-row "jobs"))))
      (is (eql 2 (nlk:json-value document :integer "version")) "the jobs row says the jobs have rows of their own")
      (is (equal '("inbox-digest" "queue")
                 (mapcar (lambda (entry) (nlk:json-value entry :string "id")) (cron-row-jobs "jobs"))) "and holds every job whole, oldest first, for the cells that read it")
      (is (equal long (nlk:json-value (cron-row-entry "inbox-digest") :string "prompt"))))
    (is (equal '("inbox-digest" "queue")
               (coerce (nlk:json-array (nlk:decode-json (cron-row "job-ids")) "ids") 'list)) "job-ids lists the ids oldest first")
    (is (search long (cron-row "job:inbox-digest")) "the definition row holds the prompt")
    (is (not (search "ppppp" (cron-row "run:inbox-digest"))) "the run row does not")
    (is (< (length (cron-row "run:queue")) 300) "a run row is a few hundred bytes")
    ;; A fire moves running fields only: one small row is written.
    (let ((jobs (cron-row-ver "jobs"))
          (definition (cron-row-ver "job:queue"))
          (run (cron-row-ver "run:queue"))
          (idle (cron-row-ver "run:inbox-digest")))
      (is (= 1 (nodecode-cron::tick (+ +cron-now+ 1800))) "the queue job fires")
      (is (> (cron-row-ver "run:queue") run) "its run row is written")
      (is (= definition (cron-row-ver "job:queue")) "its definition row is not")
      (is (= idle (cron-row-ver "run:inbox-digest")) "nor the row of a job the tick did not move")
      (is (= jobs (cron-row-ver "jobs")) "nor every job's prompt again")
      (is (nodecode-cron::snapshot-due-at) "the jobs row is owed later")
      (is (= 0 (nlk:json-value (cron-row-entry "queue") :integer "fires")) "so it lags meanwhile")
      ;; A reload reads the run rows over the lagging jobs row.
      (setf nodecode-cron::*jobs* '())
      (is (= 2 (nodecode-cron::load-jobs)))
      (is (= 1 (nodecode-cron::job-fires (nodecode-cron::find-job "queue"))) "the fire survives a restart before the jobs row")
      (is (equal long (nodecode-cron::job-prompt (nodecode-cron::find-job "inbox-digest"))))
      (let ((jobs (cron-row-ver "jobs")))
        (nodecode-cron::persist-jobs)
        (is (> (cron-row-ver "jobs") jobs) "a loaded image writes the jobs row afresh once")))
    ;; Lagged past +SNAPSHOT-SECONDS+, a quiet tick writes the jobs row.
    (setf (nodecode-cron::job-fires (nodecode-cron::find-job "queue")) 5)
    (let ((jobs (cron-row-ver "jobs")))
      (nodecode-cron::persist-jobs)
      (is (= jobs (cron-row-ver "jobs")) "a running field alone leaves the jobs row lagging")
      (is (search "\"fires\":5" (cron-row "run:queue")))
      (is (not (nodecode-cron::snapshot-due-p)) "not yet owed")
      (setf nodecode-cron::*snapshot-at* (- (get-universal-time) nodecode-cron::+snapshot-seconds+ 1))
      (is (nodecode-cron::snapshot-due-p))
      (is (= 0 (nodecode-cron::tick (+ +cron-now+ 1900))) "nothing fires")
      (is (> (cron-row-ver "jobs") jobs) "the lagging jobs row is written")
      (is (= 5 (nlk:json-value (cron-row-entry "queue") :integer "fires")) "with the running fields in it")
      (is (not (nodecode-cron::snapshot-due-p))))
    ;; An edit, a pause and a removal reach the jobs row at once.
    (let ((jobs (cron-row-ver "jobs")) (definition (cron-row-ver "job:queue")))
      (cron:edit "queue" :prompt "Check the queue twice")
      (is (> (cron-row-ver "job:queue") definition) "an edit writes the definition row")
      (is (> (cron-row-ver "jobs") jobs) "and the jobs row")
      (is (equal "Check the queue twice" (nlk:json-value (cron-row-entry "queue") :string "prompt"))))
    (let ((jobs (cron-row-ver "jobs")))
      (cron:pause "queue")
      (is (> (cron-row-ver "jobs") jobs) "a pause reaches the jobs row at once")
      (is (equal "paused" (nlk:json-value (cron-row-entry "queue") :string "state"))))
    (cron:remove "queue")
    (is (null (cron-row "job:queue")) "a removed job's definition row is deleted")
    (is (null (cron-row "run:queue")) "and its run row")
    (is (equal '("inbox-digest") (mapcar (lambda (entry) (nlk:json-value entry :string "id")) (cron-row-jobs "jobs"))))
    (setf nodecode-cron::*jobs* '())
    (is (= 1 (nodecode-cron::load-jobs)) "the removal was written")))

(deftest cron-cell-registry-splits-a-single-row-registry-losing-nothing (with-cron-runtime (:store t))
  (let ((digest (cron-add "every day at 9am" "Summarize the inbox" :name "digest" :timeout-minutes 3
                                                                   :check "test -s inbox" :cwd "/tmp/"
                                                                   :origin "s-origin"))
        (queue (cron-add "30m" "Check the queue" :name "queue")))
    ;; Every running field a tick or a wake writes.
    (setf (nodecode-cron::job-last digest) (list :at +cron-now+ :status "error" :line "boom" :turn-id "t9")
          (nodecode-cron::job-failures digest) 2
          (nodecode-cron::job-fires digest) 7
          (nodecode-cron::job-report digest) (list :input "digest at 09:00" :answer "the answer" :at +cron-now+)
          (nodecode-cron::job-state queue) :paused
          (nodecode-cron::job-wake queue) (list :min 900 :max 14400 :gap 1800 :calls 40 :allowance 2.5
                                 :cursor +cron-now+ :fired-at +cron-now+ :why "quiet" :cause :asked))
    (let ((texts (cron-job-texts)))
      ;; As an older build leaves a store: one jobs row with no version, beside
      ;; rows a split wrote before a downgrade.
      (nlk:session-state-put "cron" "jobs"
                             (nlk:encode-json-object
                              (nlk:json-object "jobs" (coerce (mapcar #'nodecode-cron::job-json
                                                                      (reverse nodecode-cron::*jobs*))
                                                              'vector))))
      (nlk:session-state-put "cron" "job-ids" "{\"ids\":[\"digest\",\"ghost\"]}")
      (nlk:session-state-put "cron" "run:digest" "{\"id\":\"digest\",\"state\":\"active\",\"fires\":1}")
      (nlk:session-state-put "cron" "job:ghost" "{\"id\":\"ghost\"}")
      (nlk:session-state-put "cron" "run:ghost" "{\"id\":\"ghost\"}")
      (setf nodecode-cron::*jobs* '())
      (is (= 2 (nodecode-cron::load-jobs)))
      (is (equal texts (cron-job-texts)) "every field of every job came back from the old row")
      (is (= 7 (nodecode-cron::job-fires (nodecode-cron::find-job "digest"))) "the old row wins over a run row older than it")
      (is (eql 2 (nlk:json-value (nlk:decode-json (cron-row "jobs")) :integer "version")) "split at once")
      (is (search "\"fires\":7" (cron-row "run:digest")) "the stale run row is replaced")
      (is (null (cron-row "job:ghost")) "a gone job's rows are deleted")
      (is (null (cron-row "run:ghost")))
      ;; The rows alone hold it all: with the jobs row gone, every field reads back.
      (nlk:session-state-delete "cron" "jobs")
      (setf nodecode-cron::*jobs* '())
      (is (= 2 (nodecode-cron::load-jobs)))
      (is (equal texts (cron-job-texts)) "every field of every job came back from the rows"))))

(deftest cron-cell-registry-rows-skip-the-history-a-kernel-can-skip (with-cron-runtime (:store t))
  ;; This kernel, whichever it is: the probe reads its lambda list, and the rows are written.
  (is (eq (nodecode-cron::takes-history-p #'nlk:session-state-put)
          (and (search "HISTORY" (prin1-to-string (sb-kernel:%fun-lambda-list #'nlk:session-state-put))) t)) "the probe reads the writer's lambda list")
  (cron-add "30m" "Check the queue" :name "queue")
  (is (cron-row "run:queue") "written through the real kernel call")
  (flet ((exercise ()
           (cron:edit "queue" :prompt "Check the queue twice")
           (cron-add "every day at 9am" "Digest" :name "digest")
           (cron:remove "digest")))
    ;; A kernel whose writers take :HISTORY is passed :HISTORY NIL for every row.
    (let ((calls '()))
      (with-stubbed-fdefinitions
          ((nlk:session-state-put (session key value &key (ws "main") (history t))
             (when (equal session "cron") (push (cl:list :put key history) calls))
             (funcall original session key value :ws ws))
           (nlk:session-state-delete (session key &key (ws "main") (history t))
             (when (equal session "cron") (push (cl:list :delete key history) calls))
             (funcall original session key :ws ws)))
        (is (nodecode-cron::takes-history-p #'nlk:session-state-put) "the probe sees :HISTORY")
        (exercise))
      (is (find "run:digest" calls :key #'second :test #'equal) "the new job's rows are written")
      (is (find :delete calls :key #'first) "and deleted with it")
      (is (notany #'third calls) "no registry row asks for a history row"))
    ;; A kernel from before :HISTORY is never passed it: the keyword would be refused.
    (let ((calls '()))
      (with-stubbed-fdefinitions
          ((nlk:session-state-put (session key value &key (ws "main"))
             (when (equal session "cron") (push key calls))
             (funcall original session key value :ws ws))
           (nlk:session-state-delete (session key &key (ws "main"))
             (when (equal session "cron") (push key calls))
             (funcall original session key :ws ws)))
        (is (not (nodecode-cron::takes-history-p #'nlk:session-state-put)))
        (exercise))
      (is (member "run:digest" calls :test #'equal) "the rows are written all the same")))
  (is (equal "Check the queue twice" (nodecode-cron::job-prompt (nodecode-cron::find-job "queue")))))

(deftest cron-cell-the-ticker-wakes-for-a-lagging-jobs-row (with-cron-runtime ())
  (let ((now (get-universal-time)))
    (is (= nodecode-cron::+longest-sleep-seconds+ (nodecode-cron::seconds-until-wake now)) "no jobs, nothing owed")
    (setf nodecode-cron::*snapshot-stale* t
          nodecode-cron::*snapshot-at* (- now (- nodecode-cron::+snapshot-seconds+ 10)))
    (is (= 10 (nodecode-cron::seconds-until-wake now)) "the lagging jobs row is owed in ten seconds")))

(deftest cron-cell-registry-holds-at-most-its-quota-of-jobs (with-cron-runtime ())
  (let ((nodecode-cron::+most-jobs+ 2))
    (cron-add "30m" "one")
    (cron-add "30m" "two")
    (is (signals-error cron:cron-error (cron-add "30m" "three")) "a third is refused")
    (is (= 2 (length nodecode-cron::*jobs*)))))

;;; --- the fire ------------------------------------------------------------------------------

(deftest cron-cell-tick-fires-a-due-job-once-and-settles-its-outcome ()
  (with-cron-runtime (:submits t)
    (let* ((job (cron-add "every 2h" "Say hello" :name "hello"))
           (due (cron-local 2026 9 4 12 0)))
      (is (= due (nodecode-cron::job-next-at job)) "due in two hours")
      (is (= 0 (nodecode-cron::tick +cron-now+)) "nothing due yet")
      (is (null (cron-submits)))
      (is (= 1 (nodecode-cron::tick due)) "one fire at the due instant")
      (let ((submit (first (cron-submits))))
        (is-present submit "the submit reached the seam"
          (is-shape submit (:session "cron-hello" "into the job's session")
            (:command-id (format nil "cron:hello:~d" (nodecode-cron::unix-from-universal due)))
            (:job-id "hello"))
          (is (search "Say hello" (getf submit :prompt)) "the prompt is the job's")
          (is (search "[cron \"hello\", fire 1, 2026-09-04 12:00, schedule every 2h."
                      (getf submit :prompt)))
          (is (search "answer exactly SILENT" (getf submit :prompt)))))
      (is-shape job (nodecode-cron::job-next-at = (+ due 7200)) (nodecode-cron::job-fires = 1))
      (is (= 1 (length nodecode-cron::*inflight*)) "one fire in flight")
      (is (equal "t1" (nodecode-cron::fire-turn-id (first nodecode-cron::*inflight*))))
      (is (= 0 (nodecode-cron::tick due)) "the same instant does not fire twice")
      ;; The turn answers, then completes; both frames arrive on the observer.
      (is (eq t (cron-publish "turn.assistant_message_completed" "cron-hello"
                              :payload (nlk:json-object
                                        "message" (nlk:json-object "role" "assistant" "content"
                                                                   (format nil "Hello there~%and more"))))))
      (cron-finish "cron-hello")
      (is (equal "turn.completed"
                 (nodecode-cron::fire-status (first nodecode-cron::*inflight*))))
      (nodecode-cron::tick (+ due 30))
      (is (null nodecode-cron::*inflight*) "the tick settled it")
      (let ((last (nodecode-cron::job-last job)))
        (is-shape last (:status "ok") (:line "Hello there" "the answer's first line")
          (:turn-id "t1")))
      (is (equal "cron hello: Hello there" (cron-board-text "hello")))
      (is (null (nodecode-cron::job-report job)))
      (is (search "last ok 09-04 12:00 \"Hello there\"" (cron:jobs))))))

(deftest cron-cell-a-jobs-session-is-named-for-the-job (with-cron-runtime (:store t))
  ;; Every list reads the session as the job -- "hello · every 2h" -- not as
  ;; its first fire's header, which the model still reads as the prompt. The
  ;; fire that makes the session names it, once.
  (with-stubbed-fdefinitions ((nodecode-cron::submit-prompt (session prompt command-id job-id)
                                (declare (ignore job-id))
                                (let ((admission (nlk:admit-active-turn-input session command-id prompt)))
                                  (values (nlk:active-input-admission-disposition admission)
                                          (nlk:active-input-admission-turn-id admission)))))
    (cron-add "every 2h" "Say hello" :name "hello")
    (is (= 1 (nodecode-cron::tick (cron-local 2026 9 4 12 0))) "the first fire")
    (is (equal "hello · every 2h" (nlk::session-title "cron-hello")))
    (let ((input (nlk:events :session-id "cron-hello" :kind nlk::+kind-input-committed+
                             :as :payload :order :oldest)))
      (is (search "[cron \"hello\", fire 1" (gethash "message" input)) "the prompt still opens on the header"))))

(deftest cron-cell-blank-and-every-silence-spelling-go-quiet ()
  ;; The marker is not one spelling, and a blank answer is silence too: none
  ;; of these reaches the board or the notices.
  (dolist (answer '(" [SILENT] " "NO_REPLY" " no reply " "[SILENT]" ""
                    ;; A fire that never wrote an answer at all is the same silence.
                    nil))
    (with-cron-runtime (:submits t :job (job "in 1m" "Report only news" :name "quiet"))
      (nodecode-cron::tick (+ +cron-now+ 60))
      (is (eq :done (nodecode-cron::job-state job)) "a one-shot is done once fired")
      (is (null (nodecode-cron::job-next-at job)))
      (cron-finish "cron-quiet" answer)
      (nodecode-cron::tick (+ +cron-now+ 90))
      (is (equal "silent" (getf (nodecode-cron::job-last job) :status))
          (format nil "~s settles silently" answer))
      (is (null (cron-board-text "quiet")) "nothing on the board"))))

(deftest cron-cell-a-silent-success-takes-a-failure-off-the-board ()
  ;; A watcher answers SILENT until there is news: its first good fire after
  ;; a failed one must not leave the failure standing as the job's state.
  (with-cron-runtime (:submits t :job (job "15m" "Report only news" :name "watch"))
    (nodecode-cron::tick (+ +cron-now+ 900))
    (cron-publish "turn.failed" "cron-watch" :payload (nlk:json-object "detail" "not logged in"))
    (nodecode-cron::tick (+ +cron-now+ 901))
    (is (equal "cron watch failed: not logged in" (cron-board-text "watch")))
    (nodecode-cron::tick (+ +cron-now+ 1800))
    (cron-finish "cron-watch" "SILENT")
    (nodecode-cron::tick (+ +cron-now+ 1801))
    (is (equal "silent" (getf (nodecode-cron::job-last job) :status)))
    (is (null (cron-board-text "watch")) "the failure is off the board")
    (is (null (cell-notice "cron:watch")) "and off the notices")))

(deftest cron-cell-failed-and-cancelled-turns-land-on-the-record ()
  (with-cron-runtime (:submits t :job (job "30m" "x" :name "fails"))
    (nodecode-cron::tick (+ +cron-now+ 1800))
    (cron-publish "turn.failed" "cron-fails" :payload (nlk:json-object "detail" "provider said no"))
    (nodecode-cron::tick (+ +cron-now+ 1801))
    (is (equal "failed" (getf (nodecode-cron::job-last job) :status)))
    (is (equal "provider said no" (getf (nodecode-cron::job-last job) :line)))
    (is (equal "cron fails failed: provider said no" (cron-board-text "fails")))
    (is (eq :error (third (cell-notice "cron:fails"))))
    ;; The next fire is cancelled by the operator: the cell never cancels one.
    (nodecode-cron::tick (+ +cron-now+ 3600))
    (cron-publish "turn.cancelled" "cron-fails" :payload (nlk:json-object "reason" "operator"))
    (nodecode-cron::tick (+ +cron-now+ 3601))
    (is (equal "cancelled" (getf (nodecode-cron::job-last job) :status)))
    (is (equal "cron fails: cancelled: operator" (cron-board-text "fails")))))

(defun cron-fold-texts (session)
  "What a turn in SESSION folds from the chain its head can see: each wire
message as its JSON text."
  (mapcar (lambda (message) (shasht:write-json message nil))
          (nle::messages-at-boundary
           (nle::history-turns-from-events (nle::collect-visible-session-events session)) 0)))

(deftest cron-cell-report-blocker-posts-a-fixed-category-for-an-active-fire ()
  (with-cron-runtime (:submits t :job (job "30m" "x" :name "blocked"))
    (nodecode-cron::tick (+ +cron-now+ 1800))
    (with-stubbed-fdefinitions
        ((nle:turn () (list :turn-id "t1" :session-id "cron-blocked"))
         (nodecode-cron::cron-fire-turn-p (turn-id) (declare (ignore turn-id)) t))
      (is (search "cron blocked reported a blocker: missing-input" (cron:report-blocker "missing-input")) "the verb answers what it recorded")
      (let ((notice (cell-notice "cron-blocker:blocked")))
        (is (equal "cron blocked reported a blocker: missing-input" (second notice)))
        (is (eq :warning (third notice)) "the blocker is a warning on the standing board"))
      (is (search "already reported a blocker" (refusal-text cron:cron-error (cron:report-blocker "tool-failure"))) "a second category from the same fire is refused"))
    (is (search "use missing-input" (refusal-text cron:cron-error (cron:report-blocker "free text from the model"))) "free text is refused"))
  ;; Outside a live fire, an interactive caller is refused too.
  (with-cron-runtime ()
    (with-stubbed-fdefinitions
        ((nle:turn () nil))
      (is (search "only for the active scheduled fire" (refusal-text cron:cron-error (cron:report-blocker "missing-input"))) "an interactive caller has no fire to report"))))

(deftest cron-cell-a-healthy-fire-clears-a-standing-blocker ()
  (with-cron-runtime (:submits t :job (job "30m" "x" :name "blocked"))
    (nodecode-cron::tick (+ +cron-now+ 1800))
    (with-stubbed-fdefinitions
        ((nle:turn () (list :turn-id "t1" :session-id "cron-blocked"))
         (nodecode-cron::cron-fire-turn-p (turn-id) (declare (ignore turn-id)) t))
      (cron:report-blocker "dependency-unavailable"))
    (is (cell-notice "cron-blocker:blocked") "the blocker stands while the fire is open")
    (cron-finish "cron-blocked" "all good")
    (nodecode-cron::tick (+ +cron-now+ 1801))
    (is (null (cell-notice "cron-blocker:blocked")) "a fire with no blocker clears last fire's")))

(deftest cron-cell-a-failed-fire-is-taken-back-before-the-next (with-cron-runtime (:store t))
  ;; A fire that failed left its prompt on the job's chain with no answer, and
  ;; the next fire's prompt joined it in one user message: a job failing every
  ;; minute sent every failed prompt again before its own. The submit here is
  ;; the kernel's admission as NLE:SUBMIT makes it, with no worker: the test
  ;; ends each turn itself and hands its frame to the observer.
  (let ((turns '()))
    (with-stubbed-fdefinitions ((nodecode-cron::submit-prompt (session prompt command-id job-id)
                                  (let ((admission (nlk:admit-active-turn-input
                                                    session command-id prompt
                                                    :invocation (nlk:default-invocation
                                                                 "turn.start" command-id
                                                                 :source "cron" :id job-id))))
                                    (push (nlk::active-input-admission-turn admission) turns)
                                    (values (nlk:active-input-admission-disposition admission)
                                            (nlk:active-input-admission-turn-id admission)))))
      (labels ((id (turn) (nlk:durable-turn-turn-id turn))
               (frame (type &optional payload)
                 (cell-publish "nodecode-cron" (cell-frame-op type :session "cron-board"
                                                                :turn (id (first turns))
                                                                :payload payload)))
               (answer (text)
                 (nlk:record-assistant-message
                  (first turns) (nlk:make-json-object "role" "assistant" "content" text))
                 (nlk:complete-turn (first turns) nil)
                 (frame "turn.assistant_message_completed"
                        (nlk:json-object "message" (nlk:json-object "role" "assistant" "content" text)))
                 (frame "turn.completed"))
               (refuse ()
                 (nlk:fail-turn (first turns) (make-condition 'simple-error
                                                              :format-control "the provider refused"))
                 (frame "turn.failed" (nlk:json-object "detail" "the provider refused")))
               (visible-p (turn) (gethash (id turn) (nlk:session-visible-turn-set "cron-board"))))
        (cron-add "every 1h" "Check the board" :name "board")
        (let ((due (+ +cron-now+ 3600)))
          (is (= 1 (nodecode-cron::tick due)) "fire 1")
          (answer "Board clear")
          (nodecode-cron::tick (+ due 30))
          (is (= 1 (nodecode-cron::tick (+ due 3600))) "fire 2")
          (refuse)
          (nodecode-cron::tick (+ due 3630))
          (is (equal "failed" (getf (nodecode-cron::job-last (nodecode-cron::find-job "board")) :status)))
          ;; A fire the cell before this one left failed on top of it: the
          ;; tip of a session that has been failing a while.
          (nodecode-cron::submit-prompt "cron-board" "[cron \"board\", backlog fire] Check the board"
                                        "cron:board:backlog" "board")
          (refuse)
          (destructuring-bind (backlog fire-2 fire-1) turns
            (is (= 1 (nodecode-cron::tick (+ due 7200))) "fire 3")
            (let ((fire-3 (first turns))
                  (fold (cron-fold-texts "cron-board")))
              (is (visible-p fire-1) "the fire that answered stays on the chain")
              (is (not (visible-p fire-2)) "the failed fire is off it")
              (is (not (visible-p backlog)) "and so is every failed fire at its tip")
              (let ((parent (gethash (id fire-3) (nlk:session-composed-parents "cron-board")))
                    (moved (nlk:events :session-id "cron-board" :kind nlk::+kind-head-moved+
                                       :order :newest :as :payload)))
                (is (equal (id fire-1) parent) "fire 3 follows the fire that answered")
                (is (some (lambda (text) (search "fire 3," text)) fold) "fire 3's request carries its prompt")
                (is (some (lambda (text) (search "Board clear" text)) fold) "and the answer before it")
                (is (notany (lambda (text) (or (search "fire 2," text) (search "backlog fire" text))) fold) "and no failed fire's prompt")
                (is (nlk:events :turn-id (id fire-2) :kind nlk::+kind-input-committed+) "the failed fire stays in the log")
                (is (equal nlk:+head-move-reason-retract+ (nlk:json-value moved :string "reason")) "taken back as a retract, which offers no redo"))
              (answer "Board clear again")
              (nodecode-cron::tick (+ due 7230))
              ;; A turn the operator typed into the job's session is theirs:
              ;; it fails, and the next fire leaves it where it is.
              (push (nlk::active-input-admission-turn
                     (nlk:admit-active-turn-input "cron-board" "operator-1" "What changed?"))
                    turns)
              (refuse)
              (let ((operator (first turns)))
                (is (= 1 (nodecode-cron::tick (+ due 10800))) "fire 4")
                (is (visible-p operator) "the operator's failed turn stays")
                (is (visible-p fire-3))))))))))

(deftest cron-cell-lateness-within-grace-fires-and-beyond-it-misses ()
  (with-cron-runtime (:submits t :job (job "every 2h" "x" :name "late"))
    ;; Due at 12:00, seen at 12:30: inside the hour of grace.
    (is (= 1 (nodecode-cron::tick (cron-local 2026 9 4 12 30))) "fires")
    (is (= (cron-local 2026 9 4 14 0) (nodecode-cron::job-next-at job)))
    (cron-finish "cron-late")
    (nodecode-cron::tick (cron-local 2026 9 4 12 31))
    ;; Due at 14:00, seen at 17:10: three hours late, past the grace.
    (is (= 0 (nodecode-cron::tick (cron-local 2026 9 4 17 10))) "does not fire")
    (is (= 1 (length (cron-submits))) "still one submit")
    (is (equal "missed" (getf (nodecode-cron::job-last job) :status)))
    (is (= (cron-local 2026 9 4 18 0) (nodecode-cron::job-next-at job)))
    (is (search
         "cron late: missed its 2026-09-04 14:00 fire by 3h 10m; next 2026-09-04 18:00 (in 50m)"
         (cron-board-text "late")))))

(deftest cron-cell-a-fire-runs-under-its-job-timeout-as-its-budget ()
  ;; The job's limit is its fires' budget: past it a fire's calls are refused
  ;; and it answers with what it has, so a slow fire still reports and the
  ;; ticker cancels nothing.
  (with-cron-runtime (:submits t :job (job "30m" "x" :name "slow" :timeout-minutes 2))
    (is (= 120 (nodecode-cron::job-timeout job)))
    (is (equal '(:seconds 120) (nle::live-turn-budget (nle::open-live-turn "cron-slow" "t1"))))
    (is (null (nle::live-turn-budget (nle::open-live-turn "s-other" "t2"))))
    (nodecode-cron::tick (+ +cron-now+ 1800))
    (is (search "A fire has 2m: past it, tool calls are refused"
                (getf (first (cron-submits)) :prompt)))
    (nodecode-cron::tick (+ +cron-now+ 1800 600))
    (is (equal '("cron-slow") (mapcar #'nodecode-cron::fire-session nodecode-cron::*inflight*)))
    (cron-finish "cron-slow" "Done: 3 of 5 checked; the last 2 are left.")
    (nodecode-cron::tick (+ +cron-now+ 1800 601))
    (is (equal "ok" (getf (nodecode-cron::job-last job) :status)) "and it reports"))
  (with-cron-runtime (:timeout-minutes 5 :job (job "30m" "x" :name "plain"))
    (is (null (nodecode-cron::job-timeout job)) "the job names no limit")
    (is (equal '(:seconds 300) (nle::live-turn-budget (nle::open-live-turn "cron-plain" "t1")))))
  (is (null (nle::live-turn-budget (nle::open-live-turn "cron-slow" "t3")))))

(deftest cron-cell-a-duplicate-admission-is-recorded-not-retried ()
  (with-cron-runtime (:submits (:disposition :duplicate :turn-id nil) :job (job "30m" "x" :name "dup"))
    (is (= 0 (nodecode-cron::tick (+ +cron-now+ 1800))) "nothing started")
    (is (= 1 (length (cron-submits))) "the submit was made")
    (is (null nodecode-cron::*inflight*) "nothing in flight")
    (is (equal "duplicate" (getf (nodecode-cron::job-last job) :status)))
    (is (= (+ +cron-now+ 3600) (nodecode-cron::job-next-at job)))))

(deftest cron-cell-run-fires-now-beside-the-schedule ()
  (with-cron-runtime (:submits t :job (job "every day at 9am" "x" :name "manual"))
    (is (search "fired into session cron-manual (turn t1)" (cron:run "manual" "look at #42")))
    (let ((submit (first (cron-submits))))
      (is (search "Run context: look at #42" (getf submit :prompt)))
      (is (uiop:string-prefix-p "cron:manual:run:" (getf submit :command-id))))
    (is (= (cron-local 2026 9 5 9 0) (nodecode-cron::job-next-at job)))
    (is (= 1 (nodecode-cron::job-fires job)))))

(deftest cron-cell-pause-resume-edit-and-slash ()
  (with-cron-runtime (:submits t :job (job "30m" "x" :name "p"))
    (is (search "paused" (cron:pause "p")))
    (is (= 0 (nodecode-cron::tick (+ +cron-now+ 1800))) "a paused job does not fire")
    (is (search "resumed" (cron:resume "p")))
    (is (eq :active (nodecode-cron::job-state job)))
    (is (search "schedule: every 1h" (cron:edit "p" :schedule "every hour" :prompt "y")))
    (is (equal "y" (nodecode-cron::job-prompt job)))
    (is (signals-error cron:cron-error (cron:edit "p" :timeout-minutes -1)))
    (is (search "the jobs are p" (refusal-text cron:cron-error (cron:show "nope"))))
    (is (search (concatenate 'string "cron: 1 job" (string #\Newline) "- p — active, next")
                (cell-entry "nodecode-cron" "cron" "")))))

(deftest cron-cell-slash-summary-lists-every-job-and-state (with-cron-runtime (:store t))
  (cron-add "every day at 9am" "Summarize the inbox" :name "Inbox digest")
  (cron-add "30m" "Ping" :name "health")
  (cron:pause "health")
  (with-stubbed-fdefinitions ((get-universal-time () +cron-now+))
    (is (equal (concatenate 'string
                            "cron: 2 jobs" (string #\Newline)
                            "- inbox-digest — active, next 2026-09-05 09:00 (in 23h)"
                            (string #\Newline)
                            "- health — paused, never fired")
               (nodecode-cron::summary-text)))
    (dotimes (i 4)
      (cron-add "every 2h" "x" :name (format nil "j~d" i)))
    (is (search (concatenate 'string (string #\Newline) "+3 more in /cron")
                (nodecode-cron::summary-text)))))

(deftest cron-cell-slash-panel-lists-the-jobs-and-a-row-opens-its-record (with-cron-runtime (:store t))
  ;; Bare /cron answers the summary and the panel a shell opens over it: a row
  ;; per job in the summary's order, marked by how it stands, its Enter the
  ;; record and its Space a pause or a resume. The record ends in the rows that
  ;; run, resume or pause, and remove the job.
  (cron-add "every day at 9am"
            "Summarize the inbox: the five messages that matter most, who sent them, and what each asks of me"
            :name "Inbox digest")
  (cron-add "30m" "Ping" :name "health")
  (cron:pause "health")
  (multiple-value-bind (text panel) (nodecode-cron::run-slash "")
    (is (uiop:string-prefix-p "cron: 2 jobs" text) "the text is the summary")
    (let ((rows (butlast (getf panel :rows))))
      (is (equal "/cron jobs" (getf (getf (car (last (getf panel :rows))) :run) :enter)))
      (is (equal "Cron (2)" (getf panel :title)))
      (is (equal "1 active · 1 paused" (getf panel :context)))
      ;; the ids padded to one width, so the columns after them line up
      (is (equal '("inbox-digest" "health      ") (mapcar (lambda (row) (getf row :label)) rows)))
      (is (equal '("●" "‖") (mapcar (lambda (row) (getf row :mark)) rows)))
      (is (equal '(:enter "/cron show inbox-digest" :space "/cron pause inbox-digest")
                 (getf (first rows) :run)))
      (is (equal "/cron resume health" (getf (getf (second rows) :run) :space)) "a paused job's Space resumes it")))
  (multiple-value-bind (text record) (nodecode-cron::run-slash "show inbox-digest")
    (is (uiop:string-prefix-p "job inbox-digest" text) "the text is the whole record")
    (let ((rows (getf record :rows)))
      (is (equal "inbox-digest · Inbox digest" (getf record :context)))
      (is-present (prompt (member "prompt  " rows :key (lambda (row) (getf row :label)) :test #'equal)) "a prompt row"
        (is (equal "Summarize the inbox: the five messages that matter most, who sent them,"
                   (getf (first prompt) :detail)))
        ;; and its words wrap onto the rows under it
        (is (equal '("        " "and what each asks of me")
                   (list (getf (second prompt) :label) (getf (second prompt) :detail)))))
      (is (equal '("/cron run inbox-digest" "/cron pause inbox-digest" "/cron remove inbox-digest")
                 (loop for row in rows
                       for line = (getf (getf row :run) :enter)
                       when line collect line)))))
  ;; a paused job's record resumes it, and names no next fire it will not make
  (let ((record (format nil "~s" (nth-value 1 (nodecode-cron::run-slash "show health")))))
    (is (search "/cron resume health" record))
    (is (search "\"- (paused)\"" record)))
  (is (signals-error cron:cron-error (nodecode-cron::run-slash "show nope")))
  (multiple-value-bind (text panel) (nodecode-cron::run-slash "pause")
    (is (search "needs a job" text) "a verb short of its job answers the panel")
    (is (equal "Cron (2)" (getf panel :title))))
  (is (search "nope is not one of its choices" (nodecode-cron::run-slash "nope")))
  ;; Bare /wake answers the wake as it stands over its switch and a wake now.
  (multiple-value-bind (text panel) (nodecode-cron::wake-slash "")
    (is (equal text (nodecode-cron::wake :status)) "the text is the status")
    (is (equal '("/wake on" "/wake off" "/wake now")
               (mapcar (lambda (row) (getf (getf row :run) :enter)) (getf panel :rows))))
    (is (equal '("" "●" nil) (mapcar (lambda (row) (getf row :mark)) (getf panel :rows))))))

(deftest cron-cell-a-job-session-cannot-schedule (with-cron-runtime (:submits t))
  (cron-add "30m" "x" :name "loop")
  (let ((nlk:*scribe-session-id* "cron-loop"))
    (is (signals-error cron:cron-error (cron:run "loop")) "run is refused")
    (is (signals-error cron:cron-error (cron:resume "loop")) "resume is refused")
    (is (search "cannot add" (refusal-text cron:cron-error (cron:add "30m" "z"))))
    (is (search "loop" (cron:jobs)) "reading is allowed"))
  (let ((nlk:*scribe-session-id* "s-operator"))
    (is (equal "s-operator" (nodecode-cron::job-origin (cron-add "30m" "fine" :name "other"))))))

(defun cron-fail-fire (session at &optional (detail "the provider refused to answer (finish reason refusal)"))
  "Tick AT, fail the fire it started in SESSION with DETAIL, and settle it."
  (nodecode-cron::tick at)
  (cron-publish "turn.failed" session :payload (nlk:json-object "detail" detail))
  (nodecode-cron::tick (+ at 5)))

(deftest cron-cell-a-job-whose-fires-keep-failing-pauses-and-tells-its-origin-once ()
  ;; A prompt the provider refused is refused again when it is sent again
  ;; unchanged: the third failed fire in a row pauses the job, the board says
  ;; why, and the session that scheduled it is told once.
  (with-cron-runtime (:store t :submits t)
    (nlk:create-session :id "s-origin")
    (let ((job (cron-add "30m" "Watch the board" :name "fails" :origin "s-origin"))
          (refusal "the provider refused to answer (finish reason refusal)"))
      (cron-fail-fire "cron-fails" (+ +cron-now+ 1800))
      (cron-fail-fire "cron-fails" (+ +cron-now+ 3600))
      (is (eq :active (nodecode-cron::job-state job)) "two failures in a row: it still fires")
      (is (= 2 (nodecode-cron::job-failures job)))
      (is (equal (format nil "cron fails failed: ~a" refusal) (cron-board-text "fails")))
      (is (null (cron-submits-to "s-origin")) "and the origin is not told yet")
      (is (search ", 2 failed in a row" (cron:show "fails")))
      (cron-fail-fire "cron-fails" (+ +cron-now+ 5400))
      (is (eq :paused (nodecode-cron::job-state job)) "the third pauses it")
      (is (equal "failed" (getf (nodecode-cron::job-last job) :status)))
      (is (equal (format nil "cron fails paused after 3 failed fires in a row: ~a; ~
                              (cron:resume \"fails\") runs it again" refusal)
                 (cron-board-text "fails")))
      (is (eq :error (third (cell-notice "cron:fails"))))
      (let ((requests (cron-submits-to "s-origin")))
        (is (= 1 (length requests)) "the origin is told once")
        (is-present (first requests) "the pause reached the origin as its next request"
          (is (equal "fails" (getf (first requests) :job-id)))
          (is (equal (format nil "cron:fails:report:~d" (nodecode-cron::unix-from-universal
                                                        (+ +cron-now+ 5405)))
                     (getf (first requests) :command-id)))
          (is (equal (format nil "[cron \"fails\" paused 2026-09-04 11:30 after 3 failed fires in a row, ~
                                  schedule every 30m; its session is cron-fails]: The last one ~
                                  failed: ~a. The job fires no more until (cron:resume \"fails\"); ~
                                  (cron:edit \"fails\" :prompt \"...\") changes what it sends, ~
                                  (cron:remove \"fails\") drops it, and (cron:runs \"fails\") lists ~
                                  the failed fires." refusal)
                     (getf (first requests) :prompt)))))
      (is (null (nodecode-cron::job-report job)) "sent in the settling tick")
      ;; Paused, it fires no more and says nothing more.
      (is (= 0 (nodecode-cron::tick (+ +cron-now+ 7200))))
      (is (= 0 (nodecode-cron::tick (+ +cron-now+ 36000))))
      (is (= 3 (length (cron-submits-to "cron-fails"))) "no fire after the pause")
      (is (= 1 (length (cron-submits-to "s-origin"))) "and no second word to the origin")
      ;; The run of failures rides the registry row.
      (setf nodecode-cron::*jobs* '())
      (nodecode-cron::load-jobs)
      (let ((back (nodecode-cron::find-job "fails")))
        (is-present back "the job came back"
          (is (= 3 (nodecode-cron::job-failures back)))
          (is (eq :paused (nodecode-cron::job-state back)))))
      ;; Resumed, it fires again on a fresh count.
      (with-stubbed-fdefinitions ((get-universal-time () (+ +cron-now+ 36000)))
        (cron:resume "fails"))
      (let ((back (nodecode-cron::find-job "fails")))
        (is (eq :active (nodecode-cron::job-state back)))
        (is (= 0 (nodecode-cron::job-failures back)) "a resumed job starts a fresh count")
        (cron-fail-fire "cron-fails" (+ +cron-now+ 37800))
        (is (eq :active (nodecode-cron::job-state back)) "one failure after the resume does not pause it")
        (is (= 4 (length (cron-submits-to "cron-fails"))))))))

(deftest cron-cell-a-fire-that-answers-ends-a-run-of-failures ()
  (with-cron-runtime (:submits t :job (job "30m" "x" :name "flaky"))
    (cron-fail-fire "cron-flaky" (+ +cron-now+ 1800))
    (cron-fail-fire "cron-flaky" (+ +cron-now+ 3600))
    (nodecode-cron::tick (+ +cron-now+ 5400))
    (cron-finish "cron-flaky" "SILENT")
    (nodecode-cron::tick (+ +cron-now+ 5405))
    (is (= 0 (nodecode-cron::job-failures job)) "a silent fire ends the run")
    (cron-fail-fire "cron-flaky" (+ +cron-now+ 7200))
    (cron-fail-fire "cron-flaky" (+ +cron-now+ 9000))
    (is (eq :active (nodecode-cron::job-state job)) "two failures since the good fire: it still fires")
    (nodecode-cron::tick (+ +cron-now+ 10800))
    (cron-finish "cron-flaky" "Back to normal.")
    (nodecode-cron::tick (+ +cron-now+ 10805))
    (is (= 0 (nodecode-cron::job-failures job)) "so does one that answers")
    (is (eq :active (nodecode-cron::job-state job)))))

(deftest cron-cell-pause-after-failures-zero-never-pauses ()
  (with-cron-runtime (:config ("pause_after_failures" 0) :submits t
                      :job (job "30m" "x" :name "stubborn"))
    (dotimes (k 5)
      (cron-fail-fire "cron-stubborn" (+ +cron-now+ (* (1+ k) 1800))))
    (is (eq :active (nodecode-cron::job-state job)))
    (is (= 5 (nodecode-cron::job-failures job)))
    (is (= 5 (length (cron-submits-to "cron-stubborn"))))))

(deftest cron-cell-the-wake-is-never-paused-for-failures ()
  ;; The wake backs off by itself after a failed wake (WAKE-SETTLED).
  (with-cron-runtime (:submits t :job (job "30m" "x" :name "woken"))
    (setf (nodecode-cron::job-wake job) (list :min 900 :max 14400 :gap 900))
    (setf (nodecode-cron::job-failures job) 5)
    (is (null (nodecode-cron::pause-on-failures-p job)))
    (setf (nodecode-cron::job-wake job) nil)
    (is (nodecode-cron::pause-on-failures-p job) "the same run pauses an ordinary job")))

;;; --- the report -------------------------------------------------------------------------------

(deftest cron-cell-answer-is-sent-to-the-origin-as-its-next-request ()
  (with-cron-runtime (:store t :submits t)
    (nlk:create-session :id "s-origin")
    (let ((job (cron-add "every 2h" "Summarize the inbox" :name "inbox" :origin "s-origin"))
          (due (cron-local 2026 9 4 12 0)))
      (is (equal "s-origin" (nodecode-cron::job-origin job)))
      (nodecode-cron::tick due)
      (is (= 1 (length (cron-submits))) "the fire is the only submit so far")
      (cron-finish "cron-inbox" (format nil "Three new threads.~%- a~%- b"))
      (nodecode-cron::tick (+ due 5))
      (is (null (nodecode-cron::job-report job)) "sent in the settling tick")
      (let ((request (first (cron-submits-to "s-origin"))))
        (is-present request "the report reached the ingress as a request into the origin"
          (is (equal "inbox" (getf request :job-id)))
          (is (equal (format nil "cron:inbox:report:~d"
                             (nodecode-cron::unix-from-universal (+ due 5)))
                     (getf request :command-id)))
          (is (equal (format nil "[cron \"inbox\" fired 2026-09-04 12:00, schedule every 2h; ~
                                      its session is cron-inbox]: Three new threads.~%- a~%- b")
                     (getf request :prompt)))))
      (is (= 1 (length (cron-submits-to "s-origin"))) "sent once")
      (is (equal "cron inbox: Three new threads." (cron-board-text "inbox")))
      ;; The next fire settles while the origin runs a turn: the ingress
      ;; queues the request behind it, and that too is delivered.
      (nodecode-cron::tick (+ due 7200))
      (cron-finish "cron-inbox" "Nothing new.")
      (with-captured-submits (:disposition :queued)
        (nodecode-cron::tick (+ due 7205))
        (is (null (nodecode-cron::job-report job)) "a queued request counts as sent")
        (is (search "its session is cron-inbox]: Nothing new."
                    (getf (first (cron-submits-to "s-origin")) :prompt))))
      ;; A room's kit steers the request into the lane that holds the
      ;; origin's thread now (the channel kit's WAKE-ADVICE): delivered too.
      (nodecode-cron::tick (+ due 14400))
      (cron-finish "cron-inbox" "One new thread.")
      (with-captured-submits (:disposition :steered)
        (nodecode-cron::tick (+ due 14405))
        (is (null (nodecode-cron::job-report job)) "a steered request counts as sent")
        (is (= 1 (length (cron-submits-to "s-origin"))) "and is not sent again")
        (nodecode-cron::tick (+ due 14410))
        (is (= 1 (length (cron-submits-to "s-origin"))) "on the next tick either")))))

(deftest cron-cell-a-report-the-ingress-refuses-waits-on-the-row ()
  (with-cron-runtime (:store t :submits t)
    (nlk:create-session :id "s-origin")
    (let ((job (cron-add "30m" "x" :name "late" :origin "s-origin")))
      (nodecode-cron::tick (+ +cron-now+ 1800))
      (cron-finish "cron-late" "Nothing new.")
      (setf *cron-refuse-session* "s-origin")
      (nodecode-cron::tick (+ +cron-now+ 1805))
      (is (nodecode-cron::job-report job) "refused: the report waits")
      (is (null (cron-submits-to "s-origin")) "nothing reached the origin")
      (is (search "report: waiting to be sent to s-origin" (cron:show "late")))
      (is (<= (nodecode-cron::seconds-until-wake (+ +cron-now+ 1805)) 60))
      ;; The registry row carries the waiting report across a restart.
      (setf nodecode-cron::*jobs* '())
      (nodecode-cron::load-jobs)
      (let ((back (nodecode-cron::find-job "late")))
        (is-present back "the job came back"
          (is (equal "Nothing new." (getf (nodecode-cron::job-report back) :answer)))))
      (setf *cron-refuse-session* nil)
      (nodecode-cron::tick (+ +cron-now+ 1900))
      (is (null (nodecode-cron::job-report (nodecode-cron::find-job "late"))) "sent")
      (let ((request (first (cron-submits-to "s-origin"))))
        (is-present request "the request reached the origin"
          (is (search "[cron \"late\" fired 2026-09-04 10:30" (getf request :prompt)))
          (is (search "cron-late]: Nothing new." (getf request :prompt))))))))

(deftest cron-cell-report-for-a-gone-origin-is-dropped-and-said ()
  (with-cron-runtime (:store t :submits t)
    (let ((job (cron-add "30m" "x" :name "orphan" :origin "s-gone")))
      (nodecode-cron::tick (+ +cron-now+ 1800))
      (cron-finish "cron-orphan" "hello?")
      (nodecode-cron::tick (+ +cron-now+ 1805))
      (is (null (nodecode-cron::job-report job)) "dropped")
      (is (null (cron-submits-to "s-gone")) "nothing sent")
      (is (search "session s-gone that scheduled it is gone" (cron-board-text "orphan")))
      (is (equal "ok" (getf (nodecode-cron::job-last job) :status))))))

(deftest cron-cell-silent-answer-sends-nothing-to-the-origin ()
  (with-cron-runtime (:store t :submits t)
    (nlk:create-session :id "s-quiet")
    (let ((job (cron-add "30m" "x" :name "quiet" :origin "s-quiet")))
      (nodecode-cron::tick (+ +cron-now+ 1800))
      (cron-finish "cron-quiet" "SILENT")
      (nodecode-cron::tick (+ +cron-now+ 1805))
      (is (null (nodecode-cron::job-report job)))
      (is (null (cron-submits-to "s-quiet")) "nothing sent"))))

;;; --- the page's route -------------------------------------------------------------------

(deftest cron-cell-the-page-reads-and-moves-jobs-through-its-route (with-temp-gateway (port))
  (with-cron-runtime (:submits t :job (job "every day at 9am" "x" :name "page"))
    (is-route (port :get "/api/cron/jobs" :token nil) 401 "the operator's route")
    (with-gateway-http (port :get "/api/cron/jobs")
      (is-present (row (first (coerce (nlk:json-value body :array "jobs") 'list))) "the job"
        (is (equal "page" (nlk:json-value row :string "id")))
        (is (equal "every day at 9am" (nlk:json-value row :string "schedule" "display")))))
    (with-gateway-http (port :post "/api/cron/jobs?op=pause&id=page")
      (is (search "job page paused" (nlk:json-value body :string "text")) "the verb's own answer")
      (is (equal "paused" (nlk:json-value (aref (nlk:json-value body :array "jobs") 0) :string "state"))))
    (with-gateway-http (port :post "/api/cron/jobs?op=add&schedule=every%202h&prompt=Look%20around&name=second")
      (is (search "job second added" (nlk:json-value body :string "text")))
      (is (= 2 (length (nlk:json-value body :array "jobs")))))
    (with-gateway-http (port :post "/api/cron/jobs?op=remove&id=nope")
      (is (search "no job \"nope\"" (nlk:json-value body :string "error" "message")) "a refusal in the verb's words"))
    (with-gateway-http (port :post "/api/cron/jobs?op=remove&id=second")
      (is (= 1 (length (nlk:json-value body :array "jobs"))) "gone")))
  (is-route (port :get "/api/cron/jobs") 404 "stopped: the route is gone"))
