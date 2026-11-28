;;;; jobs.lisp --- the job record, the registry document, and its row in the store.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A job IS a durable session: `cron-<id>', made when the job is added, the
;;;; place every fire lands. Its transcript is the run ledger -- (cron:runs)
;;;; is a query over the session's terminal turn facts, and a follow-up is
;;;; the operator resuming that session -- so there is no executions table,
;;;; no output directory, no notepad: what hermes keeps beside the job, the
;;;; organism keeps as the job's own history, with RECALL-LOG reaching it
;;;; from any session.
;;;;
;;;; What a session cannot hold is the schedule and its cursor, and those
;;;; live in session-state rows on a session id no session.created fact names
;;;; (the KV keys on (session, key) and requires no session, so the rows never
;;;; show in the picker): each job's definition and its running state in rows
;;;; of their own, and the jobs row, every job whole, for the cells that read
;;;; it (see "the store rows" below). One owner per store, so the in-image
;;;; list is the working copy and the rows that changed are written after
;;;; every mutation, under *LOCK*. Times are stored as unix seconds and
;;;; handled as universal time.

(in-package #:nodecode-cron)

(nlk:define-record (job (:copier nil))
  "One scheduled prompt."
  ;; STATE is :ACTIVE, :PAUSED or :DONE (a one-shot that fired, or an ISO time
  ;; that passed). NEXT-AT is the due instant the ticker sleeps toward, NIL
  ;; when there is none. LAST is the newest outcome as a plist (:at :status
  ;; :line :turn-id). TIMEOUT is seconds, NIL for the section's default.
  ;; ORIGIN is the session that added the job. FAILURES is the run of failed
  ;; fires since the last one that answered: at the section's
  ;; pause_after_failures the job pauses itself (SETTLE-FIRE).
  (id "" :type string)
  (name "" :type string)
  (schedule nil :type (or null schedule))
  (prompt "" :type string)
  (cwd nil :type (or null string))
  (session "" :type string)
  (state :active :type keyword)
  (next-at nil :type (or null integer))
  (fires 0 :type integer)
  (last nil :type cl:list)
  (failures 0 :type integer)
  (created-at 0 :type integer)
  (origin nil :type (or null string))
  (timeout nil :type (or null integer))
  ;; A shell command run before each scheduled fire (CHECK-DUE, ticker.lisp):
  ;; exit 0 lets the fire go with the command's output as run context, exit 1
  ;; lets the due instant pass with no turn, anything else is a failed check.
  ;; NIL fires every time.
  (check nil :type (or null string))
  ;; A settled answer waiting to be sent to ORIGIN as its next request:
  ;; (:input :answer :at). Kept on the row until the ingress admits it,
  ;; so a restart in between loses nothing.
  (report nil :type cl:list)
  ;; NIL for an ordinary job; the wake job's own clock and gates as a plist
  ;; (wake.lisp): :MIN :MAX :GAP seconds, :ALLOWANCE dollars a day or NIL,
  ;; :CALLS, :CURSOR, :FIRED-AT, :ASKED, :WHY, :CAUSE, :WAKES, :SAID,
  ;; :SAID-AT, :OFF-BY, :OFF-AT.
  (wake nil :type cl:list))

;;; No session.created fact names it, so it never appears in the picker.
(defparameter +registry-session+ "cron"
  "The session id the registry row lives on.")

(defparameter +registry-key+ "jobs")

(defvar *jobs* '()
  "Every job, newest first. Guarded by *LOCK*.")

;;; --- ids --------------------------------------------------------------------

(defun slug (text)
  "TEXT as an id: lowercase, runs of anything but letters and digits as one
dash, trimmed, at most 32 characters; \"job\" when nothing survives."
  (let* ((trimmed (string-trim "-" (ppcre:regex-replace-all "[^a-z0-9]+" (string-downcase text) "-")))
         (cut (string-trim "-" (subseq trimmed 0 (min (length trimmed) 32)))))
    (if (plusp (length cut)) cut "job")))

(defun find-job (id)
  (find id *jobs* :key #'job-id :test #'string=))

(defun require-job (id)
  "The job named ID, or a refusal listing the ids there are."
  (unless (stringp id)
    (fail "a job is named by its id string; ~a" (ids-text)))
  (or (find-job id)
      (fail "no job ~s; ~a" id (ids-text))))

(defun ids-text ()
  (if *jobs*
      (format nil "the jobs are ~{~a~^, ~}" (mapcar #'job-id *jobs*))
      "there are no jobs yet"))

;;; --- JSON -------------------------------------------------------------------

(defun job-json (job)
  (nlk:json-object
   "id" job.id
   "name" job.name
   "schedule" (let* ((schedule job.schedule) (kind schedule.kind) (at schedule.at))
                (nlk:json-object "kind" (string-downcase (symbol-name kind))
                                 :when (eq kind :interval) "seconds" schedule.seconds
                                 :when (eq kind :cron) "expr" schedule.expr
                                 :when (eq kind :once) "at" (unix-from-universal at)
                                 "display" schedule.display))
   "prompt" job.prompt
   :opt "cwd" job.cwd
   "session" job.session
   "state" (string-downcase (symbol-name job.state))
   :opt "next_at" (and job.next-at (unix-from-universal job.next-at))
   "fires" job.fires
   :opt "last" (let ((last job.last))
                 (and last
                      (nlk:json-object "at" (unix-from-universal (getf last :at))
                                       "status" (getf last :status)
                                       :opt "line" (getf last :line)
                                       :opt "turn_id" (getf last :turn-id))))
   :when (plusp job.failures) "failures" job.failures
   "created_at" (unix-from-universal job.created-at)
   :opt "origin" job.origin
   :opt "timeout" job.timeout
   :opt "check" job.check
   :opt "report" (let ((report job.report))
                   (and report
                        (nlk:json-object "input" (getf report :input)
                                         "answer" (getf report :answer)
                                         "at" (unix-from-universal (getf report :at)))))
   :opt "wake" (wake-json job.wake)))

;;; The wake plist as JSON and back: instants as unix seconds, the cause as
;;; a word, every absent key absent.
(defparameter +wake-integer-keys+ '((:min "min") (:max "max") (:gap "gap") (:calls "calls")
                                    (:asked "asked") (:wakes "wakes")))
(defparameter +wake-instant-keys+ '((:cursor "cursor") (:fired-at "fired_at") (:said-at "said_at")
                                    (:off-at "off_at")))
(defparameter +wake-string-keys+ '((:why "why") (:said "said") (:off-by "off_by")))

(defun wake-json (wake)
  (when wake
    (let ((table (nlk:json-object)))
      (loop for (key name) in +wake-integer-keys+
            for value = (getf wake key)
            when value do (setf (gethash name table) value))
      (loop for (key name) in +wake-instant-keys+
            for value = (getf wake key)
            when value do (setf (gethash name table) (unix-from-universal value)))
      (loop for (key name) in +wake-string-keys+
            for value = (getf wake key)
            when value do (setf (gethash name table) value))
      (nlk:when-let (allowance (getf wake :allowance))
        (setf (gethash "allowance" table) allowance))
      (nlk:when-let (cause (getf wake :cause))
        (setf (gethash "cause" table) (string-downcase (symbol-name cause))))
      table)))

(defun wake-from-json (object)
  (when object
    (append
     (loop for (key name) in +wake-integer-keys+
           for value = (nlk:json-value object :integer name)
           when value append (cl:list key value))
     (loop for (key name) in +wake-instant-keys+
           for value = (nlk:json-value object :integer name)
           when value append (cl:list key (universal-from-unix value)))
     (loop for (key name) in +wake-string-keys+
           for value = (nlk:json-value object :string name)
           when value append (cl:list key value))
     (nlk:when-let (allowance (nlk:json-value object :number "allowance"))
       (cl:list :allowance allowance))
     (nlk:when-let (cause (nlk:json-value object :string "cause"))
       (cl:list :cause (cond ((equal cause "asked") :asked)
                          ((equal cause "now") :now)
                          (t :timer)))))))

(defun job-from-json (object &aux (state (nlk:json-value object :string "state")))
  (make-job
   :id (nlk:json-value object :string "id")
   :name (or (nlk:json-value object :string "name") "")
   :schedule (let* ((schedule (nlk:json-value object :object "schedule"))
                    (kind (nlk:json-value schedule :string "kind"))
                    (display (or (nlk:json-value schedule :string "display") "")))
               (cond ((equal kind "interval")
                      (make-schedule :kind :interval
                                     :seconds (nlk:json-value schedule :integer "seconds")
                                     :display display))
                     ((equal kind "cron")
                      (cron-schedule (nlk:json-value schedule :string "expr") display))
                     ((equal kind "once")
                      (once-schedule (universal-from-unix (nlk:json-value schedule :integer "at"))
                                     display))
                     (t (error "cron registry: unknown schedule kind ~s" kind))))
   :prompt (or (nlk:json-value object :string "prompt") "")
   :cwd (nlk:json-value object :string "cwd")
   :session (nlk:json-value object :string "session")
   :state (cond ((equal state "paused") :paused)
                ((equal state "done") :done)
                (t :active))
   :next-at (nlk:when-let (at (nlk:json-value object :integer "next_at")) (universal-from-unix at))
   :fires (or (nlk:json-value object :integer "fires") 0)
   :last (let ((last (nlk:json-value object :object "last")))
           (and last
                (cl:list :at (universal-from-unix (nlk:json-value last :integer "at"))
                      :status (nlk:json-value last :string "status")
                      :line (nlk:json-value last :string "line")
                      :turn-id (nlk:json-value last :string "turn_id"))))
   :failures (or (nlk:json-value object :integer "failures") 0)
   :created-at (universal-from-unix (or (nlk:json-value object :integer "created_at") 0))
   :origin (nlk:json-value object :string "origin")
   :timeout (nlk:json-value object :integer "timeout")
   :check (nlk:json-value object :string "check")
   :report (let* ((report (nlk:json-value object :object "report"))
                  (input (nlk:json-value report :string "input"))
                  (answer (nlk:json-value report :string "answer"))
                  (at (nlk:json-value report :integer "at")))
             (and input answer at
                  (cl:list :input input :answer answer :at (universal-from-unix at))))
   :wake (wake-from-json (nlk:json-value object :object "wake"))))

;;; --- the store row -------------------------------------------------------------

;;; A tick moves one job's next_at, last or report; writing every job's
;;; prompt again for it made the old single jobs row most of a store's
;;; growth. So each job has two rows of its own: job:<id>, its definition
;;; (+DEFINITION-FIELDS+, what an add or an edit wrote), and run:<id>, its
;;; running state (+RUN-FIELDS+, what a tick moves), and job-ids lists the
;;; ids oldest first. A row is written only when its text changed, so a
;;; tick writes the few hundred bytes of the job it moved. The jobs row
;;; stays what it always was, every job whole and oldest first, for the cells
;;; that read it and for a build of this cell from before the rows, with
;;; "version" 2 beside "jobs": it is written at once when a job comes, goes,
;;; or changes its definition or state, and otherwise at most every
;;; +SNAPSHOT-SECONDS+ while running fields moved (and when the cell stops).
;;; A jobs row without that version was written by an older build: a store
;;; never split, or one a downgrade wrote to since. LOAD-JOBS then reads it
;;; whole, as the truth, and writes the rows from it. Every row here is
;;; working state, so where the kernel can skip the history row
;;; (SESSION-STATE-PUT's :HISTORY) it does.

(defparameter +registry-version+ 2
  "The jobs row's version once every job also has rows of its own.")

(defparameter +ids-key+ "job-ids"
  "The row listing the ids, oldest first.")

(defparameter +definition-fields+
  '("id" "name" "schedule" "prompt" "cwd" "session" "created_at" "origin" "timeout" "check")
  "The JOB-JSON fields job:<id> holds.")

(defparameter +run-fields+
  '("id" "state" "next_at" "fires" "last" "failures" "report" "wake")
  "The JOB-JSON fields run:<id> holds.")

(defparameter +snapshot-seconds+ 600
  "How long the jobs row's running fields may lag the run rows.")

(defparameter +snapshot-limit+ (* 250 1024)
  "The longest jobs row written whole: the store refuses a value over 256 KiB.")

(defparameter +snapshot-prompt-cut+ 400
  "A prompt's length in a jobs row too long to hold every prompt whole.")

(defparameter +most-jobs+ 250
  "The most jobs the registry holds: two rows each, under the store's 512
  keys a session's state may hold.")

(defvar *row-texts* (make-hash-table :test 'equal)
  "Each registry row's text as this image last read or wrote it, by key.")

(defvar *definitions* (make-hash-table :test 'equal)
  "Id -> (SHAPE . TEXT): a job's definition row text and the JOB-SHAPE it was
  encoded from, so an unchanged definition is never encoded again.")

(defvar *stored-ids* '()
  "The ids whose rows the store may hold.")

(defvar *snapshot-shape* nil
  "Each job's JOB-SHAPE and state, oldest first, as the jobs row last written
  holds them; NIL before one is written by this image.")

(defvar *snapshot-at* 0
  "When the jobs row was last written or read, universal time.")

(defvar *snapshot-stale* nil
  "Whether a run row changed since the jobs row was written.")

(defun job-key (id) (format nil "job:~a" id))

(defun run-key (id) (format nil "run:~a" id))

(defun takes-history-p (function)
  "Whether FUNCTION, a kernel state writer, takes :HISTORY: a kernel that
  does skips the history row for working state."
  ;; A kernel from before :HISTORY refuses the keyword, so it is passed only
  ;; where the lambda list names it.
  (let ((lambda-list (ignore-errors (sb-kernel:%fun-lambda-list function))))
    (and (listp lambda-list)
         (loop for parameter in (rest (member '&key lambda-list))
               until (member parameter lambda-list-keywords)
               thereis (let ((name (if (consp parameter) (first parameter) parameter)))
                         (string= "HISTORY" (if (consp name) (first name) name)))))))

(defun state-put (key text)
  "Write the registry row KEY as TEXT, without a history row where the
  kernel can skip one."
  (apply #'nlk:session-state-put +registry-session+ key text
         (and (takes-history-p #'nlk:session-state-put) '(:history nil))))

(defun state-delete (key)
  "Delete the registry row KEY, without a history row where the kernel can
  skip one."
  (apply #'nlk:session-state-delete +registry-session+ key
         (and (takes-history-p #'nlk:session-state-delete) '(:history nil))))

(defun read-row (key)
  "Registry row KEY's text, remembered as what the store holds; NIL when absent."
  (let ((text (nlk:session-state-get +registry-session+ key)))
    (when text
      (setf (gethash key *row-texts*) text))
    text))

(defun read-object (key)
  "Registry row KEY as a JSON object, NIL when absent or unreadable."
  (let ((text (read-row key)))
    (and text
         (handler-case (let ((object (nlk:decode-json text)))
                         (and (hash-table-p object) object))
           (error (condition)
             (warn "cron registry: row ~a is unreadable: ~a" key condition)
             nil)))))

(defun write-row (key text)
  "Write registry row KEY as TEXT unless it already reads TEXT: :WRITTEN,
  :SAME, or NIL when the store refused it."
  (cond ((equal text (gethash key *row-texts*)) :same)
        ((handler-case (progn (state-put key text) t)
           (error (condition)
             (warn "cron registry: row ~a not written: ~a" key condition)
             nil))
         (setf (gethash key *row-texts*) text)
         :written)
        (t
         ;; Left behind, the row would read as newer than the jobs row the
         ;; refusal makes owed; without it, LOAD-JOBS reads that one.
         (remhash key *row-texts*)
         (ignore-errors (state-delete key))
         nil)))

(defun delete-row (key)
  (when (handler-case (progn (state-delete key) t)
          (error (condition)
            (warn "cron registry: row ~a not deleted: ~a" key condition)
            nil))
    (remhash key *row-texts*)
    t))

(defun json-fields (object fields)
  "A JSON object of the FIELDS OBJECT has."
  (let ((subset (nlk:json-object)))
    (dolist (field fields subset)
      (multiple-value-bind (value present) (gethash field object)
        (when present
          (setf (gethash field subset) value))))))

(defun job-shape (job &aux (schedule job.schedule))
  "Every value JOB's definition row holds, as a list EQUAL compares."
  (cl:list job.id job.name job.prompt job.cwd job.session job.created-at job.origin
           job.timeout job.check
           schedule.kind schedule.seconds schedule.expr schedule.at schedule.display))

(defun definition-text (job &aux (shape (job-shape job)) (known (gethash job.id *definitions*)))
  "JOB's definition row text, encoded again only when the definition changed."
  (if (equal shape (car known))
      (cdr known)
      (let ((text (nlk:encode-json-object (json-fields (job-json job) +definition-fields+))))
        (setf (gethash job.id *definitions*) (cons shape text))
        text)))

(defun run-text (job)
  "JOB's run row text."
  (nlk:encode-json-object (json-fields (job-json job) +run-fields+)))

(defun index-text (ids)
  "The job-ids row text listing IDS."
  (nlk:encode-json-object (nlk:json-object "ids" (coerce ids 'vector))))

(defun snapshot-text (jobs)
  "The jobs row for JOBS, oldest first: every job whole, its prompt cut to
  +SNAPSHOT-PROMPT-CUT+ only when the whole would not fit; NIL when even
  that does not."
  (flet ((text (cut)
           (nlk:encode-json-object
            (nlk:json-object
             "version" +registry-version+
             :when cut "prompts_cut" t
             "jobs" (coerce (mapcar (lambda (job &aux (object (job-json job)))
                                      (when (and cut (> (length job.prompt) +snapshot-prompt-cut+))
                                        (setf (gethash "prompt" object)
                                              (subseq job.prompt 0 +snapshot-prompt-cut+)))
                                      object)
                                    jobs)
                            'vector)))))
    (let ((whole (text nil)))
      (if (<= (length whole) +snapshot-limit+)
          whole
          (let ((cut (text t)))
            (if (<= (length cut) +snapshot-limit+)
                cut
                (progn (warn "cron registry: the jobs row would hold ~d characters; not written"
                             (length cut))
                       nil)))))))

(defun snapshot-due-p (&optional (now (get-universal-time)))
  "Whether the jobs row's running fields have lagged long enough to be written."
  (and *snapshot-stale* (>= (abs (- now *snapshot-at*)) +snapshot-seconds+)))

(defun snapshot-due-at ()
  "When the lagging jobs row is owed, universal time; NIL when it is not."
  (and *snapshot-stale* (+ *snapshot-at* +snapshot-seconds+)))

(defun forget-rows ()
  "Drop what this image knows of the store's rows: before a load, and at stop."
  (clrhash *row-texts*)
  (clrhash *definitions*)
  (setf *stored-ids* '()
        *snapshot-shape* nil
        *snapshot-at* (get-universal-time)
        *snapshot-stale* nil))

(defun row-ids (text)
  "The ids a job-ids row TEXT lists, oldest first; NIL when unreadable."
  (handler-case (let ((ids (nlk:json-array (nlk:decode-json text) "ids")))
                  (and ids (cl:remove-if-not #'stringp (coerce ids 'cl:list))))
    (error () nil)))

(defun job-object (definition run)
  "A JOB-JSON object of DEFINITION's definition fields and RUN's running ones."
  (let ((object (json-fields definition +definition-fields+)))
    (when run
      (maphash (lambda (field value)
                 (when (member field +run-fields+ :test #'string=)
                   (setf (gethash field object) value)))
               run))
    object))

(defun read-jobs (document)
  "The jobs the rows hold, newest first; DOCUMENT, the jobs row, stands in for
  a row that is missing."
  (let* ((entries (or (and document (nlk:json-array document "jobs")) #()))
         (index (read-row +ids-key+))
         (ids (or (and index (row-ids index))
                  (loop for entry across entries
                        for id = (nlk:json-value entry :string "id")
                        when id collect id)))
         (jobs '()))
    (setf *stored-ids* ids)
    (dolist (id ids jobs)
      (let* ((entry (find id entries :key (lambda (entry) (nlk:json-value entry :string "id"))
                                     :test #'equal))
             (definition (or (read-object (job-key id)) entry))
             (run (or (read-object (run-key id)) entry)))
        (if (null definition)
            (warn "cron registry: dropping job ~a, whose definition is in no row" id)
            (handler-case (push (job-from-json (job-object definition run)) jobs)
              (error (condition)
                (warn "cron registry: dropping an unreadable job: ~a" condition))))))))

(defun read-legacy-jobs (document)
  "The jobs a jobs row from an older build holds, newest first."
  (let ((jobs '()))
    ;; Rows an earlier split wrote, before a downgrade, are older than this
    ;; row: the first write replaces them, or deletes those of jobs gone since.
    (let ((index (read-row +ids-key+)))
      (setf *stored-ids* (and index (row-ids index))))
    (loop for object across (or (nlk:json-array document "jobs") #())
          do (handler-case (push (job-from-json object) jobs)
               (error (condition)
                 (warn "cron registry: dropping an unreadable job: ~a" condition))))
    jobs))

(defun load-jobs ()
  "Replace *JOBS* with the registry's jobs; none when there is no row or no
store (a test image). A jobs row from an older build is read whole and
split into the rows at once."
  (with-cron-lock
    (forget-rows)
    (let* ((store (nlk:store-open-p))
           (text (and store (read-row +registry-key+)))
           (document (and text
                          (let ((object (handler-case (nlk:decode-json text)
                                          (error (condition)
                                            (warn "cron registry: the jobs row is unreadable: ~a" condition)
                                            nil))))
                            (and (hash-table-p object) object))))
           (version (and document (nlk:json-value document :integer "version")))
           (legacy (and document (not (and version (>= version +registry-version+))))))
      (setf *jobs* (cond ((not store) '())
                         (legacy (read-legacy-jobs document))
                         (t (read-jobs document))))
      (when legacy
        (persist-jobs)))
    (length *jobs*)))

(defun persist-jobs (&key flush)
  "Write the registry rows that changed: each job's two, the id list, and the
jobs row when it is owed (see above); FLUSH writes a lagging jobs row now."
  ;; No store, no write: the list still serves the image it is in.
  (with-cron-lock
    (when (nlk:store-open-p)
      (let* ((jobs (reverse *jobs*))
             (ids (mapcar #'job-id jobs))
             (refused nil))
        (dolist (job jobs)
          (unless (write-row (job-key job.id) (definition-text job))
            (setf refused t))
          (case (write-row (run-key job.id) (run-text job))
            (:written (setf *snapshot-stale* t))
            ((nil) (setf refused t))))
        (unless (write-row +ids-key+ (index-text ids))
          (setf refused t))
        ;; The rows of a job removed since.
        (setf *stored-ids*
              (append ids
                      (loop for id in *stored-ids*
                            unless (or (member id ids :test #'string=)
                                       (and (delete-row (job-key id)) (delete-row (run-key id))
                                            (progn (remhash id *definitions*) t)))
                              collect id)))
        (let ((shape (mapcar (lambda (job) (cl:list (job-shape job) job.state)) jobs)))
          (when (or refused
                    (not (equal shape *snapshot-shape*))
                    (and flush *snapshot-stale*)
                    (snapshot-due-p))
            (let ((text (snapshot-text jobs)))
              (when (and text (write-row +registry-key+ text))
                (setf *snapshot-shape* shape
                      *snapshot-at* (get-universal-time)
                      *snapshot-stale* nil)))))))
    t))

;;; --- text -------------------------------------------------------------------------

(defun last-text (job &aux (last job.last))
  "The newest outcome as one phrase: `ok 09-07 09:00 \"Top story: ...\"'."
  (if (null last)
      "never fired"
      (format nil "~a ~a~@[ ~s~]"
              (getf last :status)
              (subseq (local-text (getf last :at)) 5)
              (getf last :line))))

(defun next-text (job)
  "The next fire as local wall time and the time left before it: what every
job listing, record and resume answer carries."
  (if job.next-at (at-text job.next-at) "-"))

(defun jobs-text ()
  "Every job, one line each, oldest first; what (cron:jobs) answers."
  (with-cron-lock
    (if (null *jobs*)
        "no jobs; (cron:add \"every day at 9am\" \"...\") schedules one"
        (format nil "~{~a~^~%~}"
                (mapcar (lambda (job)
                          (format nil "~a  ~(~a~)  ~a  next ~a  last ~a"
                                  job.id job.state (schedule-display job.schedule)
                                  (next-text job) (last-text job)))
                        (reverse *jobs*))))))

(defun job-text (job)
  "The whole record; what (cron:show id) answers."
  (format nil "job ~a~%  name: ~a~%  state: ~(~a~)~%  schedule: ~a~%  next: ~a~%  ~
               fires: ~d~%  last: ~a~@[, ~d failed in a row~]~%  session: ~a~%  cwd: ~a~%  ~
               timeout: ~a~%  check: ~a~%  origin: ~a~%  report: ~a~%  prompt: ~a"
          job.id job.name job.state
          (schedule-display job.schedule) (next-text job) job.fires
          (last-text job) (and (> job.failures 1) job.failures) job.session (or job.cwd "-")
          (if job.timeout (duration-text job.timeout) "default")
          (or job.check "none: every fire runs")
          (or job.origin "-")
          (if job.report
              (format nil "waiting to be sent to ~a (since ~a)"
                      job.origin (local-text (getf job.report :at)))
              "none pending")
          job.prompt))
