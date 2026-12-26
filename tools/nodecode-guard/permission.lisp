;;;; permission.lisp --- the person is asked where a call would be refused.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; With `ask' on, what is a person's to open is asked for when it is needed:
;;;; the page, the desktop app and the shell put the question up with its
;;;; choices, and the call waits. Two questions are the guard's own:
;;;;
;;;;   Change files in ~/.ssh?           Allow once, Allow for 1 hour, Deny
;;;;   Delete ~/.config/niri?            Allow once, Deny
;;;;
;;;; The first is for keys, wallets, browser profiles and `protected' folders
;;;; alone: writing any other program's settings is not asked about
;;;; (settings.lisp).
;;;;
;;;; WHAT A BUTTON NEVER GIVES. The home folder, a top-level one, a whole
;;;; settings or key folder (~/.config, ~/.ssh), Nodecode's own records, the
;;;; guard's settings, and a path that begins with a variable that may be empty:
;;;; those are refused without a question, since a press comes easily and the loss
;;;; does not come back. A command that failed DELETING is not asked about
;;;; either: the agent names the path, and the question then says what goes.
;;;;
;;;; An answer is to one path. Allow once opens it to the one call; the box
;;;; around it stays. What was denied or left is not asked again in that turn.

(in-package #:nodecode-guard)

(defparameter +allow-once+ "Allow once")
(defparameter +allow-hour+ "Allow for 1 hour")
(defparameter +deny+ "Deny")

;;; --- what may be asked for --------------------------------------------------

(defparameter +whole-folders+
  '((".config") (".local") (".local" "share") (".local" "state") (".local" "bin") (".ssh") (".gnupg") (".var"))
  "Folders of a home, by their names below it, no question opens or deletes whole.")

(defun whole-folder-p (path)
  "Whether PATH is a folder too much hangs on for one press to give away."
  (or (critical-path-p path)
      (and (member (under-home path) +whole-folders+ :test #'equal) t)
      (and (member path (setting :protected) :key #'expand-folder :test #'string=) t)))

(defun own-record-p (path)
  "Whether PATH is one of Nodecode's own records, never a command's."
  (and (within-p path (nodecode-directory)) (protected-path-p path)))

(defun offered-folder (path)
  "What a question about writing PATH offers to open: the program's own folder in
~/.config or ~/.local/share, the dot folder or file elsewhere, the config's
protected folder; NIL for what no question opens."
  (let* ((home (home-directory))
         (listed (find-if (lambda (folder) (within-p path folder)) (mapcar #'expand-folder (setting :protected))))
         (names (and (within-p path home) (under-home path)))
         (depth (cond ((equal ".config" (first names)) 2) ((equal ".local" (first names)) 3) (t 1))))
    (cond ((or (not (protected-path-p path)) (own-record-p path)) nil)
          (listed listed)
          ((>= (length names) depth) (format nil "~a~{/~a~}" home (subseq names 0 depth))))))

;;; --- asking -----------------------------------------------------------------

(defvar *settled* '()
  "((SESSION TURN QUESTION) . WHY) for each question a turn had denied or left.")

(defun ask-operator-function ()
  "The core's ASK-OPERATOR, or NIL in a core that has none."
  ;; By name: the cell also loads on a core released before the
  ;; question board, where `ask' then asks no one.
  (let ((symbol (find-symbol "ASK-OPERATOR" '#:nodecode.evolved)))
    (and symbol (fboundp symbol) (symbol-function symbol))))

(defun ask-person (title detail choices &key (key title))
  "Put TITLE to the person, once a turn => (values ANSWER WHY): one of CHOICES,
or NIL and :OFF, :NOBODY or :TIMEOUT. What was denied or left before in this
turn is answered as it was, unasked."
  (let* ((ask (and (setting :ask) (ask-operator-function)))
         (turn (nle:turn))
         (key (list (getf turn :session-id) (getf turn :turn-id) key))
         (before (and (second key) (assoc key *settled* :test #'equal))))
    (cond ((null ask) (values nil :off))
          (before (if (eq :denied (cdr before)) (values +deny+ :answered) (values nil (cdr before))))
          (t (multiple-value-bind (answer why)
                 (funcall ask title :detail detail :choices choices
                                    :seconds (max 5 (or (setting :ask-seconds) 120)))
               (when (or (null answer) (equal answer +deny+))
                 (let ((kept (cons (cons key (if answer :denied why)) *settled*)))
                   (setf *settled* (subseq kept 0 (min 64 (length kept))))))
               (values answer why))))))

(defun clipped (text &optional (limit 1500))
  (if (> (length text) limit) (concatenate 'string (subseq text 0 limit) " ...") text))

(defun named-list (paths)
  (if (> (length paths) 3)
      (format nil "~a and ~d more" (short-name (first paths)) (1- (length paths)))
      (format nil "~{~a~#[~; and ~:;, ~]~}" (mapcar #'short-name paths))))

(defun grant (path minutes)
  "Open PATH to every command for MINUTES."
  (setf *grants* (acons path (+ (get-universal-time) (* 60 minutes))
                        (remove path *grants* :key #'car :test #'string=))))

(defun ask-to-change (paths said)
  "Ask whether PATHS, what OFFERED-FOLDER answered, may be written; SAID is what
wants to. An hour's answer is laid here. => (values :ONCE, :HOUR or NIL, WHY)."
  (multiple-value-bind (answer why)
      (ask-person (format nil "Change files in ~a?" (named-list paths))
                  (format nil "It could also delete files there.~%~%~a" (clipped said))
                  (list +allow-once+ +allow-hour+ +deny+))
    (cond ((equal answer +allow-hour+) (dolist (path paths) (grant path 60)) (values :hour why))
          ((equal answer +allow-once+) (values :once why))
          (t (values nil (if answer :denied why))))))

(defun size-line (path)
  "PATH and what is in it, as a deletion's question shows it."
  (flet ((run (&rest argv)
           (ignore-errors (nlk:trimmed (uiop:run-program (list* "timeout" "3" argv) :output :string :ignore-error-status t)))))
    (cond ((search "/~" path) (format nil "~a on another machine" (subseq path (search "~" path))))
          ((find-if (lambda (c) (find c "*?[")) path) (short-name path))
          ((real-folder path)
           (let ((size (run "du" "-sh" "--" path)) (count (length (remove "" (uiop:split-string (or (run "find" path "-type" "f") "") :separator '(#\Newline)) :test #'string=))))
             (format nil "~a: ~:d file~:p~@[, ~a~]" (short-name path) count
                     (and size (first (uiop:split-string size :separator '(#\Tab)))))))
          ((uiop:file-exists-p (uiop:parse-native-namestring path)) (format nil "~a: a file" (short-name path)))
          (t (format nil "~a: not there now" (short-name path))))))

(defun ask-to-delete (paths said)
  "Ask whether PATHS may be deleted, once => (values T or NIL, WHY)."
  (multiple-value-bind (answer why)
      (ask-person (format nil "Delete ~a?" (named-list paths))
                  (format nil "~{~a~^~%~}~%There is no undo.~%~%~a" (mapcar #'size-line (subseq paths 0 (min 6 (length paths)))) (clipped said))
                  (list +allow-once+ +deny+))
    (if (equal answer +allow-once+) (values t why) (values nil (if answer :denied why)))))

(defun unasked-words (why)
  "How the agent is told a question ended without a yes."
  (case why
    (:denied "the person was asked and chose Deny: do not retry it or work around it, ask them what they want instead")
    (:timeout "the person was asked and did not answer in time: say what you need and go on with something else")
    (:nobody "nobody has the app, the page or a shell open to ask: say what you need, and they can type /allow-write FOLDER")
    (t "it is the person's to open: ask them to type /allow-write FOLDER")))

;;; --- one call's own permissions ---------------------------------------------

(defvar *call-openings* '()
  "(SESSION WORDS PATHS PROCESS) for each call a deletion was allowed: PROCESS is
the evaluation that took it, NIL until it starts.")

(defvar *call-openings-lock* (sb-thread:make-mutex :name "nodecode-guard openings"))

(defun call-words (form strings)
  "FORM's letters and digits, each ($ \"NAME\") the string STRINGS holds: an
evaluation names itself with the strings already in, quoted its own way."
  (remove-if-not #'alphanumericp
                 (if (hash-table-p strings)
                     (cl-ppcre:regex-replace-all
                      "\\(\\$\\s+\\\"([^\"]*)\\\"\\s*\\)" form
                      (lambda (whole name) (let ((value (gethash name strings))) (if (stringp value) value whole)))
                      :simple-calls t)
                     form)))

(defun open-call (session form strings paths)
  "Open PATHS to the one evaluation of FORM that SESSION is about to start."
  (sb-thread:with-mutex (*call-openings-lock*)
    (let ((entry (list session (call-words form strings) paths nil)))
      (setf *call-openings* (cons entry (subseq *call-openings* 0 (min 31 (length *call-openings*)))))
      entry)))

(defun close-call (entry)
  "Take ENTRY back when no evaluation took it."
  (sb-thread:with-mutex (*call-openings-lock*)
    (unless (fourth entry) (setf *call-openings* (remove entry *call-openings*)))))

(defun call-openings ()
  "The paths the running evaluation may delete."
  (let ((process (running-process)))
    (when process
      (let ((form (call-words (running-call) nil)) (session (getf (nle:turn) :session-id)))
        (sb-thread:with-mutex (*call-openings-lock*)
          (third (or (find process *call-openings* :key #'fourth)
                     (let ((entry (find-if (lambda (entry)
                                             (and (null (fourth entry)) (equal session (first entry))
                                                  (equal form (second entry))))
                                           *call-openings*)))
                       (when entry (setf (fourth entry) process) entry)))))))))

(defvar *again* '()
  "(SESSION COMMAND PATHS EXPIRES): a command allowed once to write PATHS when the
same session runs it again.")

(defun take-again (command)
  "The paths COMMAND was allowed once, taken: the next run asks anew."
  (let* ((session (getf (nle:turn) :session-id))
         (entry (find-if (lambda (entry) (and (equal session (first entry)) (equal command (second entry))
                                              (< (get-universal-time) (fourth entry))))
                         *again*)))
    (when entry (setf *again* (remove entry *again*)) (third entry))))

;;; --- what a failed command wanted -------------------------------------------

(defun read-only-paths (output directory)
  "The paths OUTPUT, of a command run in DIRECTORY, says it could not write =>
(values PATHS DELETING-P)."
  (let ((paths '()) (deleting nil)
        (ends (list #\' #\" #\: (code-char #x2018) (code-char #x2019))))
    (dolist (line (uiop:split-string output :separator '(#\Newline)))
      ;; a program's own complaint, `touch: ...', not a line of some log it printed
      (when (and (search "Read-only file system" line) (cl-ppcre:scan "\\A[\\w./+-]+: " line))
        (when (cl-ppcre:scan "(?i)cannot (?:remove|unlink|delete)|rmdir|unlink|rmtree" line) (setf deleting t))
        (let* ((start (cl-ppcre:scan "(?:~|\\.{1,2}|(?<![\\w.~]))/" line :start (1+ (position #\: line))))
               (end (and start (position-if (lambda (c) (member c ends)) line :start start)))
               (full (and start (absolute-path (string-trim " " (subseq line start end)) directory))))
          (when full (pushnew full paths :test #'string=)))))
    (values (nreverse paths) deleting)))

(defun ask-after-failure (command output directory)
  "COMMAND met the read-only home: say how it may write a program's settings, and
ask for one to three secret folders when nothing was being deleted. => the words
the agent is told, or NIL when neither fits."
  (multiple-value-bind (paths deleting) (read-only-paths output directory)
    (let* ((closed (remove-duplicates (remove nil (mapcar #'offered-folder paths)) :test #'string=))
           (folders (remove-if-not 'secret-path-p closed)))
      (cond
        ((and closed (null folders) (not deleting))
         (format nil "[nodecode-guard: the command does not say that it writes ~a. Say so and it may, unasked: ~
                      (nodecode-guard:writing (~{~s~^ ~}) (sh ...)). Part of it may have run: look first.]"
                 (named-list closed) (mapcar #'short-name closed)))
        ((and (setting :ask) (not deleting) (<= 1 (length folders) 3))
         (multiple-value-bind (allowed why) (ask-to-change folders command)
          (case allowed
            (:hour (format nil "[nodecode-guard: the person opened ~a for an hour. Part of the command may have run: look, then run it again.]"
                           (named-list folders)))
            (:once (push (list (getf (nle:turn) :session-id) command folders (+ 900 (get-universal-time))) *again*)
             (format nil "[nodecode-guard: the person allowed this command to change ~a once. Part of it may have run: look, then run exactly the same command again.]"
                     (named-list folders)))
            (t (format nil "[nodecode-guard: ~a is closed to this command: ~a.]" (named-list folders) (unasked-words why))))))))))
