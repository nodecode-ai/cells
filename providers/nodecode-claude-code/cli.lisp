;;;; cli.lisp --- one run of the claude CLI: history in, one request out.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A round whose request is not kept (AUTHOR-REQUEST, below: a later round
;;;; with the same inputs sends the last one again) starts a fresh `claude -p'
;;;; speaking stream-json, the way the
;;;; Agent SDK drives it: no tools of its own (--tools ''), no settings, MCP
;;;; servers, CLAUDE.md or memory of the operator's, no session file, one
;;;; turn. Its ANTHROPIC_BASE_URL is the round's relay. The history is written
;;;; to its stdin one frame at a time, each earlier user frame acknowledged by
;;;; a zero-turn result before the next goes (unacknowledged, the CLI would
;;;; drop frames); the last frame asks, the CLI POSTs, the relay keeps the
;;;; request, and the CLI is killed.
;;;;
;;;; The login is the CLI's, read where the CLI reads it: this file never
;;;; touches a credential. Whatever in the environment would point the CLI
;;;; at another login or another backend is taken out of its environment.

(in-package #:nodecode-claude-code)

(defparameter +settled-environment+
  '("ENABLE_TOOL_SEARCH=false"
    "CLAUDE_CODE_DISABLE_NONESSENTIAL_TRAFFIC=1"
    "CLAUDE_CODE_MAX_RETRIES=0"
    "DISABLE_AUTO_COMPACT=1"
    "DISABLE_COMPACT=1"
    ;; the budget reminder is replayed into history and moves the cache prefix
    "CLAUDE_CODE_TOTAL_TOKENS_REMINDER=off"
    ;; the working directory's CLAUDE.md and the CLI's own memory are Claude
    ;; Code's context, not this session's
    "CLAUDE_CODE_DISABLE_AUTO_MEMORY=1"
    "CLAUDE_CODE_DISABLE_CLAUDE_MDS=1")
  "The environment every run starts from, beside ANTHROPIC_BASE_URL.")

(defparameter +withheld-prefixes+ '("ANTHROPIC_" "CLAUDE_CODE_" "CLAUDECODE=")
  "Inherited variables a run never sees: another key, another backend, and
the markers of a Claude Code session this process may itself run inside.")

(defstruct (run (:copier nil))
  pid process input output
  (partial (make-string-output-stream))
  (acks 0 :type integer)
  ;; what the CLI said went wrong, newest first: (CODE . TEXT)
  (failures '())
  (exit nil)
  (stderr nil))

(defparameter +windows-program-types+ '("exe" "cmd" "bat")
  "The types a command that names none is looked for as on Windows, in this
order: the native installer's claude.exe first, then npm's claude.cmd shim.
The extensionless `claude' npm puts beside the shim is a sh script, which
Windows cannot start.")

(defun program-names (command &key (windows #+win32 t #-win32 nil))
  "The names COMMAND is looked for as: itself, or on WINDOWS, when it ends in
none of +WINDOWS-PROGRAM-TYPES+, itself with each of them."
  (flet ((typed-p (type)
           (let ((suffix (concatenate 'string "." type)))
             (and (> (length command) (length suffix))
                  (string-equal suffix command
                                :start2 (- (length command) (length suffix)))))))
    (if (and windows (notany #'typed-p +windows-program-types+))
        (loop for type in +windows-program-types+
              collect (format nil "~a.~a" command type))
        (list command))))

(defun cli-program (command)
  "COMMAND's executable: a path (either slash) as itself, a bare name found on
PATH, each name PROGRAM-NAMES gives looked for in turn; NIL when there is
none."
  (loop for name in (program-names command)
        thereis (if (find-if (lambda (char) (find char "/\\")) name)
                    ;; a Windows path read natively; elsewhere as before, ~ included
                    (ignore-errors (probe-file #+win32 (uiop:parse-native-namestring name)
                                               #-win32 name))
                    (nlk::executable-on-path name))))

(defun cli-entry (command)
  "Where on PATH COMMAND's executable sits: the first PATH directory holding
a name PROGRAM-NAMES gives, joined with that name and left unresolved, so a link
stays the link and a reinstall behind it keeps its entry. NIL for a COMMAND that
is a path, or when no PATH directory holds it."
  (let ((names (program-names command)))
    (unless (some (lambda (name) (find-if (lambda (char) (find char "/\\")) name)) names)
      (loop for name in names
            thereis (loop for directory in (uiop:split-string (or (uiop:getenv "PATH") "")
                                                              :separator #+win32 ";" #-win32 ":")
                          for entry = (and (plusp (length directory))
                                           (ignore-errors
                                            (merge-pathnames name (uiop:parse-native-namestring
                                                                   directory :ensure-directory t))))
                          thereis (and entry (ignore-errors (probe-file entry))
                                       (uiop:native-namestring entry)))))))

(defun cli-environment (relay max-tokens)
  "The run's environment: this process's, without +WITHHELD-PREFIXES+, with
the settled switches, the relay as the API and MAX-TOKENS as the output
ceiling the CLI checks thinking against."
  (append (list (format nil "ANTHROPIC_BASE_URL=~a" (relay-url relay)))
          (when (integerp max-tokens)
            (list (format nil "CLAUDE_CODE_MAX_OUTPUT_TOKENS=~d" max-tokens)))
          +settled-environment+
          (remove-if (lambda (entry)
                       (some (lambda (prefix) (uiop:string-prefix-p prefix entry))
                             +withheld-prefixes+))
                     (sb-ext:posix-environ))))

(defun cli-argv (program model system-file settings-file effort)
  "The run's command line."
  (append (list (uiop:native-namestring program) "-p"
                "--model" model
                "--input-format" "stream-json" "--output-format" "stream-json" "--verbose"
                ;; an empty value rides its option (`--tools=', not `--tools'
                ;; ""): one argument with no empty string in it, so nothing
                ;; rests on how a Windows command line, npm's claude.cmd and
                ;; cmd.exe pass an empty one along
                "--tools="
                "--system-prompt-file" (uiop:native-namestring system-file)
                "--settings" (uiop:native-namestring settings-file)
                "--setting-sources="
                "--strict-mcp-config"
                "--disable-slash-commands"
                "--max-turns" "1"
                "--permission-mode" "dontAsk"
                "--no-session-persistence")
          ;; without it the CLI tells the model its own default level, over output_config
          (when effort (list "--effort" effort))))

(defun run-fail (detail &key (status nil) config)
  "Fail the round: a CONFIG failure stands (the operator must act) and a
statusless one is retried like any failed request."
  (if config
      (error 'nle::provider-config-error :status status :detail detail)
      (error 'nle::provider-error :status status :scope :request :detail detail)))

;;; --- reading the CLI -----------------------------------------------------------

(defun note-line (run line)
  "Take in one stdout LINE of RUN: an acknowledgment counts, a failure is kept."
  (let ((frame (ignore-errors (nlk:decode-json line))))
    (when (hash-table-p frame)
      (nlk:dispatch (nlk:json-value frame :string "type") equal
        ("result"
         (if (and (eql 0 (nlk:json-value frame :integer "num_turns"))
                  (not (nlk:json-value frame :boolean "is_error")))
             (incf (run-acks run))
             (push (cons (nlk:json-value frame :string "subtype")
                         (or (nlk:json-value frame :string "result") ""))
                   (run-failures run))))
        ("assistant"
         (let ((code (or (nlk:json-value frame :string "error")
                         (nlk:json-value frame :string "message" "error"))))
           (when code
             (push (cons code
                       (format nil "~{~a~^ ~}"
                               (loop for block across (or (nlk:json-value frame :array "message" "content") #())
                                     for text = (nlk:json-value block :string "text")
                                     when text collect text)))
                   (run-failures run)))))))))

(defun drain-output (run)
  "Take in every whole line RUN's stdout holds now; true at its end."
  (let ((stream (run-output run)))
    (loop
      (let ((char (read-char-no-hang stream nil :eof)))
        (cond ((eq char :eof) (return t))
              ((null char) (return nil))
              ((char= char #\Newline)
               (note-line run (get-output-stream-string (run-partial run))))
              (t (write-char char (run-partial run))))))))

(defun stderr-tail (run)
  "The last lines the CLI wrote to stderr, or NIL."
  (let ((text (ignore-errors (uiop:read-file-string (run-stderr run)))))
    (when (plusp (length text))
      (let ((text (string-trim '(#\Space #\Newline #\Return #\Tab) text)))
        (subseq text (max 0 (- (length text) 400)))))))

(defun logged-out-p (run)
  "Whether the CLI said it has no usable login."
  (some (lambda (failure)
          (or (equal (car failure) "authentication_failed")
              (ppcre:scan "(?i)not logged in|please run /login|invalid api key|oauth token has expired"
                          (cdr failure))))
        (run-failures run)))

(defun fail-ended (run)
  "Fail the round for a CLI that ended, or said it was done, before it sent
its request."
  (cond
    ((logged-out-p run)
     (run-fail "Claude Code is not logged in here: run `claude' in a terminal and /login, then try again"
               :status 403 :config t))
    (t
     (run-fail (format nil "the claude CLI ~:[stopped~;exited ~:*~d~] before sending its request~@[: ~a~]~@[ (stderr: ~a)~]"
                       (run-exit run)
                       (let ((failure (first (run-failures run))))
                         (and failure (format nil "~@[~a: ~]~a" (car failure) (cdr failure))))
                       (stderr-tail run))))))

;;; --- driving it ---------------------------------------------------------------

(defun check-turn ()
  "Unwind when the turn this round serves was cancelled."
  (let ((turn nle::*current-durable-turn*))
    (when turn (nlk:ensure-turn-not-cancelled turn))))

(defun pump (run relay deadline done-p)
  "Read RUN's stdout, and watch RELAY, until DONE-P answers true."
  ;; Waiting on the CLI's stdout a slice at a time: an acknowledgment is read
  ;; the moment it is written, and what the relay's thread took is looked at
  ;; between slices.
  (let ((fd (sb-sys:fd-stream-fd (run-output run))))
    (loop
      (when (relay-failure relay)
        (run-fail (format nil "the claude CLI's request could not be read: ~a" (relay-failure relay))))
      (let ((ended (drain-output run)))
        (when (funcall done-p) (return))
        (when (or ended (and (null (run-exit run))
                             (setf (run-exit run) (nlk:child-exit (run-pid run) (run-process run)))))
          (drain-output run)
          (when (funcall done-p) (return))
          (fail-ended run)))
      (when (run-failures run)
        (fail-ended run))
      (check-turn)
      (when (> (get-internal-real-time) deadline)
        (run-fail (format nil "the claude CLI wrote no request within ~d s" (setting :timeout-seconds))))
      (sb-sys:wait-until-fd-usable fd :input 0.01))))

(defun send-frame (run frame)
  "Write FRAME to the CLI as one line."
  (handler-case
      (let ((stream (run-input run)))
        (write-string (sb-ext:octets-to-string (nlk:encode-json-octets frame) :external-format :utf-8)
                      stream)
        (write-char #\Newline stream)
        (finish-output stream))
    (error (condition)
      (run-fail (format nil "the claude CLI stopped reading its history: ~a" condition)))))

(defun stop-run (run)
  "End RUN and whatever it started; reap it."
  (ignore-errors (close (run-input run)))
  (unless (run-exit run)
    (nlk:kill-tree (run-pid run))
    (ignore-errors (nlk:wait-for-child (run-pid run) (run-process run))))
  (ignore-errors (close (run-output run))))

(defparameter *settle-seconds* 20
  "How long a claude CLI that is missing or will not start is waited for. A
package manager reinstalling Claude Code moves the CLI's folder aside and puts
the binary back within seconds; a round that starts inside that gap would
otherwise fail on a CLI that is about to be there again.")

(defun runnable-p (program)
  "Whether PROGRAM names a file this process may execute."
  #+win32 (and program (probe-file program) t)
  #-win32 (and program
               (handler-case (progn (sb-posix:access (uiop:native-namestring program) sb-posix:x-ok)
                                    t)
                 (sb-posix:syscall-error () nil))))

(defun settle-deadline ()
  "The internal real time *SETTLE-SECONDS* from now."
  (+ (get-internal-real-time) (* *settle-seconds* internal-time-units-per-second)))

(defvar *cli-entries* (make-hash-table :test 'equal :synchronized t)
  "COMMAND -> the PATH entry (CLI-ENTRY) its CLI was last settled from.")

(defun settled-program (command &optional (deadline (settle-deadline)))
  "COMMAND's executable (CLI-PROGRAM) once it may be run, looked for again
every quarter second until DEADLINE; past it, whatever was last found, NIL when
nothing. A bare name is held to the PATH entry its CLI last ran from while that
entry is gone: a reinstall moves it aside for seconds, and the PATH look in that
gap finds whatever older copy sits further down PATH -- a Claude Code the API
refuses the model for (\"2.1.238 does not support this model\") ends a
round the reinstalled CLI would have served. A copy that wins PATH while the
last entry still stands is taken at once; past DEADLINE, whatever PATH gives."
  (let ((last (gethash command *cli-entries*)))
    (flet ((settled (program entry)
             (when (and entry (runnable-p program))
               (setf (gethash command *cli-entries*) entry))
             program))
      (loop for entry = (cli-entry command)
            ;; one PATH look names both, so a reinstall cannot land between them
            for program = (if entry (ignore-errors (probe-file entry)) (cli-program command))
            when (and (runnable-p program)
                      (or (null last) (equal entry last)
                          (runnable-p (ignore-errors (probe-file last)))))
              return (settled program entry)
            while (< (get-internal-real-time) deadline)
            do (sleep 1/4)
            finally (return (settled program entry))))))

(defun start-cli (command start)
  "Call START with COMMAND's executable and return its values. While the CLI is
missing, not executable or fails to start, it is looked for again until
*SETTLE-SECONDS* have passed, so a reinstall that lands between the look and the
start does not end the round; past that the failure stands, a CLI never found
failing as not installed."
  (let ((deadline (settle-deadline)))
    (loop
      (let ((program (or (settled-program command deadline)
                         (run-fail (format nil "the claude CLI is not installed here (no ~a on PATH): install Claude Code, run `claude' once and /login"
                                           command)
                                   :status 404 :config t))))
        (handler-case (return (funcall start program))
          (error (condition)
            (if (< (get-internal-real-time) deadline)
                (sleep 1/4)
                (error condition))))))))

(defun %author-request (body &key model window directory)
  "(values HEADERS ENDPOINT REQUEST): the Messages request the claude CLI
writes for BODY — Nodecode's own for the round, decoded — run in DIRECTORY,
MODEL on WINDOW's route; REQUEST decoded, its messages still the CLI's."
  (let* ((frames (replay-frames body model))
         (scratch (uiop:ensure-directory-pathname
                   (merge-pathnames (format nil "nodecode-claude-code-~a" (hex-token 8))
                                    (uiop:temporary-directory))))
         (deadline (+ (get-internal-real-time)
                      (* (setting :timeout-seconds) internal-time-units-per-second)))
         (relay nil)
         (run nil))
    (unwind-protect
         (let ((system-file (merge-pathnames "system.md" scratch))
               (settings-file (merge-pathnames "settings.json" scratch)))
           (ensure-directories-exist scratch)
           #-win32 (sb-posix:chmod (uiop:native-namestring scratch) #o700)
           (with-open-file (out system-file :direction :output :external-format :utf-8)
             (write-string (system-text body) out))
           ;; CLAUDE_CODE_EXTRA_BODY rides the settings file: a tool list is
           ;; past what one environment string may hold
           (with-open-file (out settings-file :direction :output :element-type '(unsigned-byte 8))
             (write-sequence (nlk:encode-json-octets
                              (nlk:json-object "env" (nlk:json-object
                                                      "CLAUDE_CODE_EXTRA_BODY"
                                                      (sb-ext:octets-to-string
                                                       (nlk:encode-json-octets (extra-body body))
                                                       :external-format :utf-8))))
                             out))
           (setf relay (open-relay))
           (let ((stderr (merge-pathnames "stderr.log" scratch)))
             (nlk:bind (((pid output _ process input)
                         (start-cli (setting :command)
                                    (lambda (program)
                                      (nlk:spawn-program (cli-argv program (model-argument model window)
                                                                   system-file settings-file (effort body))
                                                         :directory directory
                                                         :environment (cli-environment relay (gethash "max_tokens" body))
                                                         :input :stream :error-output stderr)))))
               (setf run (make-run :pid pid :process process :input input :output output
                                   :stderr stderr))))
           (let ((asked 0))
             (dolist (frame frames)
               (send-frame run frame)
               (when (nth-value 1 (gethash "shouldQuery" frame))
                 (incf asked)
                 (pump run relay deadline (lambda () (>= (run-acks run) asked))))))
           (ignore-errors (close (run-input run)))
           (pump run relay deadline (lambda () (relay-capture relay)))
           (let ((capture (relay-capture relay)))
             (values (captured-headers capture)
                     (captured-endpoint capture)
                     (nlk:decode-json (getf capture :body)))))
      (when run (stop-run run))
      (when relay (close-relay relay))
      (uiop:delete-directory-tree scratch :validate t :if-does-not-exist :ignore))))

;;; --- what the CLI wrote, sent again ----------------------------------------------

;;; A round's request is the CLI's for everything but its messages, which are
;;; always the round's own (REQUEST-MESSAGES). The rest the CLI writes from the
;;; round's inputs: the system text, the members EXTRA-BODY lays over, the
;;; --model and --effort it is started with, the folder it runs in, and the
;;; first user message, which its billing header's fingerprint is taken from.
;;; So a round whose inputs are a recent round's, in the same session, sends
;;; that round's request again around its own messages and starts no CLI:
;;; starting it is most of a round's cost before the first byte goes out
;;; (0.8 s for claude.exe on Windows, 0.17 s on Linux, every round). Within a
;;; session the CLI's session id then stays one, as Claude Code's own does.
;;; Kept REUSE_SECONDS at most, well inside the CLI login's lifetime; a request
;;; that fails, the CLI's fresh one or one sent again, is forgotten, so the next
;;; round asks the CLI (an updated one, after `claude update') rather than
;;; resending what was refused; a reused one the API refuses for its login
;;; (401, 403) is written again by the CLI and sent once more (WALK).

(defstruct (authored (:copier nil))
  headers endpoint request (at 0 :type integer))

(defvar *authored* (make-hash-table :test #'equal)
  "Authoring key -> the AUTHORED request the CLI last wrote for it.")

(defvar *authored-lock* (bt2:make-lock :name "claude-code authored"))

(defparameter +authored-limit+ 64
  "The most requests kept at once; the oldest goes first.")

;;; A round that answered, kept for the cache refreshes that repeat it
;;; (WARM-ROUND-OCTETS, and REFRESH in cell.lisp).
(defstruct (warm-round (:copier nil))
  headers endpoint request (at 0 :type integer))

(defvar *warm-rounds* (make-hash-table :test #'equal)
  "WARM-KEY of a round's body -> the WARM-ROUND it sent.")

(defvar *warm-rounds-lock* (bt2:make-lock :name "claude-code warm rounds"))

(defparameter +warm-round-seconds+ 7200
  "How long a round is kept for its refreshes: past the hour after a round
  that the kernel stops warming it, a refresh included.")

(defparameter +plain-block-types+ '("text" "tool_use" "tool_result" "thinking" "redacted_thinking")
  "The block types every session carries: a history of them gets the request
a history of text alone gets (2.1.316, but its session id).")

(defun block-types (body)
  "Every block type past +PLAIN-BLOCK-TYPES+ BODY's messages carry, a tool
result's own blocks among them, sorted: what the CLI may answer with a beta
of its own."
  (let ((types nil))
    (labels ((note (block)
               (let ((type (block-type block)))
                 (when (and type (not (member type +plain-block-types+ :test #'equal)))
                   (pushnew type types :test #'equal)))
               (let ((inner (and (hash-table-p block) (gethash "content" block))))
                 (when (vectorp inner) (map nil #'note inner)))))
      (loop for message across (or (nlk:json-value body :array "messages") #())
            do (map nil #'note (content-blocks (gethash "content" message)))))
    (sort types #'string<)))

(defun authoring-key (body &key model window directory session)
  "What the CLI's request for BODY is written from, as one digest: equal keys,
equal requests but for the messages."
  (let ((first-user (find "user" (or (nlk:json-value body :array "messages") #())
                          :key (lambda (message) (nlk:json-value message :string "role"))
                          :test #'equal)))
    (nlk:sha256-text
     (with-output-to-string (out)
       (dolist (part (list session (and directory (namestring directory))
                           (model-argument model window) (effort body)
                           (system-text body)
                           (sb-ext:octets-to-string (nlk:encode-json-octets (extra-body body))
                                                    :external-format :utf-8)
                           (and first-user
                                (sb-ext:octets-to-string
                                 (nlk:encode-json-octets (replay-content first-user))
                                 :external-format :utf-8))
                           (format nil "~{~a~^,~}" (block-types body))))
         (format out "~a~c" (or part "") (code-char 0)))))))

(defun reuse-seconds ()
  "How long a request the CLI wrote may be sent again: the setting, 0 when
it is off."
  (or (ignore-errors (setting :reuse-seconds)) 0))

(defun kept-authored (key)
  "The AUTHORED request kept under KEY while it is younger than REUSE-SECONDS,
else NIL."
  (let ((seconds (reuse-seconds)))
    (when (plusp seconds)
      (bt2:with-lock-held (*authored-lock*)
        (let ((kept (gethash key *authored*)))
          (when (and kept (< (- (get-universal-time) (authored-at kept)) seconds))
            kept))))))

(defun keep-authored (key headers endpoint request)
  "Keep what the CLI wrote under KEY, the messages left out, and drop what
is past REUSE-SECONDS or past +AUTHORED-LIMIT+."
  (let ((seconds (reuse-seconds)) (now (get-universal-time)))
    (when (plusp seconds)
      (bt2:with-lock-held (*authored-lock*)
        (let ((template (nlk:copy-json-object request)))
          ;; the messages are each round's own; their place in the request stays
          (setf (gethash "messages" template) #())
          (setf (gethash key *authored*)
                (make-authored :headers (copy-alist headers) :endpoint endpoint
                               :request template :at now)))
        (let ((entries nil))
          (maphash (lambda (k v)
                     (if (>= (- now (authored-at v)) seconds) (remhash k *authored*) (push (cons k v) entries)))
                   *authored*)
          (when (> (length entries) +authored-limit+)
            (loop for (k . nil) in (nthcdr +authored-limit+ (sort entries #'> :key (lambda (e) (authored-at (cdr e)))))
                  do (remhash k *authored*))))))))

(defun forget-authored (&optional key)
  "Drop the request kept under KEY, or every one, the rounds kept for a cache
refresh among them."
  (bt2:with-lock-held (*authored-lock*)
    (if key (remhash key *authored*) (clrhash *authored*)))
  (unless key
    (bt2:with-lock-held (*warm-rounds-lock*)
      (clrhash *warm-rounds*))))

(defun author-request (body &key model window directory session fresh)
  "(values HEADERS ENDPOINT OCTETS REUSED KEY REQUEST): the round's Messages
request, the claude CLI's for BODY with BODY's own messages, run in
DIRECTORY, MODEL on WINDOW's route. A request the CLI wrote for the same
inputs in SESSION is sent again (REUSED names it, NIL when the CLI ran)
unless FRESH; KEY is what the request is kept under either way, for
FORGET-AUTHORED when it fails; REQUEST is what the CLI wrote, decoded, for
KEEP-WARM-ROUND."
  (let* ((key (authoring-key body :model model :window window :directory directory :session session))
         (kept (and (not fresh) (kept-authored key))))
    (multiple-value-bind (headers endpoint request)
        (if kept
            (values (copy-alist (authored-headers kept)) (authored-endpoint kept) (authored-request kept))
            (multiple-value-bind (headers endpoint request)
                (%author-request body :model model :window window :directory directory)
              (keep-authored key headers endpoint request)
              (values headers endpoint request)))
      (values headers endpoint
              (nlk:encode-json-octets (assembled-request request body))
              (and kept key)
              key
              request))))

;;; --- a cache refresh, sent again ------------------------------------------------

;;; Nodecode keeps a round's cache entry warm by sending the round again with
;;; max_tokens 1: a timer, outside any turn, calls the round's lane with
;;; NLE::*REPLAY-REQUEST-JSON* bound to the round's own body at max_tokens 1,
;;; and WALK-PROVIDER-STREAM posts those bytes in place of the ones the lane
;;; built. A claude-code round's cache entry is the CLI's request, though, not
;;; Nodecode's body: a refresh that asked the CLI again would start it with no
;;; turn, in the home folder and in no session, so under another authoring key,
;;; and the bytes then posted under the CLI's login would be Nodecode's own,
;;; which the API refuses for that login and which share no cached prefix with
;;; the round. So a round that answered is kept under its body's WARM-KEY,
;;; max_tokens set aside: the CLI's headers, endpoint and request around the
;;; messages. A refresh whose body has the same key sends that request again
;;; around the body's own messages, max_tokens 1, and starts no CLI.

(defun replay-variable ()
  "The kernel's NLE::*REPLAY-REQUEST-JSON*, or NIL for a kernel without cache
warming."
  (find-symbol "*REPLAY-REQUEST-JSON*" (find-package '#:nle)))

(defun replay-octets ()
  "The body a cache refresh repeats while one runs, else NIL."
  (let ((symbol (replay-variable)))
    (and symbol (boundp symbol) (symbol-value symbol))))

(defun warm-key (body)
  "What a round's BODY and the body of its refresh share: its digest at
max_tokens 1, the one member a refresh changes."
  (nlk:sha256-text
   (sb-ext:octets-to-string (nlk:encode-json-octets (nlk:copy-json-object body "max_tokens" 1))
                            :external-format :utf-8)))

(defun keep-warm-round (body headers endpoint request)
  "Keep the round BODY sent as HEADERS, ENDPOINT and REQUEST for the cache
refreshes that repeat it, and drop what is past +WARM-ROUND-SECONDS+ or past
+AUTHORED-LIMIT+; nothing on a kernel without cache warming."
  (when (and (replay-variable) request)
    (let ((key (warm-key body))
          (now (get-universal-time)))
      (bt2:with-lock-held (*warm-rounds-lock*)
        (setf (gethash key *warm-rounds*)
              (make-warm-round :headers (copy-alist headers) :endpoint endpoint
                               ;; the messages are each refresh's own body's
                               :request (nlk:copy-json-object request "messages" #())
                               :at now))
        (let ((entries nil))
          (maphash (lambda (k v)
                     (if (>= (- now (warm-round-at v)) +warm-round-seconds+)
                         (remhash k *warm-rounds*)
                         (push (cons k v) entries)))
                   *warm-rounds*)
          (when (> (length entries) +authored-limit+)
            (loop for (k . nil) in (nthcdr +authored-limit+
                                           (sort entries #'> :key (lambda (e) (warm-round-at (cdr e)))))
                  do (remhash k *warm-rounds*))))
        key))))

(defun kept-warm-round (key)
  "The WARM-ROUND kept under KEY while it is younger than
+WARM-ROUND-SECONDS+, else NIL."
  (bt2:with-lock-held (*warm-rounds-lock*)
    (let ((kept (gethash key *warm-rounds*)))
      (and kept (< (- (get-universal-time) (warm-round-at kept)) +warm-round-seconds+)
           kept))))

(defun forget-warm-round (key)
  (bt2:with-lock-held (*warm-rounds-lock*)
    (remhash key *warm-rounds*)))

(defun warm-round-octets (round body)
  "ROUND's request around BODY's own messages, max_tokens 1, as octets: what
the round sent but for the one output token. A request that thinks on a
token budget cannot go with one, and is refused."
  (let ((request (warm-round-request round)))
    (when (nlk:json-value request :integer "thinking" "budget_tokens")
      (error "claude-code: a request that thinks on a token budget cannot be repeated with one output token"))
    (nlk:encode-json-octets (assembled-request request body :max-tokens 1))))
