;;;; cli.lisp --- running the Semgrep CLI, and the words around one run.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every tool builds one Semgrep command line and hands it to *RUN* with
;;;; the environment the run gets; the default runs it under
;;;; NLK:RUN-BOUNDED, its whole process tree killed past timeout_seconds. A
;;;; test binds *RUN* to a stub that records the argv and the environment and
;;;; answers the output it chose, so no test needs Semgrep or the network.
;;;;
;;;; Every value a call carries rides its flag as one argument, --flag=VALUE,
;;;; and no value may open with a dash: nothing the model writes can turn
;;;; into a flag of its own. Targets and local rules are absolute paths.
;;;;
;;;; Each run gets a folder of its own (mode 0700), removed when the run
;;;; ends: the SARIF copy of the results is written there, and unless the
;;;; section's use_login is on, so is the settings file Semgrep reads instead
;;;; of the operator's own, with SEMGREP_APP_TOKEN taken out of the run's
;;;; environment. A `semgrep login' on this machine then changes nothing a
;;;; tool does: registry rules are fetched anonymously and no Pro engine or
;;;; Pro rules come into play unless the operator says so.

(in-package #:nodecode-semgrep)

(defparameter +environment+
  '("SEMGREP_SEND_METRICS=off" "NO_COLOR=1"
    "SEMGREP_RULES" "SEMGREP_BASELINE_COMMIT" "SEMGREP_FORCE_COLOR")
  "Laid over this process's environment for every run: no usage metrics,
no colour, and none of the inherited variables that would change a scan
behind the call's back -- SEMGREP_RULES (extra rules), SEMGREP_BASELINE_COMMIT
(only findings new since a commit) and SEMGREP_FORCE_COLOR. A bare name
removes the variable.")

(defun run-environment (folder)
  "The environment overrides of one run whose folder is FOLDER: the fixed
ones, then, unless the section's use_login is on, no SEMGREP_APP_TOKEN and a
settings file of the run's own."
  (append +environment+
          (unless (setting :use-login)
            (list "SEMGREP_APP_TOKEN"
                  (format nil "SEMGREP_SETTINGS_FILE=~asettings.yml" (uiop:native-namestring folder))))))

(defparameter *run* 'run-cli
  "How a tool runs Semgrep: (funcall *RUN* ARGV ENVIRONMENT) => (values
STDOUT STDERR STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-cli (argv environment)
  "Run ARGV under ENVIRONMENT to completion or the section's
timeout_seconds, whichever comes first => (values STDOUT STDERR STATUS)."
  (handler-case (nlk:run-bounded argv :seconds (setting :timeout-seconds) :environment environment)
    (error (condition)
      ;; A CLI that is not installed is the ordinary first state of this
      ;; cell, so it is words the model can act on, with a shell's status.
      (values nil
              (format nil "~a could not be run: ~a. Install Semgrep (https://semgrep.dev/docs/getting-started/quickstart: pipx install semgrep, brew install semgrep, or python3 -m pip install semgrep), or set the semgrep section's command to the binary's absolute path."
                      (first argv) condition)
              127))))

(defun call-with-run-folder (function)
  "FUNCTION called with a fresh folder of this run's own (mode 0700),
removed with everything in it when FUNCTION returns or unwinds."
  (let ((folder (uiop:ensure-directory-pathname
                 (format nil "~anodecode-semgrep-~36r"
                         (uiop:native-namestring (uiop:temporary-directory))
                         (random (expt 36 12) (make-random-state t))))))
    (ensure-directories-exist folder :mode #o700)
    (unwind-protect (funcall function folder)
      (ignore-errors (uiop:delete-directory-tree folder :validate t :if-does-not-exist :ignore)))))

(defmacro with-run-folder ((folder) &body body)
  "BODY with FOLDER bound to a fresh run folder, removed afterwards."
  `(call-with-run-folder (lambda (,folder) ,@body)))

;;; --- the values a call carries ---------------------------------------------

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun control-p (text)
  "True when TEXT holds a control character (a newline, a tab, a NUL...)."
  (find-if (lambda (c) (or (< (char-code c) 32) (= (char-code c) 127))) text))

(defun value (text what)
  "TEXT trimmed, refused when it is empty, opens with a dash, which Semgrep
would read as a flag of its own, or holds a control character."
  (when (blank-p text)
    (fail "~a is empty" what))
  (let ((text (nlk:trimmed text)))
    (when (char= #\- (char text 0))
      (fail "~a may not start with a dash, got ~s" what text))
    (when (control-p text)
      (fail "~a may not hold a control character (newline, tab...), got ~s" what text))
    text))

(defun absolute (path &key (what "path"))
  "PATH with ~ read against the operator's home, refused unless it is
absolute and names a file or folder that exists: Semgrep resolves a relative
one against its own working directory, which is not the project the model
means."
  (let* ((written (value path what))
         (expanded (if (uiop:string-prefix-p "~" written)
                       (uiop:native-namestring (nlk:expand-home written))
                       written))
         (text (or (let ((trimmed (string-right-trim "/" expanded)))
                     (and (plusp (length trimmed)) trimmed))
                   expanded)))
    (unless (char= #\/ (char text 0))
      (fail "~a must be an absolute path, got ~s: run (sh \"pwd\") in the project and pass what it answers"
            what path))
    (unless (or (probe-file text) (uiop:directory-exists-p text))
      (fail "~a ~a does not exist" what text))
    text))

(defun strings (items what)
  "ITEMS, an array member's values, as trimmed non-empty strings, each
refused as VALUE refuses one."
  (mapcar (lambda (item) (value item what))
          (remove-if #'blank-p (coerce (or items '()) 'list))))

(defun repeated (flag items)
  "FLAG=ITEM once per item: Semgrep takes these flags again for each value."
  (mapcar (lambda (item) (format nil "~a=~a" flag item)) items))

(defun number-option (flag number)
  "FLAG=NUMBER as one argument when NUMBER is an integer, else nothing."
  (and (integerp number) (list (format nil "~a=~d" flag number))))

(defun switch (flag on)
  "FLAG when ON is true, else nothing."
  (and (eq on t) (list flag)))

(defun bounded (named section what &key (allow-zero nil))
  "NAMED when the call gave one no larger than SECTION, the section's own
value (when SECTION is positive), else SECTION; a larger one is refused,
since the section's is the operator's ceiling. SECTION 0 sets no ceiling.
NIL when neither names one."
  (cond ((null named) (and (plusp section) section))
        ((not (and (integerp named) (if allow-zero (>= named 0) (plusp named))))
         (fail "~a must be a ~:[positive~;non-negative~] integer, got ~s" what allow-zero named))
        ((and (plusp section) (> named section))
         (fail "~a ~d is above the semgrep section's ceiling of ~d; ask the operator to raise it" what named section))
        (t named)))

;;; --- what a tool answers --------------------------------------------------

(defun secrets ()
  "What no answer may carry: a SEMGREP_APP_TOKEN in this process's
environment, whether or not the section lets runs use it."
  (let ((token (uiop:getenv "SEMGREP_APP_TOKEN")))
    (and (stringp token) (plusp (length (nlk:trimmed token))) (list (nlk:trimmed token)))))

(defun scrub (text &optional (secrets (secrets)))
  "TEXT with every one of SECRETS (strings of three characters or more)
replaced by [redacted], in one pass: at each step the earliest match, the
longest at one place, is replaced and the search resumes past it. An earlier
scrub's own [redacted] is one more candidate, copied as it stands, so a
secret that [redacted] contains can neither loop nor mangle one, and
scrubbing a scrubbed text changes nothing."
  (let ((text (or text ""))
        (secrets (remove-if-not (lambda (secret) (and (stringp secret) (>= (length secret) 3))) secrets)))
    (if (null secrets)
        text
        (with-output-to-string (stream)
          (loop with start = 0
                do (let ((best nil) (best-secret nil))
                     (dolist (secret (cons "[redacted]" secrets))
                       (let ((at (search secret text :start2 start)))
                         (when (and at (or (null best) (< at best)
                                           (and (= at best) (> (length secret) (length best-secret)))))
                           (setf best at best-secret secret))))
                     (write-string text stream :start start :end (or best (length text)))
                     (unless best (return))
                     (write-string "[redacted]" stream)
                     (setf start (+ best (length best-secret)))))))))

(defparameter +exit-words+
  '((1 . "findings") (2 . "fatal error") (3 . "invalid target code") (4 . "invalid pattern")
    (5 . "unparseable rule YAML") (7 . "missing configuration") (8 . "invalid language")
    (13 . "invalid Semgrep login token") (127 . "Semgrep could not be run here"))
  "What Semgrep's documented exit codes mean.")

(defun status-line (status)
  "How one run ended, in a line."
  (cond ((eq status :timeout)
         (format nil "the run passed timeout_seconds (~d s) and its process tree was killed"
                 (setting :timeout-seconds)))
        ((eql status 0) "exit 0 (ok)")
        (t (format nil "exit ~a (~a)" status
                   (or (cdr (assoc status +exit-words+)) "the run failed")))))

(defun clip (text limit)
  "TEXT cut to LIMIT characters, saying so when it was."
  (cond ((not (stringp text)) "")
        ((<= (length text) limit) text)
        (t (format nil "~a~%... cut at ~d of ~d characters (the semgrep section's max_output_chars); narrow the scan, or raise it"
                   (subseq text 0 limit) limit (length text)))))

(defun shown-argv (argv folder)
  "ARGV as an answer shows it, the run folder's path written as <run folder>."
  (let ((prefix (and folder (uiop:native-namestring folder))))
    (mapcar (lambda (word)
              (let ((at (and prefix (search prefix word))))
                (if at
                    (concatenate 'string (subseq word 0 at) "<run folder>/" (subseq word (+ at (length prefix))))
                    word)))
            argv)))

(defun answer (argv status &key body err note folder)
  "The one string a tool answers: NOTE, the command, how it ended, BODY
(what the tool makes of the run, or Semgrep's own words), then ERR when it
is given. Every part is scrubbed whole before it is clipped, so a secret the
cut would split is gone before the cut is made."
  (let ((limit (setting :max-output-chars))
        (body (scrub (or body "")))
        (err (scrub (nlk:trimmed (or err "")))))
    (with-output-to-string (stream)
      (when note (format stream "~a~%" (scrub note)))
      (format stream "$ ~{~a~^ ~}~%~a~%" (mapcar #'scrub (shown-argv argv folder)) (status-line status))
      (if (plusp (length (nlk:trimmed body)))
          (format stream "~a~%" (clip (string-right-trim '(#\Newline #\Space) body) limit))
          (format stream "(no output)~%"))
      (when (plusp (length err))
        (format stream "stderr: ~a~%" (clip err (min limit 4000)))))))
