;;;; cli.lisp --- running the Trivy CLI, and the words around one run.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every tool builds one Trivy command line and hands it to *RUN*; the
;;;; default runs it under NLK:RUN-BOUNDED, its whole process tree killed
;;;; past timeout_seconds. A test binds *RUN* to a stub that records the argv
;;;; and answers the output it chose, so no test needs Trivy, its database or
;;;; the network.
;;;;
;;;; Every value a call carries rides its flag as one argument, --flag=VALUE,
;;;; and a positional target may not open with a dash: nothing the model
;;;; writes can turn into a flag of its own.

(in-package #:nodecode-trivy)

(defparameter +environment+
  '("TRIVY_DISABLE_TELEMETRY=true" "TRIVY_SKIP_VERSION_CHECK=true" "TRIVY_NO_PROGRESS=true")
  "Laid over this process's environment for every run: no usage telemetry,
no version check against Trivy's servers, no progress bar. Environment rather
than flags, so an older Trivy that knows none of them still runs.")

(defparameter *run* 'run-cli
  "How a tool runs Trivy: (funcall *RUN* ARGV) => (values STDOUT STDERR
STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-cli (argv)
  "Run ARGV to completion or the section's timeout_seconds, whichever comes
first => (values STDOUT STDERR STATUS)."
  (handler-case (nlk:run-bounded argv :seconds (setting :timeout-seconds)
                                      :environment +environment+)
    (error (condition)
      ;; A CLI that is not installed is the ordinary first state of this
      ;; cell, so it is words the model can act on, with a shell's status.
      (values nil
              (format nil "~a could not be run: ~a. Install Trivy (https://trivy.dev/latest/getting-started/installation/), or set the trivy section's command to the binary's absolute path."
                      (first argv) condition)
              127))))

;;; --- the values a call carries ---------------------------------------------

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun positional (value what)
  "VALUE trimmed, refused when it is empty or opens with a dash, which Trivy
would read as a flag."
  (when (blank-p value)
    (fail "~a is empty" what))
  (let ((text (nlk:trimmed value)))
    (when (char= #\- (char text 0))
      (fail "~a may not start with a dash, got ~s" what value))
    text))

(defun absolute (path &key (what "path"))
  "PATH with ~ read against the operator's home, refused unless it is
absolute: Trivy resolves a relative one against its own working directory,
which is not the project the model means."
  (let* ((written (nlk:trimmed (or path "")))
         (expanded (if (uiop:string-prefix-p "~" written)
                       (uiop:native-namestring (nlk:expand-home written))
                       written))
         (text (or (let ((trimmed (string-right-trim "/" expanded)))
                     (and (plusp (length trimmed)) trimmed))
                   expanded)))
    (unless (and (plusp (length text)) (char= #\/ (char text 0)))
      (fail "~a must be an absolute path, got ~s: run (sh \"pwd\") in the project and pass what it answers"
            what path))
    text))

(defun strings (value what &optional allowed)
  "VALUE, an array member's items, as trimmed non-empty strings; with ALLOWED
each one must be among them, compared without case, and is answered lower."
  (let ((items (remove-if #'blank-p (coerce (or value '()) 'list))))
    (dolist (item items)
      (when (char= #\- (char (nlk:trimmed item) 0))
        (fail "~a may not hold a value starting with a dash, got ~s" what item))
      (when (and allowed (not (member (nlk:trimmed item) allowed :test #'string-equal)))
        (fail "~a takes ~{~a~^, ~}; ~s is none of them" what allowed item)))
    (mapcar (lambda (item) (if allowed (string-downcase (nlk:trimmed item)) (nlk:trimmed item)))
            items)))

(defun option (flag value)
  "FLAG=VALUE as one argument when VALUE is a non-empty string, else nothing;
a value that opens with a dash is refused, as a flag passed in its place."
  (unless (blank-p value)
    (let ((value (nlk:trimmed value)))
      (when (char= #\- (char value 0))
        (fail "~a takes a value that does not open with a dash, got ~s" flag value))
      (list (format nil "~a=~a" flag value)))))

(defun switch (flag value)
  "FLAG when VALUE is true, else nothing."
  (and (eq value t) (list flag)))

(defun joined (flag items)
  "FLAG=A,B,C for ITEMS, else nothing."
  (and items (list (format nil "~a=~{~a~^,~}" flag items))))

(defparameter +levels+ '("unknown" "low" "medium" "high" "critical")
  "Trivy's severities, lowest first.")

(defun severity-flags (named)
  "--severity from the floor NAMED, or the section's severity when the call
named none, up to CRITICAL; nothing for unknown, which is every finding."
  (let* ((floor (if (blank-p named) (setting :severity) named))
         (from (position floor +levels+ :test #'string-equal)))
    (unless from
      (fail "severity takes ~{~a~^, ~}; ~s is none of them" +levels+ floor))
    (and (plusp from)
         (list (format nil "--severity=~{~:@(~a~)~^,~}" (subseq +levels+ from))))))

(defun common-flags (format)
  "The flags every run carries: the report FORMAT, quiet logs, and the
section's cache directory when it names one."
  (append (list (format nil "--format=~a" format) "--quiet")
          (let ((dir (setting :cache-dir)))
            (unless (blank-p dir)
              (list (format nil "--cache-dir=~a" (absolute dir :what "the trivy section's cache_dir")))))))

(defun database-flags (skip-update)
  "The flags that keep a scan off the network: the cached databases only
when SKIP-UPDATE or the section's offline says so, and no lookups beside
them when the section is offline."
  (append (and (or (eq skip-update t) (setting :offline))
               (list "--skip-db-update" "--skip-java-db-update"))
          (and (setting :offline) (list "--offline-scan"))))

(defun command-line (subcommand flags &optional target)
  "One Trivy command line: the section's command prefix, SUBCOMMAND, FLAGS,
then TARGET."
  (append (setting :command) (list subcommand) flags (and target (list target))))

;;; --- what a tool answers --------------------------------------------------

(defun status-line (status)
  "How one run ended, in a line."
  (cond ((eq status :timeout)
         (format nil "the run passed timeout_seconds (~d s) and its process tree was killed"
                 (setting :timeout-seconds)))
        ((eql status 0) "exit 0 (ok)")
        ((eql status 127) "exit 127 (Trivy could not be run here)")
        (t (format nil "exit ~a (the scan failed)" status))))

(defun clip (text limit)
  "TEXT cut to LIMIT characters, saying so when it was."
  (cond ((not (stringp text)) "")
        ((<= (length text) limit) text)
        (t (format nil "~a~%... cut at ~d of ~d characters (the trivy section's max_output_chars); narrow the scan, or raise it"
                   (subseq text 0 limit) limit (length text)))))

(defun answer (argv out err status &key report note)
  "The one string a tool answers: NOTE, the command, how it ended, what
REPORT makes of what Trivy wrote, then what Trivy complained about."
  (let ((limit (setting :max-output-chars))
        (out (or out ""))
        (err (nlk:trimmed (or err ""))))
    (with-output-to-string (stream)
      (when note (format stream "~a~%" note))
      (format stream "$ ~{~a~^ ~}~%~a~%" argv (status-line status))
      (let ((body (if (and report (plusp (length (nlk:trimmed out))))
                      (funcall report out)
                      out)))
        (if (plusp (length (nlk:trimmed body)))
            (format stream "~a~%" (clip (string-right-trim '(#\Newline #\Space) body) limit))
            (format stream "(no output)~%")))
      (when (plusp (length err))
        (format stream "stderr: ~a~%" (clip err (min limit 4000)))))))

(defun run-tool (argv &key report note)
  "Run ARGV through *RUN* and answer it as the tool's string."
  (multiple-value-bind (out err status) (funcall *run* argv)
    (answer argv out err status :report report :note note)))
