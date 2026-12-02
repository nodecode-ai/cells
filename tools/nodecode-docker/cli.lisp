;;;; cli.lisp --- running the docker CLI, and the words around one run.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every tool builds one docker command line from a fixed read-only verb
;;;; (ps, logs, inspect, stats, images, compose ls, compose ps, version) and
;;;; hands it to *RUN*; the default runs it under NLK:RUN-BOUNDED, its whole
;;;; process tree killed past timeout_seconds. A test binds *RUN* to a stub
;;;; that records the argv and answers the output it chose, so no test needs
;;;; Docker. No tool can name another verb: exec, run, rm, stop, cp and the
;;;; rest are not reachable from a call.
;;;;
;;;; Every value a call carries rides its flag as one argument, --flag=VALUE,
;;;; and names, references and filters are checked against Docker's own
;;;; grammar first, so no value can open with a dash and become a flag.

(in-package #:nodecode-docker)

(defparameter *run* 'run-cli
  "How a tool runs docker: (funcall *RUN* ARGV ENVIRONMENT) => (values
STDOUT STDERR STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-cli (argv environment)
  "Run ARGV under ENVIRONMENT to completion or the section's
timeout_seconds, whichever comes first => (values STDOUT STDERR STATUS)."
  (handler-case (nlk:run-bounded argv :seconds (setting :timeout-seconds) :environment environment)
    (error (condition)
      ;; A CLI that is not installed is an ordinary first state of this
      ;; cell, so it is words the model can act on, with a shell's status.
      (values nil
              (format nil "~a could not be run: ~a. Install the Docker CLI (https://docs.docker.com/engine/install/), or set the docker section's command to the binary's absolute path."
                      (first argv) condition)
              127))))

(defun docker-argv (&rest words)
  "The command line for WORDS: the section's command, its context when one
is set, then WORDS (lists among them spliced, NILs dropped)."
  (let ((context (nlk:trimmed (or (setting :context) ""))))
    (append (setting :command)
            (and (plusp (length context)) (list (format nil "--context=~a" context)))
            (loop for word in words
                  append (cond ((null word) nil)
                               ((listp word) (remove nil word))
                               (t (list word)))))))

(defun environment ()
  "What the run's environment lays over this process's: DOCKER_HOST when the
section sets host."
  (let ((host (nlk:trimmed (or (setting :host) ""))))
    (and (plusp (length host)) (list (format nil "DOCKER_HOST=~a" host)))))

;;; --- the values a call carries ---------------------------------------------

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun ascii-alnum-p (c)
  "True for an ASCII letter or digit."
  (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)))

(defun object-name (value what)
  "VALUE, a container, volume or network name or id as Docker forms one
(a letter or digit, then letters, digits, _ . -), trimmed; anything else,
a dash-led value among them, is refused."
  (let ((text (nlk:trimmed (or value ""))))
    (unless (and (plusp (length text)) (<= (length text) 256)
                 (ascii-alnum-p (char text 0))
                 (every (lambda (c) (or (ascii-alnum-p c) (find c "_.-"))) text))
      (fail "~a must be a name or id like web-1 or 3f2a9c1b0d4e (a letter or digit, then letters, digits, _ . -), got ~s"
            what value))
    text))

(defun image-reference (value what)
  "VALUE, an image reference (repository[:tag][@digest]) or id, trimmed;
refused unless it opens with a letter or digit and holds only what a
reference may: letters, digits, _ . - / : @."
  (let ((text (nlk:trimmed (or value ""))))
    (unless (and (plusp (length text)) (<= (length text) 512)
                 (ascii-alnum-p (char text 0))
                 (every (lambda (c) (or (ascii-alnum-p c) (find c "_.-/:@"))) text))
      (fail "~a must be an image reference like nginx:1.27 or ghcr.io/org/app@sha256:..., or an image id, got ~s"
            what value))
    text))

(defun project-name (value)
  "VALUE, a compose project name (lowercase letters, digits, _ and -,
opening with a letter or digit), trimmed; anything else is refused."
  (let ((text (nlk:trimmed (or value ""))))
    (unless (and (plusp (length text)) (<= (length text) 128)
                 (or (char<= #\a (char text 0) #\z) (char<= #\0 (char text 0) #\9))
                 (every (lambda (c) (or (char<= #\a c #\z) (char<= #\0 c #\9) (find c "_-"))) text))
      (fail "project must be a compose project name like shop or my_app-2 (lowercase letters, digits, _ and -), got ~s" value))
    text))

(defun time-value (value what)
  "VALUE, a Docker time: a relative duration like 10m or 1h30m, a Unix
timestamp, or an RFC 3339 date-time; NIL when the call left it out."
  (unless (blank-p value)
    (let ((text (nlk:trimmed value)))
      (unless (and (<= (length text) 40)
                   (ascii-alnum-p (char text 0))
                   (every (lambda (c) (or (ascii-alnum-p c) (find c ":.+-"))) text))
        (fail "~a must be a duration like 10m or 2h, a Unix timestamp, or a date-time like 2026-01-31T12:00:00Z, got ~s" what value))
      text)))

(defun filters (items allowed what)
  "ITEMS, KEY=VALUE strings, as --filter=KEY=VALUE arguments; KEY must be
one of ALLOWED and VALUE must be plain (letters, digits, _ . - / : @ = *)."
  (loop for item in (remove-if #'blank-p (coerce (or items '()) 'list))
        for text = (nlk:trimmed item)
        for equals = (position #\= text)
        for key = (and equals (string-downcase (subseq text 0 equals)))
        for value = (and equals (subseq text (1+ equals)))
        do (unless (and key (member key allowed :test #'string=))
             (fail "each of ~a must be KEY=VALUE with KEY one of ~{~a~^, ~}, got ~s" what allowed item))
           (unless (and (plusp (length value)) (<= (length value) 256)
                        (ascii-alnum-p (char value 0))
                        (every (lambda (c) (or (ascii-alnum-p c) (find c "_.-/:@=*"))) value))
             (fail "the value in ~a filter ~s must open with a letter or digit and hold only letters, digits, _ . - / : @ = *" what item))
        collect (format nil "--filter=~a=~a" key value)))

(defun ceiling-of (named section what)
  "NAMED when the call gave a positive integer no larger than SECTION, the
operator's ceiling; NIL when the call gave none; a larger one is refused."
  (cond ((null named) nil)
        ((not (and (integerp named) (plusp named)))
         (fail "~a must be a positive integer, got ~s" what named))
        ((> named section)
         (fail "~a ~d is above the docker section's ceiling of ~d; ask the operator to raise it" what named section))
        (t named)))

;;; --- what a tool answers --------------------------------------------------

(defun scrub (text secrets)
  "TEXT with every one of SECRETS (strings of four characters or more)
replaced by [redacted], in one pass: at each step the earliest match, the
longest at a tie, is replaced and the search resumes past it, so a
replacement is never searched again and a secret that [redacted] itself
contains can neither loop nor mangle one."
  (let ((text (or text ""))
        (secrets (sort (remove-duplicates (remove-if-not (lambda (s) (and (stringp s) (>= (length s) 4))) secrets)
                                          :test #'equal)
                       #'> :key #'length)))
    (if (null secrets)
        text
        (with-output-to-string (stream)
          (loop with start = 0
                for (at . secret) = (let ((best nil))
                                      (dolist (secret secrets best)
                                        (let ((at (search secret text :start2 start)))
                                          (when (and at (or (null best) (< at (car best))))
                                            (setf best (cons at secret))))))
                do (write-string text stream :start start :end (or at (length text)))
                while at
                do (write-string "[redacted]" stream)
                   (setf start (+ at (length secret))))))))

(defun status-line (status)
  "How one run ended, in a line."
  (cond ((eq status :timeout)
         (format nil "the run passed timeout_seconds (~d s) and its process tree was killed"
                 (setting :timeout-seconds)))
        ((eql status 0) "exit 0 (ok)")
        ((eql status 127) "exit 127 (docker could not be run here)")
        (t (format nil "exit ~a (the command failed)" status))))

(defun hint (err)
  "Words for what a failed run's ERR says is wrong with the daemon, or NIL."
  (let ((err (or err "")))
    (cond ((search "permission denied" err :test #'char-equal)
           "the daemon's socket refused this user: add the user to the docker group (then log in again), or set the docker section's context or host to a daemon this user may read.")
          ((or (search "Cannot connect to the Docker daemon" err) (search "Is the docker daemon running" err)
               (search "error during connect" err))
           "no Docker daemon answered: start it (systemctl start docker, or Docker Desktop), or set the docker section's context or host to one that runs.")
          ((search "context not found" err :test #'char-equal)
           "the docker section's context names no context of this CLI: docker context ls lists them.")
          (t nil))))

(defun clip (text limit)
  "TEXT cut to LIMIT characters, saying so when it was."
  (cond ((not (stringp text)) "")
        ((<= (length text) limit) text)
        (t (format nil "~a~%... cut at ~d of ~d characters (the docker section's max_output_chars); narrow the call, or raise it"
                   (subseq text 0 limit) limit (length text)))))

(defun answer (argv out err status &key report note secrets)
  "The one string a tool answers: NOTE, the command, how it ended, what
REPORT makes of what docker wrote, then what it complained about, with a
hint when the daemon is the trouble; every one of SECRETS and every
credential REDACT-TEXT knows is redacted from all of it."
  (let ((limit (setting :max-output-chars))
        (out (or out ""))
        (err (nlk:trimmed (or err ""))))
    ;; every part is redacted and scrubbed whole before it is clipped, so a
    ;; secret the cut would split is gone before the cut is made
    (with-output-to-string (stream)
      (when note (format stream "~a~%" (scrub note secrets)))
      (format stream "$ ~{~a~^ ~}~%~a~%" (mapcar (lambda (word) (scrub word secrets)) argv) (status-line status))
      (let ((body (scrub (if (and report (eql status 0) (plusp (length (nlk:trimmed out))))
                             (funcall report out)
                             (redact-text out))
                         secrets)))
        (if (plusp (length (nlk:trimmed body)))
            (format stream "~a~%" (clip (string-right-trim '(#\Newline #\Space) body) limit))
            (format stream "(no output)~%")))
      (when (plusp (length err))
        (format stream "stderr: ~a~%" (clip (scrub (redact-text err) secrets) (min limit 4000)))
        (let ((hint (and (not (eql status 0)) (hint err))))
          (when hint (format stream "hint: ~a~%" hint)))))))

(defun run-docker (argv &key report note secrets)
  "Run ARGV through *RUN* and answer it as the tool's string."
  (multiple-value-bind (out err status) (funcall *run* argv (environment))
    (answer argv out err status :report report :note note :secrets secrets)))

(defun json-lines (text)
  "Every value in TEXT that is a JSON object, decoded, in order: one object
per line, or one JSON array of objects (what older compose prints); the
rest is skipped."
  (let ((trimmed (nlk:trimmed (or text ""))))
    (if (and (plusp (length trimmed)) (char= #\[ (char trimmed 0)))
        (let ((array (handler-case (nlk:decode-json trimmed) (error () nil))))
          (and (vectorp array) (remove-if-not #'hash-table-p (coerce array 'list))))
        (loop for line in (uiop:split-string trimmed :separator '(#\Newline))
              for text = (nlk:trimmed line)
              for object = (and (plusp (length text)) (char= #\{ (char text 0))
                                (handler-case (nlk:decode-json text) (error () nil)))
              when (hash-table-p object) collect object))))

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun text (object &rest keys)
  "The value at KEYS as a one-line string, or NIL when there is none."
  (let ((found (apply #'field object keys)))
    (cond ((and (stringp found) (plusp (length (nlk:trimmed found)))) (nlk:one-line found))
          ((realp found) (princ-to-string found))
          (t nil))))
