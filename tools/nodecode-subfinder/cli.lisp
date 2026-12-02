;;;; cli.lisp --- running the subfinder CLI, and the words around one run.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every tool builds one subfinder command line and hands it to *RUN*; the
;;;; default runs it under NLK:RUN-BOUNDED, its whole process tree killed
;;;; past timeout_seconds. A test binds *RUN* to a stub that records the argv
;;;; and answers the output it chose, so no test needs subfinder or the network.
;;;;
;;;; Every value a call carries rides its flag as one argument, -flag=VALUE,
;;;; and no value may open with a dash: nothing the model writes can turn
;;;; into a flag of its own.

(in-package #:nodecode-subfinder)

(defparameter *run* 'run-cli
  "How a tool runs subfinder: (funcall *RUN* ARGV) => (values STDOUT STDERR
STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-cli (argv)
  "Run ARGV to completion or the section's timeout_seconds, whichever comes
first => (values STDOUT STDERR STATUS)."
  (handler-case (nlk:run-bounded argv :seconds (setting :timeout-seconds))
    (error (condition)
      ;; A CLI that is not installed is the ordinary first state of this
      ;; cell, so it is words the model can act on, with a shell's status.
      (values nil
              (format nil "~a could not be run: ~a. Install subfinder (https://github.com/projectdiscovery/subfinder/releases, or go install github.com/projectdiscovery/subfinder/v2/cmd/subfinder@latest), or set the subfinder section's command to the binary's absolute path."
                      (first argv) condition)
              127))))

;;; --- the values a call carries ---------------------------------------------

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun value (text what)
  "TEXT trimmed, refused when it opens with a dash, which subfinder would
read as a flag of its own."
  (let ((text (nlk:trimmed text)))
    (when (and (plusp (length text)) (char= #\- (char text 0)))
      (fail "~a may not start with a dash, got ~s" what text))
    text))

(defun absolute (path &key (what "path"))
  "PATH with ~ read against the operator's home, refused unless it is
absolute and names a file that exists."
  (let* ((written (nlk:trimmed (or path "")))
         (text (if (uiop:string-prefix-p "~" written)
                   (uiop:native-namestring (nlk:expand-home written))
                   written)))
    (unless (and (plusp (length text)) (char= #\/ (char text 0)))
      (fail "~a must be an absolute path, got ~s" what path))
    (unless (probe-file text)
      (fail "~a ~a does not exist" what text))
    text))

(defun strings (items what &optional allowed)
  "ITEMS, an array member's values, as trimmed non-empty strings; with
ALLOWED each one must be among them, compared without case, and is answered
lower."
  (let ((items (remove-if #'blank-p (coerce (or items '()) 'list))))
    (dolist (item items)
      (value item what)
      (when (and allowed (not (member (nlk:trimmed item) allowed :test #'string-equal)))
        (fail "~a takes ~{~a~^, ~}; ~s is none of them" what allowed item)))
    (mapcar (lambda (item) (if allowed (string-downcase (nlk:trimmed item)) (nlk:trimmed item)))
            items)))

(defun option (flag text &optional (what flag))
  "FLAG=TEXT as one argument when TEXT is a non-empty string, else nothing."
  (unless (blank-p text)
    (list (format nil "~a=~a" flag (value text what)))))

(defun number-option (flag number)
  "FLAG=NUMBER as one argument when NUMBER is an integer, else nothing."
  (and (integerp number) (list (format nil "~a=~d" flag number))))

(defun switch (flag on)
  "FLAG when ON is true, else nothing."
  (and (eq on t) (list flag)))

(defun joined (flag items)
  "FLAG=A,B,C for ITEMS, else nothing."
  (and items (list (format nil "~a=~{~a~^,~}" flag items))))

(defun ceiling-of (named section what)
  "NAMED when the call gave a positive integer no larger than SECTION, the
section's own value, else SECTION; a larger one is refused, since the
section's is the operator's ceiling."
  (cond ((null named) section)
        ((not (and (integerp named) (plusp named)))
         (fail "~a must be a positive integer, got ~s" what named))
        ((> named section)
         (fail "~a ~d is above the subfinder section's ceiling of ~d; ask the operator to raise it" what named section))
        (t named)))

;;; --- what a tool answers --------------------------------------------------

(defun scrub (text secrets)
  "TEXT with every one of SECRETS (strings of four characters or more)
replaced by [redacted]. The search resumes past each replacement, so a secret
that [redacted] itself contains cannot loop."
  (let ((text (or text "")))
    (dolist (secret secrets text)
      (when (and (stringp secret) (>= (length secret) 4))
        (setf text (with-output-to-string (stream)
                     (loop with start = 0
                           for at = (search secret text :start2 start)
                           do (write-string text stream :start start :end (or at (length text)))
                           while at
                           do (write-string "[redacted]" stream)
                              (setf start (+ at (length secret))))))))))

(defparameter +public-headers+
  '("host" "accept" "accept-language" "accept-encoding" "content-type" "user-agent" "origin" "referer")
  "Headers whose values carry no credential. Every other header's value is
treated as a secret.")

(defun public-header-p (name value)
  "Whether a header NAME: VALUE may be shown as it is: a header of
+PUBLIC-HEADERS+, or a value that is the word FUZZ alone."
  (or (member (string-downcase (nlk:trimmed name)) +public-headers+ :test #'string=)
      (string= "FUZZ" (nlk:trimmed value))))

(defun shown-argv (argv)
  "ARGV as an answer shows it: every -H=Name: value has its value replaced by
[redacted], whatever its length, unless PUBLIC-HEADER-P says it carries no
secret."
  (mapcar (lambda (word)
            (let ((colon (and (uiop:string-prefix-p "-H=" word) (position #\: word))))
              (if (and colon (not (public-header-p (subseq word 3 colon) (subseq word (1+ colon)))))
                  (format nil "~a: [redacted]" (subseq word 0 colon))
                  word)))
          argv))

(defun status-line (status)
  "How one run ended, in a line."
  (cond ((eq status :timeout)
         (format nil "the run passed timeout_seconds (~d s) and its process tree was killed"
                 (setting :timeout-seconds)))
        ((eql status 0) "exit 0 (ok)")
        ((eql status 127) "exit 127 (subfinder could not be run here)")
        (t (format nil "exit ~a (the run failed)" status))))

(defun clip (text limit)
  "TEXT cut to LIMIT characters, saying so when it was."
  (cond ((not (stringp text)) "")
        ((<= (length text) limit) text)
        (t (format nil "~a~%... cut at ~d of ~d characters (the subfinder section's max_output_chars); narrow the run, or raise it"
                   (subseq text 0 limit) limit (length text)))))

(defun answer (argv out err status &key report note secrets)
  "The one string a tool answers: NOTE, the command, how it ended, what
REPORT makes of what subfinder wrote, then what it complained about; every
one of SECRETS is redacted from all of it."
  (let ((limit (setting :max-output-chars))
        (out (or out ""))
        (err (nlk:trimmed (or err ""))))
    (scrub
     (with-output-to-string (stream)
       (when note (format stream "~a~%" note))
       (format stream "$ ~{~a~^ ~}~%~a~%" (shown-argv argv) (status-line status))
       (let ((body (if (and report (plusp (length (nlk:trimmed out))))
                       (funcall report out)
                       out)))
         (if (plusp (length (nlk:trimmed body)))
             (format stream "~a~%" (clip (string-right-trim '(#\Newline #\Space) body) limit))
             (format stream "(no output)~%")))
       (when (plusp (length err))
         (format stream "stderr: ~a~%" (clip err (min limit 4000)))))
     secrets)))

(defun run-tool (argv &key report note secrets)
  "Run ARGV through *RUN* and answer it as the tool's string."
  (multiple-value-bind (out err status) (funcall *run* argv)
    (answer argv out err status :report report :note note :secrets secrets)))

(defun json-lines (text)
  "Every line of TEXT that is a JSON object, decoded, in order; the rest is
skipped."
  (loop for line in (uiop:split-string text :separator '(#\Newline))
        for trimmed = (nlk:trimmed line)
        for object = (and (plusp (length trimmed)) (char= #\{ (char trimmed 0))
                          (handler-case (nlk:decode-json trimmed) (error () nil)))
        when (hash-table-p object) collect object))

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

(defun items (object &rest keys)
  "The JSON array at KEYS as a list, empty when there is none."
  (let ((found (apply #'field object keys)))
    (if (and (vectorp found) (not (stringp found))) (coerce found 'list) '())))

(defun version-line (out err status)
  "The version a -version run reported, as one line, without the config and
cache folders the same run prints beside it."
  (let* ((all (format nil "~a~%~a" (or out "") (or err "")))
         (plain (with-output-to-string (stream)
                  ;; ANSI colour codes: ESC [ ... m
                  (loop with skip = nil
                        for c across all
                        do (cond (skip (when (alpha-char-p c) (setf skip nil)))
                                 ((char= c (code-char 27)) (setf skip t))
                                 (t (write-char c stream))))))
         (line (find-if (lambda (line) (search "version" line :test (function char-equal)))
                        (uiop:split-string plain :separator '(#\Newline)))))
    (if line
        (nlk:trimmed (if (and (plusp (length (nlk:trimmed line))) (char= #\[ (char (nlk:trimmed line) 0)))
                         (subseq (nlk:trimmed line) (1+ (or (position #\] (nlk:trimmed line)) -1)))
                         line))
        (format nil "no version was reported (~a)" (status-line status)))))
