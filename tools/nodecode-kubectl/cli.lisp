;;;; cli.lisp --- running kubectl, the values a call carries, and the words around one run.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every tool builds one kubectl command line and hands it to *RUN*; the
;;;; default runs it under NLK:RUN-BOUNDED, its whole process tree killed
;;;; past timeout_seconds. A test binds *RUN* to a stub that records the argv
;;;; and answers the output it chose, so no test needs kubectl or a cluster.
;;;;
;;;; Every value a call carries rides its flag as one argument,
;;;; --flag=VALUE, and no value may open with a dash or hold a blank or a
;;;; control character: nothing the model writes can turn into a flag of its
;;;; own. The context and the namespace a run reaches are the section's to
;;;; bound (tools.lisp); the verbs are fixed by the tools, all of them reads.

(in-package #:nodecode-kubectl)

(defparameter *run* 'run-cli
  "How a tool runs kubectl: (funcall *RUN* ARGV) => (values STDOUT STDERR
STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-cli (argv)
  "Run ARGV to completion or the section's timeout_seconds, whichever comes
first => (values STDOUT STDERR STATUS)."
  (handler-case (nlk:run-bounded argv :seconds (setting :timeout-seconds))
    (error (condition)
      ;; A CLI that is not installed is the ordinary first state of this
      ;; cell, so it is words the model can act on, with a shell's status.
      (values nil
              (format nil "~a could not be run: ~a. Install kubectl (https://kubernetes.io/docs/tasks/tools/), or set the kubectl section's command to the binary's absolute path."
                      (first argv) condition)
              127))))

;;; --- the values a call carries ---------------------------------------------

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun value (text what)
  "TEXT trimmed, refused when it opens with a dash, which kubectl would read
as a flag of its own, or holds a blank or a control character."
  (let ((text (nlk:trimmed (if (stringp text) text (princ-to-string text)))))
    (when (and (plusp (length text)) (char= #\- (char text 0)))
      (fail "~a may not start with a dash, got ~s" what text))
    (when (find-if (lambda (c) (or (<= (char-code c) 32) (= (char-code c) 127))) text)
      (fail "~a may not hold blanks or control characters, got ~s" what text))
    text))

(defun option (flag text what)
  "FLAG=TEXT as one argument when TEXT is a non-empty string, else nothing."
  (unless (blank-p text)
    (list (format nil "~a=~a" flag (value text what)))))

(defun array-items (value)
  "VALUE, an array member's decoded value, as a list; empty when absent."
  (cond ((and (vectorp value) (not (stringp value))) (coerce value 'list))
        ((listp value) value)
        (t (list value))))

(defun switch (flag on)
  "FLAG when ON is true, else nothing."
  (and (eq on t) (list flag)))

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

;;; --- what a tool answers --------------------------------------------------

(defparameter +marks+ '("[redacted token]" "[redacted]")
  "What a redaction leaves behind. SCRUB copies one of these whole wherever
it already stands, so a secret that one contains (redacted, redact, red)
cannot eat into it.")

(defun earliest (text start needles)
  "The earliest of NEEDLES in TEXT at or after START, the longest at a tie
=> (values POSITION NEEDLE), or NIL."
  (let ((best nil) (found nil))
    (dolist (needle needles (values best found))
      (let ((at (search needle text :start2 start)))
        (when (and at (or (null best) (< at best)
                          (and (= at best) (> (length needle) (length found)))))
          (setf best at found needle))))))

(defun scrub (text secrets)
  "TEXT with every one of SECRETS (non-empty strings) replaced by
[redacted], in one pass: at each step the earliest match, the longest at a
tie, is replaced and the search resumes past it, so a replacement is never
searched again. A mark already in TEXT (+MARKS+) is copied whole, unless a
longer secret starts where it does, so no secret eats into one."
  (let ((text (or text ""))
        (secrets (sort (remove-duplicates (remove-if-not (lambda (s) (and (stringp s) (plusp (length s)))) secrets)
                                          :test #'equal)
                       #'> :key #'length)))
    (if (null secrets)
        text
        (with-output-to-string (stream)
          (loop with start = 0
                do (multiple-value-bind (at secret) (earliest text start secrets)
                     (multiple-value-bind (mark-at mark) (earliest text start +marks+)
                       (cond ((and mark-at (or (null at) (< mark-at at)
                                               (and (= mark-at at) (>= (length mark) (length secret)))))
                              (write-string text stream :start start :end (+ mark-at (length mark)))
                              (setf start (+ mark-at (length mark))))
                             (at
                              (write-string text stream :start start :end at)
                              (write-string "[redacted]" stream)
                              (setf start (+ at (length secret))))
                             (t
                              (write-string text stream :start start)
                              (loop-finish))))))))))

(defun token-char-p (c)
  "True for a character of a base64url token."
  (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (char= c #\-) (char= c #\_)))

(defun jwt-end (text start)
  "The end of a JSON Web Token at START in TEXT, or NIL when none starts
there: base64url parts joined by dots, the first opening with eyJ, three or
more of them (a signed token; an encrypted one has five), the first and one
other at least four characters. Dots that end the run are punctuation (a
token ending a sentence), not a part, and stay outside it; an unsigned
token (two eyJ parts and a trailing dot) is taken with its dot."
  (when (and (<= (+ start 3) (length text)) (string= "eyJ" text :start2 start :end2 (+ start 3))
             ;; a token starts a word: eyJ inside another token is part of that one
             (or (zerop start) (not (or (token-char-p (char text (1- start))) (char= #\. (char text (1- start)))))))
    (let* ((run-end (or (position-if-not (lambda (c) (or (token-char-p c) (char= c #\.))) text :start start)
                        (length text)))
           (end (1+ (or (position #\. text :start start :end run-end :from-end t :test-not #'char=) start)))
           (parts (uiop:split-string (subseq text start end) :separator ".")))
      (cond ((and (>= (length parts) 3)
                  (>= (length (first parts)) 4)
                  (some (lambda (part) (>= (length part) 4)) (rest parts)))
             end)
            ;; header.payload. - an unsigned token, its empty signature after the dot
            ((and (= (length parts) 2) (< end run-end)
                  (every (lambda (part) (and (>= (length part) 4) (uiop:string-prefix-p "eyJ" part))) parts))
             (1+ end))
            (t nil)))))

(defun blank-char-p (c)
  "True for a space or a tab."
  (or (char= c #\Space) (char= c #\Tab)))

(defun bearer-end (text start)
  "Where the token after a Bearer at START in TEXT ends and starts, past any
number of spaces and tabs => (values END TOKEN-START), or NIL when no token
follows."
  (let ((after (+ start 6)))
    (when (and (< after (length text)) (string-equal "bearer" text :start2 start :end2 after)
               (blank-char-p (char text after)))
      (let ((from (or (position-if-not #'blank-char-p text :start after) (length text))))
        (when (and (< from (length text)) (not (find (char text from) "\"'")) (> (char-code (char text from)) 32))
          (values (or (position-if (lambda (c) (or (<= (char-code c) 32) (find c "\"',;"))) text :start from)
                      (length text))
                  from))))))

(defun redact-tokens (text)
  "TEXT with every JSON Web Token (a service account token is one) and every
Bearer credential replaced: a log line or an error that carries one does not
carry it into the conversation."
  (let ((text (or text "")))
    (with-output-to-string (stream)
      (loop with i = 0
            while (< i (length text))
            do (let ((jwt (jwt-end text i)))
                 (multiple-value-bind (bearer token-start) (and (not jwt) (char-equal (char text i) #\b) (bearer-end text i))
                   (cond (jwt (write-string "[redacted token]" stream) (setf i jwt))
                         ((and bearer (string= "[redacted]" text :start2 token-start :end2 (min (length text) (+ token-start 10))))
                          ;; already redacted: copied as it stands
                          (write-string text stream :start i :end bearer)
                          (setf i bearer))
                         (bearer (write-string text stream :start i :end token-start)
                                 (write-string "[redacted]" stream)
                                 (setf i bearer))
                         (t (write-char (char text i) stream) (incf i)))))))))

(defun status-line (status)
  "How one run ended, in a line."
  (cond ((eq status :timeout)
         (format nil "the run passed timeout_seconds (~d s) and its process tree was killed"
                 (setting :timeout-seconds)))
        ((eql status 0) "exit 0 (ok)")
        ((eql status 127) "exit 127 (kubectl could not be run here)")
        (t (format nil "exit ~a (the run failed)" status))))

(defun clip (text limit)
  "TEXT cut to LIMIT characters, saying so when it was."
  (cond ((not (stringp text)) "")
        ((<= (length text) limit) text)
        (t (format nil "~a~%... cut at ~d of ~d characters (the kubectl section's max_output_chars); narrow the call (a namespace, a selector, a name), or raise it"
                   (subseq text 0 limit) limit (length text)))))

(defun answer (argv out err status &key report note)
  "The one string a tool answers: NOTE, the command, how it ended, what
REPORT makes of what kubectl wrote, then what it complained about. REPORT
answers (values TEXT SECRETS): every one of SECRETS, and every token, is
redacted from all of it, each part whole before it is clipped, so a cut
through a token or a secret cannot leave a piece neither pass recognizes."
  (let* ((limit (setting :max-output-chars))
         (out (or out ""))
         (err (nlk:trimmed (or err "")))
         (secrets '())
         (body (if (and report (plusp (length (nlk:trimmed out))))
                   (multiple-value-bind (text found) (funcall report out)
                     (setf secrets found)
                     text)
                   out)))
    (flet ((clean (text) (redact-tokens (scrub text secrets))))
      (with-output-to-string (stream)
        (when note (format stream "~a~%" (clean note)))
        (format stream "$ ~{~a~^ ~}~%~a~%" (mapcar #'clean argv) (status-line status))
        (let ((body (clean (string-right-trim '(#\Newline #\Space) body))))
          (if (plusp (length (nlk:trimmed body)))
              (format stream "~a~%" (clip body limit))
              (format stream "(no output)~%")))
        (when (plusp (length err))
          (format stream "stderr: ~a~%" (clip (clean err) (min limit 4000))))))))

(defun run-tool (argv &key report note)
  "Run ARGV through *RUN* and answer it as the tool's string."
  (multiple-value-bind (out err status) (funcall *run* argv)
    (answer argv out err status :report report :note note)))
