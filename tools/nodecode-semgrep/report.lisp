;;;; report.lisp --- Semgrep's JSON results, read down to one line per finding.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; semgrep scan --json writes one document: {version, results: [{check_id,
;;;; path, start, end, extra: {message, severity, metadata, lines, fix,
;;;; metavars}}], errors, paths: {scanned}}. A tool answers a summary line,
;;;; then each finding worst first, one line each, up to the section's
;;;; max_findings, then the run's errors.
;;;;
;;;; What a finding never shows is the code it matched. extra.lines (the
;;;; matched source), extra.fix (a rewrite of it) and extra.metavars (the
;;;; values bound to the rule's metavariables) are never read. Nor is
;;;; extra.message: Semgrep fills a rule's $METAVARIABLES into it with the
;;;; matched text, so a rule saying "Hard-coded token $V" answers with the
;;;; token itself, and without a login the metavariable values are not in
;;;; the JSON to scrub out. The message shown is the rule's own text, as the
;;;; rule wrote it, read from the SARIF copy of the same run (each rule's
;;;; fullDescription), its $METAVARIABLES left unfilled; a rule whose text
;;;; did not come back is shown without one. An error about a scanned file
;;;; names the file and line, never its message, which may quote the code.

(in-package #:nodecode-semgrep)

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun text (object &rest keys)
  "The value at KEYS as a one-line string, or NIL when there is none."
  (let ((value (apply #'field object keys)))
    (cond ((and (stringp value) (plusp (length (nlk:trimmed value))))
           (nlk:one-line value))
          ((realp value) (princ-to-string value))
          (t nil))))

(defun items (object &rest keys)
  "The JSON value at KEYS as a list: an array's members, a lone string as
a list of one, else empty."
  (let ((value (apply #'field object keys)))
    (cond ((stringp value) (list value))
          ((vectorp value) (coerce value 'list))
          (t '()))))

(defun brief (text &optional (limit 300))
  "TEXT on one line, scrubbed, then cut at LIMIT characters."
  (and text (nlk:clip (scrub (nlk:one-line text)) limit)))

(defun decoded (text)
  "TEXT decoded as a JSON object, or NIL when it is none."
  (let ((object (and (stringp text) (plusp (length (nlk:trimmed text)))
                     (handler-case (nlk:decode-json (nlk:trimmed text)) (error () nil)))))
    (and (hash-table-p object) object)))

;;; --- the rules' own words -------------------------------------------------

(defun rule-texts (sarif)
  "A table of rule id => the rule's message as the rule wrote it, read
from SARIF, the text of the run's --sarif-output file (or NIL): each rule's
fullDescription. Empty when there is none to read."
  (let ((table (make-hash-table :test #'equal))
        (document (decoded sarif)))
    (dolist (run (items document "runs") table)
      (dolist (rule (items run "tool" "driver" "rules"))
        (let ((id (text rule "id"))
              (words (text rule "fullDescription" "text")))
          (when (and id words)
            (setf (gethash id table) words)))))))

(defun read-text-file (path)
  "The text of the file at PATH, or NIL when it cannot be read."
  (and path (probe-file path)
       (handler-case (uiop:read-file-string path :external-format :utf-8)
         (error () nil))))

;;; --- severities -------------------------------------------------------------

(defparameter +ranks+
  '(("CRITICAL" . 5) ("ERROR" . 4) ("HIGH" . 4) ("WARNING" . 3) ("MEDIUM" . 3)
    ("INFO" . 2) ("LOW" . 2))
  "Semgrep's severities and their weight: its classic ERROR, WARNING and
INFO beside the newer CRITICAL, HIGH, MEDIUM and LOW. Anything else
(EXPERIMENT, INVENTORY...) weighs 1.")

(defparameter +floors+ '(("low" . 0) ("medium" . 3) ("high" . 4) ("critical" . 5))
  "The floors a call or the section may name, and the weight each keeps:
low keeps everything.")

(defun weight (severity)
  "SEVERITY's weight in +RANKS+, 1 for one it does not name."
  (or (cdr (assoc (string-upcase (or severity "")) +ranks+ :test #'string=)) 1))

(defun floor-weight (floor)
  "FLOOR's weight, refused when it is not a floor of +FLOORS+."
  (or (cdr (assoc (string-downcase (nlk:trimmed (or floor ""))) +floors+ :test #'string=))
      (fail "severity takes ~{~a~^, ~}; ~s is none of them" (mapcar #'car +floors+) floor)))

(defun severity-of (result)
  "RESULT's severity, upper case, UNKNOWN when it carries none."
  (string-upcase (or (text result "extra" "severity") "UNKNOWN")))

;;; --- one finding ------------------------------------------------------------

(defun before-colon (text)
  "TEXT up to its first colon, trimmed: CWE-798 of \"CWE-798: Use of...\"."
  (nlk:trimmed (subseq text 0 (or (position #\: text) (length text)))))

(defun before-dash (text)
  "TEXT up to its first \" - \", trimmed: A07:2021 of \"A07:2021 - ...\"."
  (nlk:trimmed (subseq text 0 (or (search " - " text) (length text)))))

(defun classes (result)
  "RESULT's CWE and OWASP classes, short, as one string, or NIL."
  (let ((tags (append (mapcar #'before-colon (remove-if-not #'stringp (items result "extra" "metadata" "cwe")))
                      (mapcar (lambda (owasp) (format nil "OWASP ~a" (before-dash owasp)))
                              (remove-if-not #'stringp (items result "extra" "metadata" "owasp"))))))
    (and tags (format nil "[~{~a~^; ~}]" (remove-duplicates tags :test #'string= :from-end t)))))

(defun finding-line (result texts)
  "RESULT as one line: severity, rule id, path:line, the rule's own message
from TEXTS (never the message Semgrep filled with matched code), classes."
  (let* ((rule (or (text result "check_id") "?"))
         (words (gethash rule texts)))
    (format nil "~a ~a ~a:~a ~a~@[ ~a~]"
            (severity-of result) rule
            (or (text result "path") "?") (or (text result "start" "line") "?")
            (if words (brief words) "(rule text not returned; the message Semgrep filled with the matched code is not shown)")
            (classes result))))

(defun worst-first (results)
  "RESULTS sorted worst severity first, then by path and line."
  (stable-sort (copy-list results)
               (lambda (a b)
                 (let ((wa (weight (severity-of a))) (wb (weight (severity-of b))))
                   (or (> wa wb)
                       (and (= wa wb)
                            (let ((pa (or (text a "path") "")) (pb (or (text b "path") "")))
                              (or (string< pa pb)
                                  (and (string= pa pb)
                                       (< (or (field a "start" "line") 0) (or (field b "start" "line") 0)))))))))))

;;; --- errors -----------------------------------------------------------------

(defun error-type (entry)
  "ENTRY's error type: a string, or the first member of the array newer
Semgreps write."
  (let ((type (field entry "type")))
    (cond ((stringp type) (nlk:one-line type))
          ((and (vectorp type) (plusp (length type)) (stringp (aref type 0))) (aref type 0))
          (t "error"))))

(defparameter +rule-error-words+ '("rule" "pattern" "yaml" "schema" "language" "config")
  "An error type holding one of these, compared without case, is about the
rules or the config rather than a scanned file.")

(defun rule-error-p (entry)
  "True when ENTRY's type says it is about a rule or the config (a pattern
parse error, an invalid rule schema, a YAML error), not a scanned file."
  (let ((type (error-type entry)))
    (some (lambda (word) (search word type :test #'char-equal)) +rule-error-words+)))

(defun error-line (entry)
  "ENTRY, one of Semgrep's errors, as a line. An error about a scanned file
names the file and line but never carries its message, which can quote the
scanned code; an error about a rule or a config carries its message. A file
error may name its file only in its first span, so an error with a path, or
with a span's file and a type that is not about rules, counts as a file
error: a type the cell does not know is treated as one, and its message
kept out."
  (let* ((span (first (items entry "spans")))
         (span-file (text span "file"))
         (path (or (text entry "path") (and span-file (not (rule-error-p entry)) span-file)))
         (line (text span "start" "line"))
         (rule (text entry "rule_id")))
    (if path
        (format nil "- ~a ~a~@[ (rule ~a)~] in ~a~@[:~a~]"
                (or (text entry "level") "error") (error-type entry) rule path line)
        (format nil "- ~a ~a~@[ (rule ~a)~]: ~a"
                (or (text entry "level") "error") (error-type entry) rule
                (or (brief (text entry "message")) "no message")))))

(defun error-lines (document)
  "DOCUMENT's errors as lines under a heading, or NIL when there are none."
  (let ((errors (items document "errors")))
    (and errors
         (format nil "~d error~:p:~%~{~a~^~%~}" (length errors) (mapcar #'error-line errors)))))

;;; --- the whole report -------------------------------------------------------

(defun counts (results)
  "RESULTS counted by severity, worst first, as \"2 ERROR, 1 WARNING\"."
  (let ((seen '()))
    (dolist (result results)
      (let* ((severity (severity-of result))
             (cell (assoc severity seen :test #'string=)))
        (if cell (incf (cdr cell)) (push (cons severity 1) seen))))
    (format nil "~{~a~^, ~}"
            (mapcar (lambda (cell) (format nil "~d ~a" (cdr cell) (car cell)))
                    (stable-sort (nreverse seen) #'> :key (lambda (cell) (weight (car cell))))))))

(defun scan-report (document sarif floor limit)
  "What a scan answers out of DOCUMENT, Semgrep's decoded JSON: a summary
line, the findings at or above FLOOR worst first (at most LIMIT lines), each
with its rule's own text read from SARIF, then the errors."
  (let* ((texts (rule-texts sarif))
         (all (items document "results"))
         (kept (worst-first (remove-if (lambda (result) (< (weight (severity-of result)) (floor-weight floor)))
                                       all)))
         (dropped (- (length all) (length kept)))
         (files (length (remove-duplicates (mapcar (lambda (r) (text r "path")) kept) :test #'equal)))
         (scanned (length (items document "paths" "scanned"))))
    (with-output-to-string (stream)
      (if kept
          (format stream "~d finding~:p (~a) in ~d file~:p; ~d file~:p scanned"
                  (length kept) (counts kept) files scanned)
          (format stream "no findings; ~d file~:p scanned" scanned))
      (when (plusp dropped)
        (format stream "; ~d below the ~a floor left out" dropped (string-downcase floor)))
      (when (> (length kept) limit)
        (format stream "; the first ~d shown (max_findings)" limit))
      (terpri stream)
      (loop for result in kept
            repeat limit
            do (format stream "~a~%" (finding-line result texts)))
      (let ((errors (error-lines document)))
        (when errors (format stream "~a~%" errors))))))

(defun validate-report (document status)
  "What semgrep_validate answers out of DOCUMENT (or NIL when Semgrep wrote
no JSON) and STATUS."
  (let ((errors (and document (error-lines document))))
    (cond (errors errors)
          ((eql status 0) "valid: Semgrep found no problem in the rules")
          (t nil))))
