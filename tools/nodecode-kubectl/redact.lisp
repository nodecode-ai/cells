;;;; redact.lisp --- the credentials that ride objects other than Secrets, taken out.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Secrets themselves are refused before anything runs (tools.lisp). What
;;;; is left are the places a credential sits in other objects:
;;;;   - a container's env[].value, a literal written into a pod spec, in
;;;;     every pod template a workload carries (Deployments, Jobs, CronJobs,
;;;;     custom resources with the same shape);
;;;;   - the kubectl.kubernetes.io/last-applied-configuration annotation, a
;;;;     copy of whatever was last applied, a Secret's data included;
;;;;   - a Secret that still reaches an answer some other way, its data and
;;;;     stringData.
;;;; JSON and YAML answers are read from kubectl's -o json, redacted as data
;;;; and written back out, so the redaction does not depend on how kubectl
;;;; lays text out; describe's text is read by its Environment: blocks, a
;;;; literal value replaced and a reference (a Secret's or ConfigMap's key,
;;;; a field or a resource) kept. Each literal value taken out is also
;;;; scrubbed from the rest of the answer, so the same password written into
;;;; a container's args does not survive beside it.

(in-package #:nodecode-kubectl)

(defparameter +last-applied+ "kubectl.kubernetes.io/last-applied-configuration"
  "The annotation kubectl apply keeps a whole copy of the applied object in.")

(defparameter +mark+ "[redacted]"
  "What a redacted value reads as.")

(defun worth-scrubbing-p (value)
  "Whether VALUE, a literal taken out of one place, is long enough to scrub
from every other place in the answer without wiping ordinary words."
  (and (stringp value) (>= (length value) 8)))

(defun redact-object (value)
  "VALUE, decoded JSON, with every credential the header names replaced in
place => (values VALUE SECRETS), SECRETS the literals taken out."
  (let ((secrets '()))
    (labels ((walk (node)
               (cond ((hash-table-p node)
                      (when (equal "Secret" (gethash "kind" node))
                        (dolist (key '("data" "stringData"))
                          (let ((data (gethash key node)))
                            (when (hash-table-p data)
                              (loop for name being the hash-keys of data using (hash-value v)
                                    do (when (worth-scrubbing-p v) (push v secrets))
                                       (setf (gethash name data) +mark+))))))
                      (let ((env (gethash "env" node)))
                        (when (and (vectorp env) (not (stringp env)))
                          (loop for entry across env
                                when (and (hash-table-p entry) (stringp (gethash "value" entry)))
                                  do (when (worth-scrubbing-p (gethash "value" entry))
                                       (push (gethash "value" entry) secrets))
                                     (setf (gethash "value" entry) +mark+))))
                      (let ((annotations (gethash "annotations" node)))
                        (when (and (hash-table-p annotations) (nth-value 1 (gethash +last-applied+ annotations)))
                          (setf (gethash +last-applied+ annotations) +mark+)))
                      (loop for child being the hash-values of node do (walk child)))
                     ((and (vectorp node) (not (stringp node)))
                      (loop for child across node do (walk child))))))
      (walk value)
      (values value secrets))))

;;; --- YAML out --------------------------------------------------------------

(defun plain-key-p (key)
  "Whether KEY may be written as a bare YAML key."
  (and (plusp (length key))
       (every (lambda (c) (or (alphanumericp c) (find c "_./-"))) key)
       (not (find (char key 0) "-./"))
       (notany (lambda (word) (string-equal key word)) '("y" "n" "yes" "no" "on" "off" "true" "false" "null"))))

(defun yaml-scalar (value)
  "VALUE, a JSON scalar, as YAML: strings in double quotes with JSON's
escapes (a YAML double-quoted scalar reads them the same)."
  (cond ((eq value t) "true")
        ((null value) "false")
        ((eq value :null) "null")
        ((stringp value) (nlk:encode-json-object value))
        (t (nlk:encode-json-object value))))

(defun empty-collection-p (value)
  "True for {} or []."
  (or (and (hash-table-p value) (zerop (hash-table-count value)))
      (and (vectorp value) (not (stringp value)) (zerop (length value)))))

(defun collection-p (value)
  "True for a non-empty object or array."
  (and (or (hash-table-p value) (and (vectorp value) (not (stringp value))))
       (not (empty-collection-p value))))

(defun write-yaml (value stream indent)
  "VALUE, decoded JSON, onto STREAM as block YAML at INDENT spaces."
  (let ((pad (make-string indent :initial-element #\Space)))
    (cond ((hash-table-p value)
           (loop for key being the hash-keys of value using (hash-value child)
                 do (format stream "~a~a:" pad (if (plain-key-p key) key (nlk:encode-json-object key)))
                    (cond ((collection-p child)
                           (terpri stream)
                           (write-yaml child stream (+ indent 2)))
                          ((empty-collection-p child)
                           (format stream " ~a~%" (if (hash-table-p child) "{}" "[]")))
                          (t (format stream " ~a~%" (yaml-scalar child))))))
          ((and (vectorp value) (not (stringp value)))
           (loop for child across value
                 do (cond ((and (hash-table-p child) (collection-p child))
                           (let ((nested (with-output-to-string (s) (write-yaml child s (+ indent 2)))))
                             (format stream "~a- ~a" pad (subseq nested (+ indent 2)))))
                          ((collection-p child)
                           (format stream "~a-~%" pad)
                           (write-yaml child stream (+ indent 2)))
                          ((empty-collection-p child)
                           (format stream "~a- ~a~%" pad (if (hash-table-p child) "{}" "[]")))
                          (t (format stream "~a- ~a~%" pad (yaml-scalar child))))))
          (t (format stream "~a~a~%" pad (yaml-scalar value))))))

(defun yaml-text (value)
  "VALUE, decoded JSON, as a YAML document."
  (with-output-to-string (stream) (write-yaml value stream 0)))

(defun structured-report (format)
  "A report for kubectl's -o json output, answered as FORMAT (:json or
:yaml) once redacted. Output that is not JSON is withheld, never shown raw:
it could not be redacted."
  (lambda (out)
    (let ((object (handler-case (nlk:decode-json out) (error () nil))))
      (if (or (hash-table-p object) (and (vectorp object) (not (stringp object))))
          (multiple-value-bind (redacted secrets) (redact-object object)
            (values (if (eq format :yaml) (yaml-text redacted) (nlk:pretty-json redacted)) secrets))
          (values (format nil "(kubectl's output was not JSON, so it could not be redacted and is withheld: ~d characters)" (length out))
                  '())))))

;;; --- describe's text -------------------------------------------------------

(defun indentation (line)
  "How many spaces LINE opens with."
  (or (position #\Space line :test-not #'char=) (length line)))

(defun reference-p (value)
  "Whether VALUE, as describe prints an environment variable, names where
the value comes from rather than holding it: a Secret's or ConfigMap's key,
a field of the pod, or a resource of the container."
  (let ((value (nlk:trimmed value)))
    (or (zerop (length value))
        (uiop:string-prefix-p "<set to the key " value)
        (let ((open (position #\( value :from-end t)))
          (and open (char= #\) (char value (1- (length value))))
               (let ((inner (subseq value (1+ open) (1- (length value)))))
                 (and (notany (lambda (c) (<= (char-code c) 32)) inner)
                      (some (lambda (prefix) (search prefix inner))
                            '("metadata." "spec." "status." "limits." "requests.")))))))))

(defun env-name-p (name)
  "Whether NAME reads as an environment variable's name."
  (and (plusp (length name))
       (every (lambda (c) (or (alphanumericp c) (find c "_.-"))) name)))

(defun redact-env-line (line secrets-cell)
  "LINE, one entry of an Environment: block, with a literal value replaced;
a line that is no NAME: VALUE entry is replaced whole, since it can only be
a value spilling over its line. SECRETS-CELL, a cons, collects the values."
  (let* ((indent (indentation line))
         (colon (position #\: line :start indent))
         (name (and colon (subseq line indent colon))))
    (if (and name (env-name-p name))
        (let* ((rest (subseq line (1+ colon)))
               (gap (or (position-if-not (lambda (c) (member c '(#\Space #\Tab))) rest) (length rest)))
               (value (subseq rest gap)))
          (if (reference-p value)
              line
              (progn (when (worth-scrubbing-p (nlk:trimmed value)) (push (nlk:trimmed value) (car secrets-cell)))
                     (format nil "~a~a~a" (subseq line 0 (1+ colon)) (subseq rest 0 gap) +mark+))))
        (format nil "~a~a" (subseq line 0 indent) +mark+))))

(defun redact-describe (out)
  "kubectl describe's OUT with every literal environment value and the
last-applied annotation redacted => (values TEXT SECRETS).
An Environment: block runs over every line indented deeper than its
heading, blank lines included, so a value with an empty line in it (a PEM
key, a paragraph) stays inside it; its entries stand at the block's first
indent, and a line indented deeper still is a value spilling over its line,
replaced whole. The last-applied annotation's key keeps its place and its
value goes, the lines describe wraps it onto (indented deeper than the key)
included."
  (let ((secrets (list '()))
        (env-indent nil)
        (entry-indent nil)
        (applied-column nil))
    (flet ((spill (line stream)
             ;; a whole line of a value: its text goes, and is scrubbed elsewhere
             (let ((trimmed (nlk:trimmed line)))
               (when (worth-scrubbing-p trimmed) (push trimmed (car secrets))))
             (write-line (format nil "~a~a" (subseq line 0 (indentation line)) +mark+) stream)))
      (values
       (with-output-to-string (stream)
         (dolist (line (uiop:split-string out :separator '(#\Newline)))
           (let ((trimmed (nlk:trimmed line))
                 (indent (indentation line)))
             (cond ((zerop (length trimmed))
                    ;; a blank line ends nothing: a value may hold one
                    (write-line line stream))
                   ((and applied-column (> indent applied-column))
                    (spill line stream))
                   ((and env-indent (> indent env-indent))
                    (setf applied-column nil)
                    (unless entry-indent (setf entry-indent indent))
                    (if (> indent entry-indent)
                        (spill line stream)
                        (write-line (redact-env-line line secrets) stream)))
                   (t
                    (setf env-indent (and (string= trimmed "Environment:") indent)
                          entry-indent nil
                          applied-column nil)
                    (let ((at (search +last-applied+ line)))
                      (if at
                          (progn (setf applied-column at)
                                 (write-line (format nil "~a: ~a" (subseq line 0 (+ at (length +last-applied+))) +mark+) stream))
                          (write-line line stream))))))))
       (car secrets)))))
