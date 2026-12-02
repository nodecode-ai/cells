;;;; sql.lisp --- reading the SQL the model writes, and the CSV psql answers.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A statement is scanned the way PostgreSQL's lexer would split it:
;;;; 'strings' (with '' inside), E'strings' (with backslash escapes),
;;;; "identifiers", $tag$dollar quotes$tag$, -- line and /* nested */ block
;;;; comments. Outside those, a semicolon ends a statement, so a call holding
;;;; two statements is refused rather than sent. The first keyword decides
;;;; whether a statement reads (SELECT, WITH, VALUES, TABLE, EXPLAIN, SHOW).
;;;; This is a gate in front of the database's own read-only transaction,
;;;; not a replacement for it.

(in-package #:nodecode-postgres)

(defun dollar-tag (text start)
  "The dollar-quote tag opening at START in TEXT ($$ or $name$), or NIL."
  (let ((end (position #\$ text :start (1+ start))))
    (and end
         (let ((name (subseq text (1+ start) end)))
           (and (or (zerop (length name))
                    (and (not (digit-char-p (char name 0)))
                         (every (lambda (c) (or (alphanumericp c) (char= c #\_))) name)))
                (subseq text start (1+ end)))))))

(defun statement-ends (text)
  "Every position of a semicolon in TEXT that ends a statement, and the
positions where TEXT holds code rather than blanks or comments => (values
ENDS CODE-POSITIONS)."
  (let ((ends '()) (code '()) (i 0) (n (length text)))
    (loop while (< i n)
          do (let ((c (char text i)))
               (cond
                 ((and (char= c #\-) (< (1+ i) n) (char= #\- (char text (1+ i))))
                  (setf i (or (position #\Newline text :start i) n)))
                 ((and (char= c #\/) (< (1+ i) n) (char= #\* (char text (1+ i))))
                  (let ((depth 1))
                    (incf i 2)
                    (loop while (and (< i n) (plusp depth))
                          do (cond ((and (< (1+ i) n) (char= #\/ (char text i)) (char= #\* (char text (1+ i))))
                                    (incf depth) (incf i 2))
                                   ((and (< (1+ i) n) (char= #\* (char text i)) (char= #\/ (char text (1+ i))))
                                    (decf depth) (incf i 2))
                                   (t (incf i))))))
                 ((char= c #\')
                  (push i code)
                  (let ((escapes (and (plusp i) (char-equal #\E (char text (1- i)))
                                      (or (= i 1) (not (or (alphanumericp (char text (- i 2))) (char= #\_ (char text (- i 2)))))))))
                    (incf i)
                    (loop while (< i n)
                          do (let ((d (char text i)))
                               (cond ((and escapes (char= d #\\)) (incf i 2))
                                     ((and (char= d #\') (< (1+ i) n) (char= #\' (char text (1+ i)))) (incf i 2))
                                     ((char= d #\') (incf i) (return))
                                     (t (incf i)))))))
                 ((char= c #\")
                  (push i code)
                  (incf i)
                  (loop while (< i n)
                        do (cond ((and (char= #\" (char text i)) (< (1+ i) n) (char= #\" (char text (1+ i)))) (incf i 2))
                                 ((char= #\" (char text i)) (incf i) (return))
                                 (t (incf i)))))
                 ((and (char= c #\$)
                       (not (and (plusp i) (or (alphanumericp (char text (1- i))) (char= #\_ (char text (1- i))))))
                       (dollar-tag text i))
                  (push i code)
                  (let* ((tag (dollar-tag text i))
                         (close (search tag text :start2 (+ i (length tag)))))
                    (setf i (if close (+ close (length tag)) n))))
                 ((char= c #\;) (push i ends) (incf i))
                 ((member c '(#\Space #\Tab #\Newline #\Return #\Page)) (incf i))
                 (t (push i code) (incf i)))))
    (values (nreverse ends) (nreverse code))))

(defun single-statement (sql)
  "SQL as one statement without its trailing semicolons and blanks; refused
when it is empty or holds more than one statement."
  (let ((text (if (stringp sql) sql "")))
    (when (find (code-char 0) text)
      (fail "sql holds a NUL character"))
    (multiple-value-bind (ends code) (statement-ends text)
      (when (null code)
        (fail "sql is empty"))
      (let ((last-code (car (last code))))
        (when (find-if (lambda (end) (< end last-code)) ends)
          (fail "sql holds more than one statement; send one per call"))
        (let ((cut (or (find-if (lambda (end) (> end last-code)) ends) (length text))))
          (string-right-trim '(#\Space #\Tab #\Newline #\Return) (subseq text 0 cut)))))))

(defun first-keyword (sql)
  "The first word of SQL, uppercased, past blanks, comments and opening
parentheses; NIL when it opens with none."
  (multiple-value-bind (ends code) (statement-ends sql)
    (declare (ignore ends))
    (let ((start (find-if (lambda (i) (char/= #\( (char sql i))) code)))
      (and start
           (let ((end (or (position-if-not #'alpha-char-p sql :start start) (length sql))))
             (and (> end start) (string-upcase (subseq sql start end))))))))

(defparameter +reading-keywords+ '("SELECT" "WITH" "VALUES" "TABLE" "EXPLAIN" "SHOW")
  "The first keywords of a statement that reads.")

(defparameter +cursor-keywords+ '("SELECT" "WITH" "VALUES" "TABLE")
  "The first keywords of a statement a cursor can hold, so its rows are
fetched up to a limit instead of read whole.")

(defun reads-p (sql)
  "True when SQL's first keyword is one that reads."
  (and (member (first-keyword sql) +reading-keywords+ :test #'equal) t))

(defun literal (text)
  "TEXT as a standard SQL string literal, its quotes doubled."
  (when (find (code-char 0) text)
    (fail "a name holds a NUL character"))
  (with-output-to-string (stream)
    (write-char #\' stream)
    (loop for c across text
          do (when (char= c #\') (write-char #\' stream))
             (write-char c stream))
    (write-char #\' stream)))

(defun csv-records (text)
  "TEXT, psql's CSV, as a list of (FIELDS . END): each record's fields and
the position just past it."
  (let ((records '()) (fields '()) (field (make-string-output-stream))
        (i 0) (n (length text)) (any nil))
    (flet ((end-field () (push (get-output-stream-string field) fields) (setf any t))
           (end-record (at)
             (push (cons (nreverse fields) at) records)
             (setf fields '() any nil)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((char= c #\")
                        (incf i)
                        (loop while (< i n)
                              do (cond ((and (char= #\" (char text i)) (< (1+ i) n) (char= #\" (char text (1+ i))))
                                        (write-char #\" field) (incf i 2))
                                       ((char= #\" (char text i)) (incf i) (return))
                                       (t (write-char (char text i) field) (incf i)))))
                       ((char= c #\,) (end-field) (incf i))
                       ((char= c #\Return) (incf i))
                       ((char= c #\Newline) (end-field) (incf i) (end-record i))
                       (t (write-char c field) (incf i)))))
      (let ((rest (get-output-stream-string field)))
        (when (or any (plusp (length rest)))
          (push rest fields)
          (end-record n))))
    (nreverse records)))
