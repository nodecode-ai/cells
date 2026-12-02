;;;; sql.lisp --- reading the SQL the model writes, and the CSV psql answers.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A statement is scanned the way PostgreSQL's lexer (scan.l) splits it,
;;;; with standard_conforming_strings on, which every session of this cell
;;;; sets: identifiers (ASCII letters, _ and every character past ASCII,
;;;; then digits and $ too), 'strings' (with '' inside), E'strings' (with
;;;; backslash escapes), "identifiers", $tag$dollar quotes$tag$, -- line and
;;;; /* nested */ block comments. A string, quote or comment left open is
;;;; refused rather than read to the end. Outside those, a semicolon ends a
;;;; statement, so a call holding two statements is refused rather than sent;
;;;; the server refuses a second statement again on its own, because every
;;;; statement goes through psql's \bind (the extended protocol). The first
;;;; keyword decides whether a statement reads (SELECT, WITH, VALUES, TABLE,
;;;; EXPLAIN, SHOW). This is a gate in front of the database's own read-only
;;;; transaction, not a replacement for it.

(in-package #:nodecode-postgres)

(defun ident-start-p (c)
  "True when C may open an identifier or a dollar-quote tag in PostgreSQL's
lexer: an ASCII letter, an underscore, or any character past ASCII."
  (or (char<= #\a c #\z) (char<= #\A c #\Z) (char= c #\_) (>= (char-code c) 128)))

(defun ident-cont-p (c)
  "True when C may continue an identifier: what opens one, an ASCII digit, or $."
  (or (ident-start-p c) (char<= #\0 c #\9) (char= c #\$)))

(defun tag-cont-p (c)
  "True when C may continue a dollar-quote tag: what opens one, or an ASCII digit."
  (or (ident-start-p c) (char<= #\0 c #\9)))

(defun blank-char-p (c)
  "True when C is a blank PostgreSQL's lexer skips: space, tab, newline,
carriage return, form feed or vertical tab."
  (find c (list #\Space #\Tab #\Newline #\Return #\Page (code-char 11))))

(defun dollar-tag (text start)
  "The dollar-quote delimiter opening at START in TEXT ($$ or $tag$), or NIL."
  (let ((end (position #\$ text :start (1+ start))))
    (and end
         (let ((name (subseq text (1+ start) end)))
           (and (or (zerop (length name))
                    (and (ident-start-p (char name 0)) (every #'tag-cont-p name)))
                (subseq text start (1+ end)))))))

(defun quoted-end (text from close escapes what)
  "The position just past the string or quoted identifier that opens with
CLOSE at FROM in TEXT: CLOSE doubled stays inside, and so does a character
after a backslash when ESCAPES. Refused, naming WHAT, when it never closes."
  (let ((k (1+ from)) (n (length text)))
    (loop
      (when (>= k n)
        (fail "sql has ~a that is never closed" what))
      (let ((d (char text k)))
        (cond ((and escapes (char= d #\\)) (incf k 2))
              ((and (char= d close) (< (1+ k) n) (char= close (char text (1+ k)))) (incf k 2))
              ((char= d close) (return (1+ k)))
              (t (incf k)))))))

(defun statement-ends (text)
  "Every position of a semicolon in TEXT that ends a statement, and the
positions where TEXT holds code rather than blanks or comments => (values
ENDS CODE-POSITIONS). Refused when a string, quoted identifier, dollar
quote or block comment is left open."
  (let ((ends '()) (code '()) (i 0) (n (length text)))
    (flet ((next-is (k c) (and (< k n) (char= c (char text k)))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   ((and (char= c #\-) (next-is (1+ i) #\-))
                    (setf i (or (position-if (lambda (d) (or (char= d #\Newline) (char= d #\Return))) text :start i)
                                n)))
                   ((and (char= c #\/) (next-is (1+ i) #\*))
                    (let ((depth 1))
                      (incf i 2)
                      (loop while (plusp depth)
                            do (cond ((>= i n) (fail "sql has a /* comment that is never closed"))
                                     ((and (char= #\/ (char text i)) (next-is (1+ i) #\*)) (incf depth) (incf i 2))
                                     ((and (char= #\* (char text i)) (next-is (1+ i) #\/)) (decf depth) (incf i 2))
                                     (t (incf i))))))
                   ((and (char-equal c #\E) (next-is (1+ i) #\'))
                    (push i code)
                    (setf i (quoted-end text (1+ i) #\' t "an E'string'")))
                   ((ident-start-p c)
                    (push i code)
                    (setf i (or (position-if-not #'ident-cont-p text :start i) n)))
                   ((char= c #\')
                    (push i code)
                    (setf i (quoted-end text i #\' nil "a 'string'")))
                   ((char= c #\")
                    (push i code)
                    (setf i (quoted-end text i #\" nil "a \"quoted identifier\"")))
                   ((and (char= c #\$) (dollar-tag text i))
                    (push i code)
                    (let* ((tag (dollar-tag text i))
                           (close (search tag text :start2 (+ i (length tag)))))
                      (unless close
                        (fail "sql has a ~a dollar quote that is never closed" tag))
                      (setf i (+ close (length tag)))))
                   ((char= c #\;) (push i ends) (incf i))
                   ((blank-char-p c) (incf i))
                   (t (push i code) (incf i))))))
    (values (nreverse ends) (nreverse code))))

(defun single-statement (sql)
  "SQL as one statement without its trailing semicolons and blanks; refused
when it is empty, holds more than one statement, or opens with one of
psql's backslash commands."
  (let ((text (if (stringp sql) sql "")))
    (when (find (code-char 0) text)
      (fail "sql holds a NUL character"))
    (multiple-value-bind (ends code) (statement-ends text)
      (when (null code)
        (fail "sql is empty"))
      (when (char= #\\ (char text (first code)))
        (fail "psql's backslash commands are not run; send SQL"))
      (let ((last-code (car (last code))))
        (when (find-if (lambda (end) (< end last-code)) ends)
          (fail "sql holds more than one statement; send one per call"))
        (let ((cut (or (find-if (lambda (end) (> end last-code)) ends) (length text))))
          (string-right-trim (list #\Space #\Tab #\Newline #\Return #\Page (code-char 11))
                             (subseq text 0 cut)))))))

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
