;;;; sql.lisp --- reading the SQL a call carries, and the names it may hold.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A statement is scanned the way PostgreSQL's lexer (scan.l) splits it,
;;;; with standard_conforming_strings on, Supabase's default: identifiers
;;;; (ASCII letters, _ and every character past ASCII, then digits and $
;;;; too), 'strings' (with '' inside), E'strings' (with backslash escapes),
;;;; "identifiers", $tag$dollar quotes$tag$, -- line and /* nested */ block
;;;; comments. A string, quote or comment left open is refused rather than
;;;; read to the end. Outside those a semicolon ends a statement, so a call
;;;; holding two statements is refused rather than sent. The first keyword
;;;; decides whether a statement reads (SELECT, WITH, VALUES, TABLE,
;;;; EXPLAIN, SHOW). This gate stands in front of the guarantee, which is
;;;; the server's: a read runs through the Management API's read-only
;;;; endpoint, as the supabase_read_only_user role.

(in-package #:nodecode-supabase)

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
when it is empty, holds a NUL, or holds more than one statement."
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
          (string-right-trim (list #\Space #\Tab #\Newline #\Return #\Page (code-char 11))
                             (subseq text 0 cut)))))))

(defun first-keyword (sql)
  "The first word of SQL, uppercased, past blanks, comments and opening
parentheses; NIL when it opens with none."
  (multiple-value-bind (ends code) (statement-ends sql)
    (declare (ignore ends))
    (let ((start (find-if (lambda (i) (char/= #\( (char sql i))) code)))
      (and start
           (let ((end (or (position-if-not #'ident-cont-p sql :start start) (length sql))))
             (and (> end start) (string-upcase (subseq sql start end))))))))

(defparameter +reading-keywords+ '("SELECT" "WITH" "VALUES" "TABLE" "EXPLAIN" "SHOW")
  "The first keywords of a statement that reads.")

(defun reads-p (sql)
  "True when SQL's first keyword is one that reads."
  (and (member (first-keyword sql) +reading-keywords+ :test #'equal) t))

(defun identifier-p (text)
  "True when TEXT is a plain unquoted name: an ASCII letter or underscore,
then letters, digits, underscores or $, at most 63 characters."
  (and (stringp text) (<= 1 (length text) 63)
       (let ((c (char text 0))) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char= c #\_)))
       (every (lambda (c) (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9) (find c "_$")))
              text)))

(defun identifier (text what)
  "TEXT trimmed, refused unless it is a plain name."
  (let ((name (if (stringp text) (nlk:trimmed text) text)))
    (unless (identifier-p name)
      (fail "~a must be a plain name (letters, digits, _ or $, not starting with a digit or a dash), got ~s" what text))
    name))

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
