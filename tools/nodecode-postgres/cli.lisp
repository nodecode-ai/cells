;;;; cli.lisp --- the connection, and one run of psql.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The connection URL comes from the environment variable url_env names,
;;;; or the section's url, never from the model. Its password is taken out
;;;; of the URL before psql sees it and handed over as PGPASSWORD in psql's
;;;; environment, so it is in no argument list; the URL that is left goes in
;;;; --dbname. Everything psql answers has the password and the whole URL
;;;; scrubbed out. psql runs with -X (no ~/.psqlrc), -w (never prompt) and
;;;; ON_ERROR_STOP, and its statement_timeout is the run's own timeout.

(in-package #:nodecode-postgres)

(defun connection-url ()
  "The URL: the environment variable url_env names, else the section's url;
refused with words when neither holds one."
  (or (setting :url)
      (fail "no PostgreSQL connection: put a postgresql://user:password@host:5432/dbname URL in the environment variable the postgres section's url_env names (POSTGRES_URL); a read-only role is the safest user")))

(defun percent-decoded (text)
  "TEXT with its %XX escapes decoded as UTF-8."
  (let ((bytes (make-array (length text) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (loop with i = 0
          while (< i (length text))
          do (let ((c (char text i)))
               (if (and (char= c #\%) (< (+ i 2) (length text))
                        (digit-char-p (char text (+ i 1)) 16) (digit-char-p (char text (+ i 2)) 16))
                   (progn (vector-push (parse-integer text :start (1+ i) :end (+ i 3) :radix 16) bytes)
                          (incf i 3))
                   (progn (loop for b across (sb-ext:string-to-octets (string c) :external-format :utf-8)
                                do (vector-push b bytes))
                          (incf i)))))
    (sb-ext:octets-to-string (coerce bytes '(vector (unsigned-byte 8))) :external-format :utf-8)))

(defun split-url (url)
  "URL, a postgres:// or postgresql:// URL => (values URL-WITHOUT-PASSWORD
PASSWORD-OR-NIL). The password may sit in the user part or in a password=
query parameter; both are taken out."
  (let ((url (nlk:trimmed url)))
    (unless (or (uiop:string-prefix-p "postgresql://" url) (uiop:string-prefix-p "postgres://" url))
      (fail "the postgres connection must be a postgresql://user:password@host:5432/dbname URL"))
    (let* ((start (+ 3 (search "://" url)))
           (end (or (position-if (lambda (c) (find c "/?")) url :start start) (length url)))
           (at (position #\@ url :start start :end end :from-end t))
           (colon (and at (position #\: url :start start :end at)))
           (password (and colon (percent-decoded (subseq url (1+ colon) at))))
           (url (if colon (concatenate 'string (subseq url 0 colon) (subseq url at)) url))
           (query (position #\? url)))
      (when query
        (let* ((pairs (uiop:split-string (subseq url (1+ query)) :separator '(#\&)))
               (kept (remove-if (lambda (pair) (uiop:string-prefix-p "password=" pair)) pairs))
               (given (find-if (lambda (pair) (uiop:string-prefix-p "password=" pair)) pairs)))
          (when given
            (setf password (percent-decoded (subseq given (length "password=")))))
          (setf url (format nil "~a~@[?~{~a~^&~}~]" (subseq url 0 query) kept))))
      (values url (and password (plusp (length password)) password)))))

(defun scrub (text)
  "TEXT with the connection's password and URL replaced by [redacted]."
  (let ((text (or text ""))
        (url (ignore-errors (setting :url))))
    (dolist (secret (and (stringp url)
                         (list url (ignore-errors (nth-value 1 (split-url url)))
                               (ignore-errors (let ((p (nth-value 1 (split-url url))))
                                                (and p (with-output-to-string (s)
                                                         (loop for b across (sb-ext:string-to-octets p :external-format :utf-8)
                                                               do (if (or (< 47 b 58) (< 64 b 91) (< 96 b 123)) (write-char (code-char b) s) (format s "%~2,'0X" b))))))))))
      (when (and (stringp secret) (>= (length secret) 3))
        (loop for at = (search secret text)
              while at
              do (setf text (concatenate 'string (subseq text 0 at) "[redacted]"
                                         (subseq text (+ at (length secret))))))))
    text))

(defparameter *run* 'run-cli
  "How a tool runs psql: (funcall *RUN* ARGV ENVIRONMENT) => (values STDOUT
STDERR STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-cli (argv environment)
  "Run ARGV under ENVIRONMENT to completion or the section's
timeout_seconds and a margin, whichever comes first."
  (handler-case (nlk:run-bounded argv :seconds (+ 5 (setting :timeout-seconds)) :environment environment)
    (error (condition)
      (values nil
              (format nil "~a could not be run: ~a. Install the PostgreSQL client (psql 12 or later: the postgresql-client package, or https://www.postgresql.org/download/), or set the postgres section's command to psql's absolute path."
                      (first argv) condition)
              127))))

(defun psql (commands &key (format :csv) quiet read-only)
  "Run psql once over COMMANDS, each its own -c, in FORMAT (:csv, or :plain
for unaligned tuples) => (values STDOUT STDERR STATUS), scrubbed. READ-ONLY
makes every transaction of the session read-only."
  (multiple-value-bind (url password) (split-url (connection-url))
    (let* ((timeout-ms (* 1000 (setting :timeout-seconds)))
           (argv (append (list (setting :command) "-X" "-w" "-v" "ON_ERROR_STOP=1" "-P" "null=NULL")
                         (if (eq format :csv) (list "--csv") (list "--no-align" "--tuples-only"))
                         (and quiet (list "-q"))
                         (list (format nil "--dbname=~a" url))
                         (loop for command in commands append (list "-c" command))))
           (environment (append (list (format nil "PGOPTIONS=-c statement_timeout=~d -c standard_conforming_strings=on~:[~; -c default_transaction_read_only=on~]"
                                              timeout-ms read-only)
                                      "PGAPPNAME=nodecode-postgres"
                                      "PGCONNECT_TIMEOUT=10")
                                (and password (list (format nil "PGPASSWORD=~a" password))))))
      (multiple-value-bind (out err status) (funcall *run* argv environment)
        (values (scrub out) (scrub err) status)))))

(defun psql-failure (err status)
  "Words for a psql run that did not succeed."
  (cond ((eq status :timeout)
         (format nil "psql ran past ~d seconds (the postgres section's timeout_seconds) and was stopped" (setting :timeout-seconds)))
        (t (let ((text (nlk:trimmed (or err ""))))
             (format nil "~a~@[~%~a~]"
                     (if (eql status 127) "psql is not available" (format nil "psql exited ~a" status))
                     (and (plusp (length text)) (nlk:clip text 2000)))))))
