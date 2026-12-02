;;;; cli.lisp --- the connection, and one run of psql.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; The connection URL comes from the environment variable url_env names,
;;;; or the section's url, never from the model. Its password is taken out
;;;; of the URL before psql sees it and handed over as PGPASSWORD in psql's
;;;; environment, so it is in no argument list; the URL that is left goes in
;;;; --dbname. Everything psql answers has the password (decoded, and as the
;;;; URL wrote it) and the whole URL scrubbed out. psql runs with -X (no
;;;; ~/.psqlrc), -w (never prompt) and ON_ERROR_STOP. The session's settings
;;;; are SET as its first commands rather than passed in PGOPTIONS, which an
;;;; options= parameter in the URL would override: statement_timeout is the
;;;; run's own timeout, standard_conforming_strings is on (the reading in
;;;; sql.lisp assumes it), and a read-only run makes every transaction
;;;; read-only. Each statement that carries SQL from a call goes through
;;;; psql's \bind (psql 16 or later): the extended protocol, in which the
;;;; server itself refuses a second statement.

(in-package #:nodecode-postgres)

(defun connection-url ()
  "The URL: the environment variable url_env names, else the section's url;
refused with words when neither holds one."
  (or (setting :url)
      (fail "no PostgreSQL connection: put a postgresql://user:password@host:5432/dbname URL in the environment variable the postgres section's url_env names (POSTGRES_URL); a read-only role is the safest user")))

(defun percent-decoded (text)
  "TEXT with its %XX escapes decoded as UTF-8."
  (let ((bytes (make-array (length text) :element-type '(unsigned-byte 8) :fill-pointer 0 :adjustable t)))
    (loop with i = 0
          while (< i (length text))
          do (let ((c (char text i)))
               (if (and (char= c #\%) (< (+ i 2) (length text))
                        (digit-char-p (char text (+ i 1)) 16) (digit-char-p (char text (+ i 2)) 16))
                   (progn (vector-push-extend (parse-integer text :start (1+ i) :end (+ i 3) :radix 16) bytes)
                          (incf i 3))
                   (progn (loop for b across (sb-ext:string-to-octets (string c) :external-format :utf-8)
                                do (vector-push-extend b bytes))
                          (incf i)))))
    (sb-ext:octets-to-string (coerce bytes '(vector (unsigned-byte 8))) :external-format :utf-8)))

(defun split-url (url)
  "URL, a postgres:// or postgresql:// URL => (values URL-WITHOUT-PASSWORD
PASSWORD-OR-NIL WRITTEN), WRITTEN the password texts as the URL wrote them,
still percent-encoded. The password may sit in the user part or in a
password= query parameter; both are taken out."
  (let ((url (nlk:trimmed url)))
    (unless (or (uiop:string-prefix-p "postgresql://" url) (uiop:string-prefix-p "postgres://" url))
      (fail "the postgres connection must be a postgresql://user:password@host:5432/dbname URL"))
    (let* ((start (+ 3 (search "://" url)))
           (end (or (position-if (lambda (c) (find c "/?")) url :start start) (length url)))
           (at (position #\@ url :start start :end end :from-end t))
           (colon (and at (position #\: url :start start :end at)))
           (written (and colon (list (subseq url (1+ colon) at))))
           (password (and colon (percent-decoded (subseq url (1+ colon) at))))
           (url (if colon (concatenate 'string (subseq url 0 colon) (subseq url at)) url))
           (query (position #\? url)))
      (when query
        (let* ((pairs (uiop:split-string (subseq url (1+ query)) :separator '(#\&)))
               (kept (remove-if (lambda (pair) (uiop:string-prefix-p "password=" pair)) pairs))
               (given (find-if (lambda (pair) (uiop:string-prefix-p "password=" pair)) pairs)))
          (when given
            (push (subseq given (length "password=")) written)
            (setf password (percent-decoded (subseq given (length "password=")))))
          (setf url (format nil "~a~@[?~{~a~^&~}~]" (subseq url 0 query) kept))))
      (values url (and password (plusp (length password)) password) written))))

(defun encoded (password case)
  "PASSWORD percent-encoded the way a URL may carry it: every byte but
ASCII letters and digits as %XX, the hex digits in CASE (:upper or :lower)."
  (with-output-to-string (s)
    (loop for b across (sb-ext:string-to-octets password :external-format :utf-8)
          do (if (or (< 47 b 58) (< 64 b 91) (< 96 b 123))
                 (write-char (code-char b) s)
                 (format s (if (eq case :upper) "%~2,'0X" "%~(~2,'0x~)") b)))))

(defun secrets ()
  "Every text that would give the connection away, longest first: the URL,
the password decoded, as the URL wrote it, and percent-encoded both ways."
  (let ((url (ignore-errors (setting :url))))
    (when (stringp url)
      (multiple-value-bind (bare password written) (handler-case (split-url url) (error () nil))
        (declare (ignore bare))
        (sort (remove-duplicates
               (remove-if-not (lambda (secret) (and (stringp secret) (>= (length secret) 3)))
                              (append (list url password
                                            (and password (encoded password :upper))
                                            (and password (encoded password :lower)))
                                      written))
               :test #'string=)
              #'> :key #'length)))))

(defun scrub (text)
  "TEXT with the connection's password and URL replaced by [redacted]. Each
search resumes past its replacement, so a password that [redacted] itself
contains cannot loop."
  (let ((text (or text "")))
    (dolist (secret (secrets) text)
      (setf text (with-output-to-string (stream)
                   (loop with start = 0
                         for at = (search secret text :start2 start)
                         do (write-string text stream :start start :end (or at (length text)))
                         while at
                         do (write-string "[redacted]" stream)
                            (setf start (+ at (length secret)))))))))

(defparameter *run* 'run-cli
  "How a tool runs psql: (funcall *RUN* ARGV ENVIRONMENT) => (values STDOUT
STDERR STATUS), STATUS an exit code or :TIMEOUT.")

(defun run-cli (argv environment)
  "Run ARGV under ENVIRONMENT to completion or the section's
timeout_seconds and a margin, whichever comes first."
  (handler-case (nlk:run-bounded argv :seconds (+ 5 (setting :timeout-seconds)) :environment environment)
    (error (condition)
      (values nil
              (format nil "~a could not be run: ~a. Install the PostgreSQL client (psql 16 or later: the postgresql-client package, or https://www.postgresql.org/download/), or set the postgres section's command to psql's absolute path."
                      (first argv) condition)
              127))))

(defun bound (sql)
  "SQL as a command psql sends through \\bind, the extended protocol, where
the server runs one statement and refuses a second."
  (list "\\bind" sql))

(defun session-settings (read-only)
  "The SET commands every run opens with."
  (append (list (format nil "SET statement_timeout = ~d" (* 1000 (setting :timeout-seconds)))
                "SET standard_conforming_strings = on")
          (and read-only (list "SET default_transaction_read_only = on"))))

(defun without-set-tags (text count)
  "TEXT without the COUNT SET lines its opening commands printed."
  (let ((text (or text "")))
    (loop repeat count
          while (uiop:string-prefix-p (format nil "SET~%") text)
          do (setf text (subseq text 4)))
    text))

(defun psql (commands &key (format :csv) quiet read-only)
  "Run psql once over COMMANDS, each its own -c (a list from BOUND is two),
after the session's settings, in FORMAT (:csv, or :plain for unaligned
tuples) => (values STDOUT STDERR STATUS), scrubbed. READ-ONLY makes every
transaction of the session read-only."
  (multiple-value-bind (url password) (split-url (connection-url))
    (let* ((settings (session-settings read-only))
           (argv (append (list (setting :command) "-X" "-w" "-v" "ON_ERROR_STOP=1" "-P" "null=NULL")
                         (if (eq format :csv) (list "--csv") (list "--no-align" "--tuples-only"))
                         (and quiet (list "-q"))
                         (list (format nil "--dbname=~a" url))
                         (loop for command in (append settings commands)
                               append (if (consp command)
                                          (loop for part in command append (list "-c" part))
                                          (list "-c" command)))))
           (environment (append (list "PGAPPNAME=nodecode-postgres" "PGCONNECT_TIMEOUT=10")
                                (and password (list (format nil "PGPASSWORD=~a" password))))))
      (multiple-value-bind (out err status) (funcall *run* argv environment)
        (values (scrub (if quiet out (without-set-tags out (length settings)))) (scrub err) status)))))

(defun psql-failure (err status)
  "Words for a psql run that did not succeed."
  (cond ((eq status :timeout)
         (format nil "psql ran past ~d seconds (the postgres section's timeout_seconds) and was stopped" (setting :timeout-seconds)))
        ((search "invalid command \\bind" (or err ""))
         "this psql is older than 16: the cell sends every statement through psql's \\bind, where the server refuses a second statement, and \\bind came in psql 16. Install a newer PostgreSQL client (the postgresql-client package from https://www.postgresql.org/download/), or set the postgres section's command to its absolute path.")
        (t (let ((text (nlk:trimmed (or err ""))))
             (format nil "~a~@[~%~a~]"
                     (if (eql status 127) "psql is not available" (format nil "psql exited ~a" status))
                     (and (plusp (length text)) (nlk:clip text 2000)))))))
