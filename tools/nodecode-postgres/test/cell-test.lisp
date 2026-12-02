;;;; cell-test.lisp --- the postgres cell against a stubbed psql.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test runs psql: NODECODE-POSTGRES::*RUN* is bound to a stub that
;;;; records every argv and environment and answers canned CSV. Under test:
;;;; the statement splitter and keyword gate, the commands and flags each
;;;; tool sends, that the password rides only PGPASSWORD and never an
;;;; argument or an answer, read-only by default, and how rows are shown.

(in-package #:nodecode.test)

(define-test-slice "postgres" "POSTGRES-CELL-" :start nodecode-postgres:start-cell)

(define-cell-lifecycle-tests "postgres"
  (:help :postgres)
  (:command "postgres")
  (:running
   (is (equal "psql" (nodecode-postgres::setting :command)) "psql from PATH by default")
   (is (null (nodecode-postgres::setting :allow-writes)) "read-only by default")
   (is (= 200 (nodecode-postgres::setting :max-rows)) "200 rows by default")
   (is (nle::find-tool "postgres_query") "the tools are registered")
   (is (nle::find-tool "postgres_describe") "all six"))
  (:stopped
   (is (null (nle::find-tool "postgres_query")) "and stop takes them back"))
  (:refused ("timeout_seconds" 0)
            ("max_rows" 0)
            ("max_chars" 10)))

(defparameter +postgres-password+ "s3cr%t-pw"
  "The password the test URL carries, percent-encoded there as s3cr%25t-pw.")

(defparameter +postgres-url+ "postgresql://reader:s3cr%25t-pw@db.example.net:5432/app?sslmode=require"
  "The connection URL the tests start the cell with.")

(defvar *psql-runs* nil
  "(ARGV ENVIRONMENT) of every psql run the stub saw, newest first.")

(defmacro with-postgres ((&rest settings) (&optional (out "") (err "") (status 0)) &body body)
  "BODY with the cell started with the test URL and SETTINGS, and psql
answering OUT, ERR and STATUS, each evaluated per run."
  `(let ((*psql-runs* nil))
     (let ((nodecode-postgres::*run* (lambda (argv environment)
                                       (push (list argv environment) *psql-runs*)
                                       (values ,out ,err ,status))))
       (with-cell-stop ((postgres-start "url" +postgres-url+ ,@settings))
         ,@body))))

(defun postgres-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "postgres-call" name arguments)))

(defun psql-commands (run)
  "The -c commands of RUN, in order."
  (loop for (flag value) on (first run) when (equal flag "-c") collect value))

(defun psql-work (run)
  "The -c commands of RUN past the session's opening SETs, \\bind left out."
  (remove "\\bind" (member-if-not (lambda (command) (uiop:string-prefix-p "SET " command)) (psql-commands run))
          :test #'equal))

(defun bound-p (run statement)
  "True when STATEMENT is a -c of RUN with \\bind as the -c before it."
  (let ((commands (psql-commands run)))
    (loop for (before command) on commands
          thereis (and (equal command statement) (equal before "\\bind")))))

;;; --- reading statements -------------------------------------------------------

(deftest postgres-cell-one-statement-per-call ()
  (flet ((one (sql) (handler-case (nodecode-postgres::single-statement sql)
                      (nodecode-postgres:postgres-error () :refused))))
    (is (equal "SELECT 1" (one "SELECT 1;")) "a trailing semicolon is dropped")
    (is (equal "SELECT 1" (one (format nil "SELECT 1 ;  -- done~%"))) "and a trailing comment after it")
    (is (eq :refused (one "SELECT 1; DROP TABLE users")) "two statements are refused")
    (is (eq :refused (one "SELECT 1;;COMMIT")) "however they are joined")
    (is (equal "SELECT ';' AS a" (one "SELECT ';' AS a")) "a semicolon in a string is no end")
    (is (equal "SELECT 'it''s; fine'" (one "SELECT 'it''s; fine'")) "nor in one with a doubled quote")
    (is (equal "SELECT E'\\'; x'" (one "SELECT E'\\'; x'")) "nor in an E-string with an escaped quote")
    (is (eq :refused (one "SELECT 'a\\'; DROP TABLE t; --'")) "a backslash in a standard string escapes nothing")
    (is (equal "SELECT \"a;b\" FROM t" (one "SELECT \"a;b\" FROM t")) "nor in a quoted identifier")
    (is (equal "SELECT $f$ ; $f$" (one "SELECT $f$ ; $f$")) "nor in a dollar quote")
    (is (eq :refused (one "SELECT $1; DELETE FROM t")) "a parameter is no dollar quote")
    (is (equal "SELECT /* ; /* ; */ */ 1" (one "SELECT /* ; /* ; */ */ 1")) "nor in a nested comment")
    (is (eq :refused (one "  -- only a comment")) "a statement is needed")))

(deftest postgres-cell-the-first-keyword-decides ()
  (flet ((kw (sql) (nodecode-postgres::first-keyword sql)))
    (is (equal "SELECT" (kw "  /* hi */ -- x
 select 1")) "past blanks and comments, any case")
    (is (equal "WITH" (kw "((WITH a AS (SELECT 1) SELECT * FROM a))")) "past parentheses")
    (is (nodecode-postgres::reads-p "EXPLAIN SELECT 1") "EXPLAIN reads")
    (is (not (nodecode-postgres::reads-p "DELETE FROM t")) "DELETE does not")
    (is (not (nodecode-postgres::reads-p "SET default_transaction_read_only = off")) "nor SET")))

(deftest postgres-cell-a-select-runs-read-only-through-a-cursor ()
  (with-postgres () ((format nil "id,name~%1,Ann~%2,\"Bo, \"\"B\"\"\"~%3,NULL~%"))
    (let* ((answer (postgres-call "postgres_query" "{\"sql\": \"SELECT id, name FROM users ORDER BY id;\"}"))
           (run (first *psql-runs*))
           (argv (first run)))
      (is (equal '("BEGIN TRANSACTION READ ONLY" "DECLARE nodecode_rows NO SCROLL CURSOR FOR SELECT id, name FROM users ORDER BY id" "FETCH FORWARD 201 FROM nodecode_rows" "ROLLBACK")
                 (psql-work run)) "a read-only transaction, a cursor, max_rows + 1 fetched, rolled back")
      (is (bound-p run "DECLARE nodecode_rows NO SCROLL CURSOR FOR SELECT id, name FROM users ORDER BY id") "the statement goes through \\bind, so the server refuses a second one")
      (dolist (flag '("-X" "-w" "--csv" "-q" "ON_ERROR_STOP=1"))
        (is (member flag argv :test #'equal) "psql runs without psqlrc or prompts, stopping on error"))
      (is (equal '("SET statement_timeout = 30000" "SET standard_conforming_strings = on" "SET default_transaction_read_only = on")
                 (subseq (psql-commands run) 0 3)) "the session opens by SETting its timeout, standard strings and read-only")
      (is (notany (lambda (pair) (uiop:string-prefix-p "PGOPTIONS=" pair)) (second run)) "not through PGOPTIONS, which a URL's options= overrides")
      (is (search "SELECT (read-only): 3 rows" answer) "the rows are counted, a quoted newline-free comma field included")
      (is (search "3,NULL" answer) "NULL is shown as NULL"))))

(deftest postgres-cell-rows-past-max-rows-are-cut ()
  (with-postgres ("max_rows" 2) ((format nil "n~%1~%2~%\"multi~%line\"~%"))
    (let ((answer (postgres-call "postgres_query" "{\"sql\": \"SELECT n FROM t\"}")))
      (is (search "FETCH FORWARD 3 FROM" (third (psql-work (first *psql-runs*)))) "max_rows + 1 are fetched")
      (is (search "2 rows (more exist: only the first 2 fetched" answer) "and the extra one says more exist")
      (is (null (search "multi" answer)) "without being shown"))))

(deftest postgres-cell-writes-are-refused-unless-allowed ()
  (with-postgres () ()
    (dolist (sql '("DELETE FROM users" "UPDATE t SET a = 1" "DROP TABLE t" "SET default_transaction_read_only = off" "COPY t TO PROGRAM 'id'"))
      (is (search "is read-only" (postgres-call "postgres_query" (format nil "{\"sql\": ~s}" sql))) "a statement that does not read is refused"))
    (is (search "more than one statement" (postgres-call "postgres_query" "{\"sql\": \"SELECT 1; DELETE FROM users\"}")) "a smuggled second statement too")
    (is (search "backslash commands" (postgres-call "postgres_query" "{\"sql\": \"\\\\! id\"}")) "and psql's backslash commands")
    (is (null *psql-runs*) "all before psql runs"))
  (with-postgres ("allow_writes" t) ((format nil "SET~%SET~%UPDATE 3~%"))
    (let ((answer (postgres-call "postgres_query" "{\"sql\": \"UPDATE t SET a = 1 WHERE b\"}")))
      (is (equal '("UPDATE t SET a = 1 WHERE b") (psql-work (first *psql-runs*))) "with allow_writes the statement runs as given")
      (is (bound-p (first *psql-runs*) "UPDATE t SET a = 1 WHERE b") "through \\bind, one statement")
      (is (not (member "SET default_transaction_read_only = on" (psql-commands (first *psql-runs*)) :test #'equal)) "in a session that may write")
      (is (search "UPDATE (writes allowed, committed):" answer) "and says it committed")
      (is (search "UPDATE 3" answer) "with psql's tag")
      (is (null (search "SET" answer)) "and not the session's own SET tags"))
    (is (search "backslash commands are not run" (postgres-call "postgres_query" "{\"sql\": \"\\\\copy t to 'x'\"}")) "backslash commands stay refused")))

(deftest postgres-cell-explain-and-show ()
  (with-postgres () ((format nil "Seq Scan on t  (cost=0.00..1.01 rows=1 width=4)~%"))
    (let ((answer (postgres-call "postgres_explain" "{\"sql\": \"SELECT * FROM t\", \"analyze\": true}"))
          (run (first *psql-runs*)))
      (is (equal "EXPLAIN (ANALYZE, BUFFERS) SELECT * FROM t" (second (psql-work run))) "analyze runs EXPLAIN ANALYZE")
      (is (equal "BEGIN TRANSACTION READ ONLY" (first (psql-work run))) "inside a read-only transaction")
      (is (member "--tuples-only" (first run) :test #'equal) "as plain lines")
      (is (search "plan (analyzed, in a read-only transaction):" answer) "said")
      (is (search "Seq Scan on t" answer) "with the plan"))
    (postgres-call "postgres_explain" "{\"sql\": \"SELECT 1\"}")
    (is (equal "EXPLAIN (COSTS) SELECT 1" (second (psql-work (first *psql-runs*)))) "no analyze, the estimate only")
    (is (search "without EXPLAIN" (postgres-call "postgres_explain" "{\"sql\": \"EXPLAIN SELECT 1\"}")) "EXPLAIN is not doubled"))
  (with-postgres () ((format nil "server_version~%17.2~%"))
    (let ((answer (postgres-call "postgres_query" "{\"sql\": \"SHOW server_version\"}")))
      (is (equal '("BEGIN TRANSACTION READ ONLY" "SHOW server_version" "ROLLBACK") (psql-work (first *psql-runs*))) "SHOW runs bare in the read-only transaction")
      (is (search "SHOW (read-only): 1 row" answer) "and reads as rows"))))

;;; --- the connection ----------------------------------------------------------

(deftest postgres-cell-the-password-rides-pgpassword-only ()
  (with-postgres () ((format nil "a~%1~%"))
    (postgres-call "postgres_query" "{\"sql\": \"SELECT 1 AS a\"}")
    (destructuring-bind (argv environment) (first *psql-runs*)
      (is (member "--dbname=postgresql://reader@db.example.net:5432/app?sslmode=require" argv :test #'equal) "the URL rides --dbname without its password")
      (is (notany (lambda (arg) (or (search "s3cr" arg) (search "password" arg))) argv) "no argument holds it")
      (is (member (format nil "PGPASSWORD=~a" +postgres-password+) environment :test #'equal) "PGPASSWORD holds it, decoded")))
  (with-cell-stop ((postgres-start "url" "postgres://u@h/db?password=p%40ss&sslmode=disable"))
    (multiple-value-bind (url password) (nodecode-postgres::split-url (nodecode-postgres::setting :url))
      (is (equal "postgres://u@h/db?sslmode=disable" url) "a password= parameter is taken out too")
      (is (equal "p@ss" password) "and decoded"))))

(deftest postgres-cell-errors-never-show-the-password-or-url ()
  (with-postgres () ("" (format nil "psql: error: connection to server failed: password ~a rejected for ~a~%" +postgres-password+ +postgres-url+) 2)
    (let ((answer (postgres-call "postgres_query" "{\"sql\": \"SELECT 1\"}")))
      (is (search "psql exited 2" answer) "the failure is said")
      (is (search "connection to server failed" answer) "with psql's words")
      (is (null (search +postgres-password+ answer)) "without the password")
      (is (null (search "s3cr%25t" answer)) "encoded or not")
      (is (null (search "reader:" answer)) "or the URL")
      (is (search "[redacted]" answer) "visibly"))
    (is (null (search +postgres-password+ (nodecode-postgres::run-command "" nil))) "/postgres never shows it"))
  (with-postgres () (nil "psql could not be run: not found. Install the PostgreSQL client" 127)
    (is (search "psql is not available" (postgres-call "postgres_schemas" "{}")) "a missing psql is said"))
  (with-postgres () ("" "" :timeout)
    (is (search "ran past 30 seconds" (postgres-call "postgres_schemas" "{}")) "and a timeout")))

(deftest postgres-cell-no-url-is-refused-before-psql ()
  (let ((*psql-runs* nil))
    (let ((nodecode-postgres::*run* (lambda (argv environment) (push (list argv environment) *psql-runs*) (values "" "" 0))))
      (with-cell-stop ((postgres-start))
        (is (search "POSTGRES_URL" (postgres-call "postgres_schemas" "{}")) "the missing URL says where it goes")
        (is (null *psql-runs*) "before psql runs"))
      (with-cell-stop ((postgres-start "url" "mysql://u:p@h/db"))
        (is (search "postgresql://user" (postgres-call "postgres_schemas" "{}")) "another scheme is refused")))))

;;; --- review regressions --------------------------------------------------------

(deftest postgres-cell-reads-sql-the-way-postgres-does ()
  (flet ((one (sql) (handler-case (nodecode-postgres::single-statement sql)
                      (nodecode-postgres:postgres-error (condition) (nodecode-postgres::postgres-error-detail condition)))))
    (is (search "more than one statement" (one "SELECT $§$' $§$; COMMIT; BEGIN READ WRITE; CREATE TABLE pwn(x int); COMMIT -- '")) "a tag past ASCII opens a dollar quote, as in PostgreSQL")
    (is (search "more than one statement" (one "SELECT $€1$' $€1$; DELETE FROM t; -- '")) "with digits after its first character")
    (is (search "more than one statement" (one "SELECT x$E'\\'; DELETE FROM t; --'")) "x$E is one identifier, so its quote opens a standard string")
    (is (search "more than one statement" (one "SELECT §E'\\'; DELETE FROM t; --'")) "and so is §E")
    (is (search "more than one statement" (one (format nil "SELECT 1 -- x~c; DELETE FROM t~%" #\Return))) "a carriage return ends a -- comment")
    (is (search "more than one statement" (one "SELECT a$b$c FROM t; DELETE FROM t")) "a $ inside an identifier opens nothing")
    (dolist (open '("SELECT 'abc" "SELECT E'ab\\'" "SELECT \"abc" "SELECT /* x" "SELECT /* a /* b */" "SELECT $a$ x" "SELECT $§$ x"))
      (is (search "never closed" (one open)) "a string, quote or comment left open is refused, not read to the end"))
    (dolist (fine '("SELECT $tag$a;b$tag$" "SELECT $§$a;b$§$" "SELECT E'it\\'s; fine'" "SELECT 'a''b;c'" "SELECT \"we;ird\"" "SELECT café$$ FROM t" "SELECT $1" "SELECT 1 /* a /* b */ ; */"))
      (is (stringp (one fine)) "one statement with semicolons inside literals still reads"))
    (is (search "backslash commands" (one (format nil "~c\\! id" #\Page))) "a backslash after a form feed is refused")
    (is (search "backslash commands" (one (format nil "~c\\! id" (code-char 11)))) "and after a vertical tab")
    (is (search "backslash commands" (one "/* hi */ \\! id")) "and after a comment")))

(deftest postgres-cell-scrub-never-loops ()
  (dolist (password '("red" "act" "ted" "redact" "redacted" "[redacted]"))
    (with-cell-stop ((postgres-start "url" (format nil "postgresql://u:~a@h/db" (nodecode-postgres::encoded password :upper))))
      (let ((scrubbed (handler-case (sb-ext:with-timeout 5 (nodecode-postgres::scrub (format nil "bad password ~a for user u" password)))
                        (sb-ext:timeout () :looped))))
        (is (stringp scrubbed) "a password [redacted] contains is scrubbed without looping")
        (is (search "[redacted]" scrubbed) "and is scrubbed")))))

(deftest postgres-cell-passwords-past-ascii ()
  (with-cell-stop ((postgres-start "url" "postgresql://u:pässwörd€☃@h/db"))
    (is (equal "pässwörd€☃" (nth-value 1 (nodecode-postgres::split-url (nodecode-postgres::setting :url)))) "a raw password past ASCII arrives whole"))
  (with-cell-stop ((postgres-start "url" "postgresql://u:p%c3%a4ss%2fw@h/db"))
    (is (equal "päss/w" (nth-value 1 (nodecode-postgres::split-url (nodecode-postgres::setting :url)))) "lowercase escapes decode")
    (let ((scrubbed (nodecode-postgres::scrub "psql: p%c3%a4ss%2fw and p%C3%A4ss%2Fw and päss/w")))
      (is (null (search "p%c3" scrubbed)) "the password as the URL wrote it is scrubbed")
      (is (null (search "p%C3" scrubbed)) "and encoded the other way")
      (is (null (search "päss" scrubbed)) "and decoded"))))

(deftest postgres-cell-settings-hold-past-a-url-options ()
  (let ((*psql-runs* nil))
    (let ((nodecode-postgres::*run* (lambda (argv environment) (push (list argv environment) *psql-runs*) (values (format nil "a~%1~%") "" 0))))
      (with-cell-stop ((postgres-start "url" "postgresql://u:p@h/db?options=-c%20statement_timeout%3D0"))
        (postgres-call "postgres_query" "{\"sql\": \"SELECT 1 AS a\"}")
        (is (equal '("SET statement_timeout = 30000" "SET standard_conforming_strings = on" "SET default_transaction_read_only = on")
                   (subseq (psql-commands (first *psql-runs*)) 0 3)) "the session's SETs run after the URL's options take effect")))))

(deftest postgres-cell-every-statement-is-bound ()
  (with-postgres () ((format nil "a~%1~%"))
    (postgres-call "postgres_query" "{\"sql\": \"SHOW server_version\"}")
    (is (bound-p (first *psql-runs*) "SHOW server_version") "SHOW")
    (postgres-call "postgres_explain" "{\"sql\": \"SELECT 1\"}")
    (is (bound-p (first *psql-runs*) "EXPLAIN (COSTS) SELECT 1") "EXPLAIN")
    (postgres-call "postgres_tables" "{}")
    (is (find "\\bind" (psql-commands (first *psql-runs*)) :test #'equal) "the catalog"))
  (with-postgres () ("" "invalid command \\bind" 1)
    (is (search "older than 16" (postgres-call "postgres_query" "{\"sql\": \"SELECT 1\"}")) "a psql without \\bind is said, with what to install")))

;;; --- the catalog -------------------------------------------------------------

(deftest postgres-cell-catalog-names-ride-as-literals ()
  (with-postgres () ((format nil "column,type~%id,integer~%"))
    (let ((answer (postgres-call "postgres_describe" "{\"table\": \"sales.orders\"}")))
      (is (search "n.nspname = 'sales' AND c.relname = 'orders'" (second (psql-work (second *psql-runs*)))) "a qualified name gives its schema")
      (is (search "sales.orders columns: 1 row" answer) "the columns")
      (is (search "constraints" answer) "and the constraints"))
    (postgres-call "postgres_indexes" "{\"table\": \"o'neil\"}")
    (is (search "schemaname = 'public' AND tablename = 'o''neil'" (second (psql-work (first *psql-runs*)))) "a quote in a name is doubled")
    (postgres-call "postgres_tables" "{\"schema\": \"x'); DROP TABLE t; --\"}")
    (is (search "n.nspname = 'x''); DROP TABLE t; --'" (second (psql-work (first *psql-runs*)))) "so a name cannot close the literal")
    (is (equal "BEGIN TRANSACTION READ ONLY" (first (psql-work (first *psql-runs*)))) "and the catalog reads read-only"))
  (with-postgres () ((format nil "column,type~%"))
    (is (search "no table or view nope in schema public" (postgres-call "postgres_describe" "{\"table\": \"nope\"}")) "an unknown table is said")))

(deftest postgres-cell-the-manual-says-read-only ()
  (with-postgres () ()
    (let ((text (cddr (assoc :postgres nle::*help-topics*))))
      (is (search "postgres_describe" text) "the tools are named")
      (is (search "read-only" text) "that it is read-only")
      (is (search "never shown" text) "and that the connection is never shown"))))
