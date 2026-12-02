;;;; tools.lisp --- the postgres tools: schemas, tables, describe, indexes, explain, query.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Every statement runs as one psql session. A statement that reads runs
;;;; inside BEGIN TRANSACTION READ ONLY with the session's
;;;; default_transaction_read_only on, and one that returns rows is held in a
;;;; cursor and fetched up to max_rows + 1, so a huge table is never read
;;;; whole. Anything else is refused unless the section's allow_writes is on.
;;;; The catalog tools are fixed queries whose names ride as quoted literals.

(in-package #:nodecode-postgres)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has the connection scrubbed."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (handler-case (scrub (progn ,@body))
         (postgres-error (condition)
           (error 'postgres-error :detail (scrub (postgres-error-detail condition))))))))

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun mode-words ()
  "How the section lets statements run, as words."
  (if (setting :allow-writes) "writes allowed" "read-only"))

(defun whole (text)
  "TEXT cut at the section's max_chars, saying so when it is."
  (let ((limit (setting :max-chars)))
    (if (> (length text) limit)
        (format nil "~a~%[clipped at ~d of ~d characters]" (subseq text 0 limit) limit (length text))
        text)))

(defun rows-answer (heading out)
  "HEADING and OUT, psql's CSV with a header line, as the rows' answer."
  (let* ((records (csv-records out))
         (limit (setting :max-rows))
         (rows (max 0 (1- (length records)))))
    (cond ((null records) (format nil "~a: no result" heading))
          ((zerop rows) (format nil "~a: 0 rows~%~a" heading (string-right-trim '(#\Newline) out)))
          (t (let ((shown (min rows limit)))
               (whole (format nil "~a: ~d row~:p~:[~*~; (more exist: only the first ~d fetched; narrow the query or add LIMIT)~]~%~a"
                              heading shown (> rows limit) limit
                              (string-right-trim '(#\Newline) (subseq out 0 (cdr (nth shown records)))))))))))

(defun read-rows (statement)
  "Run STATEMENT, one that returns rows, through a cursor => its CSV, up to
max_rows + 1 rows."
  (let ((read-only (not (setting :allow-writes))))
    (multiple-value-bind (out err status)
        (psql (list (if read-only "BEGIN TRANSACTION READ ONLY" "BEGIN")
                    (format nil "DECLARE nodecode_rows NO SCROLL CURSOR FOR ~a" statement)
                    (format nil "FETCH FORWARD ~d FROM nodecode_rows" (1+ (setting :max-rows)))
                    (if read-only "ROLLBACK" "COMMIT"))
              :quiet t :read-only read-only)
      (unless (eql status 0)
        (fail "~a" (psql-failure err status)))
      out)))

(defun catalog (sql)
  "Run SQL, one of this file's catalog queries, read-only => its CSV."
  (multiple-value-bind (out err status)
      (psql (list "BEGIN TRANSACTION READ ONLY"
                  (format nil "DECLARE nodecode_rows NO SCROLL CURSOR FOR ~a" sql)
                  (format nil "FETCH FORWARD ~d FROM nodecode_rows" (1+ (setting :max-rows)))
                  "ROLLBACK")
            :quiet t :read-only t)
    (unless (eql status 0)
      (fail "~a" (psql-failure err status)))
    out))

(defun name-text (value what)
  "VALUE trimmed, refused when it is empty."
  (when (blank-p value)
    (fail "~a is empty" what))
  (nlk:trimmed value))

(defun table-and-schema (table schema)
  "TABLE and SCHEMA as (values TABLE SCHEMA): a schema-qualified TABLE
(public.users) names its schema when SCHEMA is left out; public otherwise."
  (let ((table (name-text table "table")))
    (cond ((not (blank-p schema)) (values table (nlk:trimmed schema)))
          ((and (= 1 (count #\. table)) (not (find #\" table)))
           (let ((dot (position #\. table)))
             (values (subseq table (1+ dot)) (subseq table 0 dot))))
          (t (values table "public")))))

;;; --- postgres_query ----------------------------------------------------------

(nlk:define-contract query
  (:doc "Run one SQL statement and read its rows as CSV, up to the section's max_rows. Read-only unless the operator turned allow_writes on: then INSERT, UPDATE, DELETE and DDL run too, and commit.")
  ("sql" :text :required t :doc "one statement; a trailing semicolon is fine, two statements are refused"))

(define-tool query (call)
  "postgres_query: one statement => its rows."
  (let* ((statement (single-statement (query-sql call)))
         (keyword (first-keyword statement)))
    (when (and (plusp (length (nlk:trimmed statement))) (char= #\\ (char (nlk:trimmed statement) 0)))
      (fail "psql's backslash commands are not run; send SQL"))
    (cond ((member keyword +cursor-keywords+ :test #'equal)
           (rows-answer (format nil "~a (~a)" keyword (mode-words)) (read-rows statement)))
          ((member keyword +reading-keywords+ :test #'equal)
           (multiple-value-bind (out err status)
               (psql (list "BEGIN TRANSACTION READ ONLY" statement "ROLLBACK") :quiet t :read-only t
                     :format (if (equal keyword "EXPLAIN") :plain :csv))
             (unless (eql status 0)
               (fail "~a" (psql-failure err status)))
             (if (equal keyword "EXPLAIN")
                 (whole (format nil "EXPLAIN (read-only):~%~a" (string-right-trim '(#\Newline) out)))
                 (rows-answer (format nil "~a (read-only)" keyword) out))))
          ((not (setting :allow-writes))
           (fail "~a does not read, and the postgres section is read-only: this cell runs SELECT, WITH, VALUES, TABLE, EXPLAIN and SHOW; the operator turns allow_writes on to run anything else"
                 (or keyword "this statement")))
          (t (multiple-value-bind (out err status) (psql (list statement))
               (unless (eql status 0)
                 (fail "~a" (psql-failure err status)))
               (let ((text (string-right-trim '(#\Newline) out)))
                 (whole (format nil "~a (writes allowed, committed):~%~a" keyword
                                (if (blank-p text) "done" text)))))))))

;;; --- postgres_explain --------------------------------------------------------

(nlk:define-contract explain
  (:doc "Show the plan PostgreSQL would use for a statement, to find a missing index or a slow join. With analyze it also runs the statement, inside a read-only transaction, and reports real timings.")
  ("sql" :text :required t :doc "one statement to plan")
  ("analyze" :boolean :doc "run it and report actual rows, timings and buffers"))

(define-tool explain (call)
  "postgres_explain: a statement => its plan."
  (let* ((statement (single-statement (explain-sql call)))
         (analyze (eq t (explain-analyze call))))
    (when (equal (first-keyword statement) "EXPLAIN")
      (fail "send the statement without EXPLAIN; set analyze to run it"))
    (multiple-value-bind (out err status)
        (psql (list "BEGIN TRANSACTION READ ONLY"
                    (format nil "EXPLAIN (~:[COSTS~;ANALYZE, BUFFERS~]) ~a" analyze statement)
                    "ROLLBACK")
              :quiet t :read-only t :format :plain)
      (unless (eql status 0)
        (fail "~a" (psql-failure err status)))
      (whole (format nil "plan~:[~; (analyzed, in a read-only transaction)~]:~%~a"
                     analyze (string-right-trim '(#\Newline) out))))))

;;; --- the catalog -------------------------------------------------------------

(defun no-arguments (description)
  "The schema a tool that takes no arguments registers."
  (list :description description
        :parameters (nlk:json-object "type" "object" "properties" (nlk:json-object))))

(define-tool schemas (call)
  "postgres_schemas: the schemas."
  (declare (ignore call))
  (rows-answer "schemas"
               (catalog "SELECT n.nspname AS schema, pg_get_userbyid(n.nspowner) AS owner, (SELECT count(*) FROM pg_class c WHERE c.relnamespace = n.oid AND c.relkind IN ('r','p','v','m','f')) AS relations FROM pg_namespace n WHERE n.nspname !~ '^pg_' AND n.nspname <> 'information_schema' ORDER BY 1")))

(nlk:define-contract tables
  (:doc "List a schema's tables, views, materialized views and foreign tables, with estimated rows, size on disk and comment.")
  ("schema" :string :default "public" :doc "the schema; public when left out"))

(define-tool tables (call)
  "postgres_tables: one schema's relations."
  (let ((schema (if (blank-p (tables-schema call)) "public" (nlk:trimmed (tables-schema call)))))
    (rows-answer (format nil "relations in ~a" schema)
                 (catalog (format nil "SELECT c.relname AS name, CASE c.relkind WHEN 'r' THEN 'table' WHEN 'p' THEN 'partitioned table' WHEN 'v' THEN 'view' WHEN 'm' THEN 'materialized view' WHEN 'f' THEN 'foreign table' END AS kind, CASE WHEN c.reltuples < 0 THEN NULL ELSE c.reltuples::bigint END AS estimated_rows, pg_size_pretty(pg_total_relation_size(c.oid)) AS size, obj_description(c.oid, 'pg_class') AS comment FROM pg_class c JOIN pg_namespace n ON n.oid = c.relnamespace WHERE n.nspname = ~a AND c.relkind IN ('r','p','v','m','f') ORDER BY 1"
                                  (literal schema))))))

(nlk:define-contract describe-relation
  (:doc "Describe a table or view: each column's type, nullability, default and comment, then its constraints (primary key, foreign keys, unique, check).")
  ("table" :text :required t :doc "the table's name, optionally schema-qualified like public.users")
  ("schema" :string :doc "the schema; public, or the table's qualifier, when left out"))

(define-tool describe-relation (call)
  "postgres_describe: one table's columns and constraints."
  (multiple-value-bind (table schema) (table-and-schema (describe-relation-table call) (describe-relation-schema call))
    (let* ((where (format nil "n.nspname = ~a AND c.relname = ~a" (literal schema) (literal table)))
           (columns (catalog (format nil "SELECT a.attname AS column, format_type(a.atttypid, a.atttypmod) AS type, CASE WHEN a.attnotnull THEN 'not null' ELSE 'null' END AS nullable, pg_get_expr(d.adbin, d.adrelid) AS default, col_description(a.attrelid, a.attnum) AS comment FROM pg_attribute a JOIN pg_class c ON c.oid = a.attrelid JOIN pg_namespace n ON n.oid = c.relnamespace LEFT JOIN pg_attrdef d ON d.adrelid = a.attrelid AND d.adnum = a.attnum WHERE ~a AND a.attnum > 0 AND NOT a.attisdropped ORDER BY a.attnum" where))))
      (if (< (length (csv-records columns)) 2)
          (format nil "no table or view ~a in schema ~a; postgres_tables lists them" table schema)
          (let ((constraints (catalog (format nil "SELECT k.conname AS constraint, pg_get_constraintdef(k.oid) AS definition FROM pg_constraint k JOIN pg_class c ON c.oid = k.conrelid JOIN pg_namespace n ON n.oid = c.relnamespace WHERE ~a ORDER BY k.contype, 1" where))))
            (format nil "~a~%~%~a" (rows-answer (format nil "~a.~a columns" schema table) columns)
                    (rows-answer "constraints" constraints)))))))

(nlk:define-contract indexes
  (:doc "List a table's indexes with their full definitions.")
  ("table" :text :required t :doc "the table's name, optionally schema-qualified like public.users")
  ("schema" :string :doc "the schema; public, or the table's qualifier, when left out"))

(define-tool indexes (call)
  "postgres_indexes: one table's indexes."
  (multiple-value-bind (table schema) (table-and-schema (indexes-table call) (indexes-schema call))
    (rows-answer (format nil "indexes on ~a.~a" schema table)
                 (catalog (format nil "SELECT indexname AS index, indexdef AS definition FROM pg_indexes WHERE schemaname = ~a AND tablename = ~a ORDER BY 1"
                                  (literal schema) (literal table))))))
