;;;; cell.lisp --- the primer, the section, the connection, the /postgres command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "postgres": {"command": "psql", "url_env": "POSTGRES_URL",
;;;;                "allow_writes": false, "timeout_seconds": 30,
;;;;                "max_rows": 200, "max_chars": 30000}
;;;; A vetoed section ("enabled": false) installs nothing. The connection URL
;;;; is read from the environment variable url_env names (or, second, the
;;;; section's url); the model never sees or chooses it.

(in-package #:nodecode-postgres)

(defparameter +primer+
  "PostgreSQL is available through the nodecode-postgres cell: one database the operator
connected, through psql.
  postgres_schemas   the schemas, with owners and relation counts.
  postgres_tables    one schema's tables and views, with estimated rows and size.
  postgres_describe  one table's columns (type, null, default) and constraints.
  postgres_indexes   one table's indexes.
  postgres_explain   a statement's plan; analyze runs it read-only for real timings.
  postgres_query     one statement => its rows as CSV, up to max_rows.
How to work: look before you query - postgres_tables, then postgres_describe the tables you
need, then one focused SELECT with the columns and a LIMIT you need. One statement per call.
The cell is read-only unless the operator turned allow_writes on: SELECT, WITH, VALUES,
TABLE, EXPLAIN and SHOW run inside a read-only transaction, anything else is refused. The
connection URL and password are never shown in any answer. The operator checks the
connection with /postgres."
  "What (help :postgres) answers while the cell runs.")

(defun read-settings (values table)
  "The declared VALUES, plus the URL: the environment variable url_env
names first, a literal url second, NIL when neither holds one."
  (declare (ignore table))
  (let* ((env (nlk:trimmed (or (getf values :url-env) "")))
         (literal (nlk:trimmed (or (getf values :url) "")))
         (from-env (and (plusp (length env))
                        (let ((value (nle::credential-env env)))
                          (and value (plusp (length (nlk:trimmed value)))
                               (nlk:trimmed value))))))
    (list* :url (or from-env (and (plusp (length literal)) literal))
           values)))

(defun run-command (args session-id)
  "One /postgres invocation: the server, the user, and the mode."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (handler-case
          (let* ((out (catalog "SELECT current_user AS user, current_database() AS database, split_part(version(), ' ', 2) AS version, pg_is_in_recovery() AS replica"))
                 (row (car (second (csv-records out)))))
            (scrub (format nil "psql reached PostgreSQL ~a as ~a, database ~a~:[~;, a read replica~]; this cell is ~a"
                           (third row) (first row) (second row) (equal (fourth row) "t") (mode-words))))
        (postgres-error (condition) (scrub (postgres-error-detail condition))))
      (format nil "/postgres takes nothing, and checks the connection; it read ~s" args)))

(nle:define-cell postgres
  (:section ("postgres")
    (:guide "install the PostgreSQL client (psql 12 or later) and put a postgresql://user:password@host:5432/dbname URL in the environment variable url_env names (POSTGRES_URL); a read-only role is the safest user")
    ("command" :string :default "psql"
     :doc "the psql binary: a name on PATH or an absolute path")
    ("url_env" :env :default "POSTGRES_URL"
     :doc "the environment variable holding the connection URL")
    ("url" :secret
     :doc "a URL written here instead of named in url_env; the environment variable wins")
    ("allow_writes" :boolean :default nil
     :doc "run statements that do not read (INSERT, UPDATE, DELETE, DDL), committed")
    ("timeout_seconds" :integer :default 30 :min 1
     :doc "one statement's statement_timeout, and the psql run's ceiling")
    ("max_rows" :integer :default 200 :min 1
     :doc "how many rows one answer fetches")
    ("max_chars" :integer :default 30000 :min 1000
     :doc "how many characters one answer carries"))
  (:settings #'read-settings)
  (:help :postgres
         "postgres: PostgreSQL schemas, tables, plans and queries through psql, read-only by default - (help :postgres)"
         +primer+)
  (:tool "postgres_schemas"
         (no-arguments "List the database's schemas (system schemas left out), with owner and how many tables and views each holds.")
         #'schemas)
  (:tool "postgres_tables" (nlk:contract 'tables) #'tables)
  (:tool "postgres_describe" (nlk:contract 'describe-relation) #'describe-relation)
  (:tool "postgres_indexes" (nlk:contract 'indexes) #'indexes)
  (:tool "postgres_explain" (nlk:contract 'explain) #'explain)
  (:tool "postgres_query" (nlk:contract 'query) #'query)
  (:command "postgres" 'run-command
            :description "PostgreSQL: check the connection and the mode"
            :session nil))
