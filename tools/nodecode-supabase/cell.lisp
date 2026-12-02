;;;; cell.lisp --- the primer, the section, the keys, the /supabase command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "supabase": {"access_token_env": "SUPABASE_ACCESS_TOKEN",
;;;;                "project_ref": "abcdefghijklmnopqrst",
;;;;                "api_key_env": "SUPABASE_KEY", "allow_writes": false}
;;;; A vetoed section ("enabled": false) installs nothing. Each key is read
;;;; from the environment variable its *_env setting names (or, second, the
;;;; section's literal) and sent only in a header.

(in-package #:nodecode-supabase)

(defparameter +primer+
  "Supabase is available through the nodecode-supabase cell: the operator's projects through the
Management API, and the configured project's tables through its Data API (PostgREST).
  supabase_projects    every project the access token reaches: ref, name, region, status.
  supabase_tables      a project's tables: schema, row level security on or off, row estimate, size.
  supabase_query       one SQL statement. A read runs through the read-only endpoint as the role
                       supabase_read_only_user; name tables with their schema (public.orders).
                       A statement that changes anything needs write: true AND the operator's
                       allow_writes; it is refused otherwise.
  supabase_select      rows of one table through PostgREST, as the API key's role (row level
                       security applies to a publishable key): columns, filters, order, limit.
  supabase_migrations  the applied migrations, newest first.
  supabase_logs        recent log entries of one source (edge_logs, postgres_logs, auth_logs,
                       function_logs...), up to 24 hours back, or your own ClickHouse SQL.
How to work: supabase_projects first when no project_ref is set; supabase_tables before a query;
LIMIT every query; one statement per call. Answers carry at most max_rows rows. The keys are
never shown in any answer. The operator checks the connection with /supabase."
  "What (help :supabase) answers while the cell runs.")

(defun credential (values env-key literal-key)
  "The credential the environment variable VALUES' ENV-KEY names, else the
literal at LITERAL-KEY, else NIL."
  (let* ((env (nlk:trimmed (or (getf values env-key) "")))
         (literal (nlk:trimmed (or (getf values literal-key) "")))
         (from-env (and (plusp (length env))
                        (let ((value (nle::credential-env env)))
                          (and value (plusp (length (nlk:trimmed value)))
                               (nlk:trimmed value))))))
    (or from-env (and (plusp (length literal)) literal))))

(defun read-settings (values table)
  "The declared VALUES, with :access-token and :api-key read: each from the
environment variable its *_env names first, its literal second, NIL when
neither holds one."
  (declare (ignore table))
  (list* :access-token (credential values :access-token-env :access-token)
         :api-key (credential values :api-key-env :api-key)
         values))

(defun run-command (args session-id)
  "One /supabase invocation: the projects the access token reaches, which
proves it, and whether the Data API key is set."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (handler-case
          (let ((projects (listed (call-api :get "/v1/projects")))
                (ref (nlk:trimmed (or (setting :project-ref) ""))))
            (scrub (format nil "Supabase's Management API at ~a accepted the access token: ~d project~:p~@[; project_ref ~a~]~@[ (~a)~]. Data API key: ~a. Writes: ~a."
                           (base-url) (length projects) (and (plusp (length ref)) ref)
                           (let ((project (find ref projects :key (lambda (p) (text p "ref")) :test #'equal)))
                             (and project (text project "name")))
                           (if (api-key) "set (never shown)" "not set, so supabase_select cannot run")
                           (if (setting :allow-writes) "allowed when a call asks (allow_writes is on)" "off"))))
        (supabase-error (condition) (scrub (supabase-error-detail condition))))
      (format nil "/supabase takes nothing, and checks the access token by listing the projects it reaches; it read ~s" args)))

(nle:define-cell supabase
  (:section ("supabase")
    (:guide "create a personal access token at https://supabase.com/dashboard/account/tokens and put it in the environment variable access_token_env names (SUPABASE_ACCESS_TOKEN); for supabase_select also set project_ref and the project's publishable key in SUPABASE_KEY")
    ("base_url" :string :default "https://api.supabase.com"
     :doc "where the Management API answers: https://, or http:// on this machine")
    ("access_token_env" :env :default "SUPABASE_ACCESS_TOKEN"
     :doc "the environment variable holding the personal access token")
    ("access_token" :secret
     :doc "a token written here instead of named in access_token_env; the environment variable wins")
    ("project_ref" :string :default ""
     :doc "the default project, twenty lowercase letters; supabase_select always reads this one")
    ("project_url" :string :default ""
     :doc "where the project's Data API answers; https://<project_ref>.supabase.co when empty")
    ("api_key_env" :env :default "SUPABASE_KEY"
     :doc "the environment variable holding the project's API key for the Data API (publishable or anon keeps row level security on)")
    ("api_key" :secret
     :doc "a key written here instead of named in api_key_env; the environment variable wins")
    ("allow_writes" :boolean :default nil
     :doc "let supabase_query run a statement that changes anything when the call passes write: true")
    ("timeout" :integer :default 60 :min 1
     :doc "how long one API call may take, in seconds")
    ("max_rows" :integer :default 100 :min 1
     :doc "the most rows (or log entries, or migrations) one answer carries")
    ("max_chars" :integer :default 30000 :min 1000
     :doc "how many characters one answer carries in all"))
  (:settings #'read-settings)
  (:help :supabase
         "supabase: Supabase projects, tables, read-only SQL, selects, migrations and logs - (help :supabase)"
         +primer+)
  (:tool "supabase_projects"
         (no-arguments "List every Supabase project the access token reaches: ref, name, region, status, Postgres version.")
         #'list-projects)
  (:tool "supabase_tables" (nlk:contract 'tables) #'list-tables)
  (:tool "supabase_query" (nlk:contract 'run-sql) #'run-sql)
  (:tool "supabase_select" (nlk:contract 'select-rows) #'select-rows)
  (:tool "supabase_migrations" (nlk:contract 'migrations) #'list-migrations)
  (:tool "supabase_logs" (nlk:contract 'logs) #'read-logs)
  (:command "supabase" 'run-command
            :description "Supabase: check the access token by listing its projects"
            :session nil))
