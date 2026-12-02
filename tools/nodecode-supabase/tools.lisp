;;;; tools.lisp --- the Supabase tools: projects, tables, SQL, selects, migrations, logs.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Each tool makes one call to the Management API or the project's Data
;;;; API and reads the answer down to plain lines: projects one per line,
;;;; rows as a table capped at max_rows, the whole answer at max_chars.
;;;; Every answer and every refusal is scrubbed of both keys. SQL reads go to
;;;; the read-only endpoint, which runs them as supabase_read_only_user; a
;;;; statement that writes needs the call's write and the section's
;;;; allow_writes both.

(in-package #:nodecode-supabase)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has both keys scrubbed."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (handler-case (scrub (progn ,@body))
         (supabase-error (condition)
           (error 'supabase-error :detail (scrub (supabase-error-detail condition))))))))

(defun no-arguments (description)
  "The schema a tool that takes no arguments registers."
  (list :description description
        :parameters (nlk:json-object "type" "object"
                                     "properties" (nlk:json-object))))

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun text (object &rest keys)
  "The value at KEYS as a one-line string, or NIL when there is none."
  (let ((found (apply #'field object keys)))
    (cond ((and (stringp found) (plusp (length (nlk:trimmed found)))) (nlk:one-line found))
          ((realp found) (princ-to-string found))
          (t nil))))

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun listed (value)
  "VALUE, a decoded JSON array, as a list; anything else is the empty list."
  (if (and (vectorp value) (not (stringp value))) (coerce value 'list) '()))

(defun whole (text)
  "TEXT scrubbed, then cut at the section's max_chars, saying so when it
is: a key the cut would split is gone before the cut is made."
  (let ((limit (setting :max-chars))
        (text (scrub text)))
    (if (> (length text) limit)
        (format nil "~a~%[clipped at ~d of ~d characters, the supabase section's max_chars]" (subseq text 0 limit) limit (length text))
        text)))

(defun cell-text (value)
  "One decoded JSON VALUE as the text a table cell shows, on one line and
at most 300 characters, scrubbed before it is cut."
  (nlk:clip (scrub (nlk:one-line
             (cond ((eq value :null) "NULL")
                   ((eq value t) "true")
                   ((null value) "false")
                   ((stringp value) value)
                   ((realp value) (princ-to-string value))
                   (t (or (ignore-errors (nlk:encode-json-object value)) (princ-to-string value))))))
            300))

(defun columns-of (rows)
  "The keys of ROWS, decoded JSON objects, in the order they first appear."
  (let ((columns '()))
    (dolist (row rows (nreverse columns))
      (when (hash-table-p row)
        (maphash (lambda (key value)
                   (declare (ignore value))
                   (unless (member key columns :test #'equal) (push key columns)))
                 row)))))

(defun rows-table (rows)
  "ROWS as a header line and one line per row, cells split by |."
  (let ((columns (columns-of rows)))
    (with-output-to-string (stream)
      (format stream "~{~a~^ | ~}" columns)
      (dolist (row rows)
        (format stream "~%~{~a~^ | ~}"
                (mapcar (lambda (column)
                          (multiple-value-bind (value present) (and (hash-table-p row) (gethash column row))
                            (if present (cell-text value) "")))
                        columns))))))

(defun rows-answer (heading rows &key note)
  "HEADING, how many ROWS there are, and the first max_rows of them as a table."
  (let* ((rows (if (listp rows) rows (listed rows)))
         (limit (setting :max-rows))
         (shown (subseq rows 0 (min limit (length rows)))))
    (whole (format nil "~a: ~d row~:p~@[, showing the first ~d (the supabase section's max_rows)~]~@[~%~a~]~@[~%~a~]"
                   heading (length rows) (and (> (length rows) limit) limit) note
                   (and shown (rows-table shown))))))

;;; --- supabase_projects -----------------------------------------------------

(defun project-line (project)
  "One project of the Management API's list as a line."
  (format nil "~a  ~a  ~a  ~a~@[  postgres ~a~]~@[  org ~a~]~@[  created ~a~]"
          (or (text project "ref") (text project "id") "?") (or (text project "name") "(unnamed)")
          (or (text project "region") "?") (or (text project "status") "?")
          (text project "database" "version") (text project "organization_slug")
          (let ((created (text project "created_at"))) (and created (subseq created 0 (min 10 (length created)))))))

(define-tool list-projects (call)
  "supabase_projects: every project the access token reaches."
  (declare (ignore call))
  (let ((projects (listed (call-api :get "/v1/projects"))))
    (whole (format nil "~d Supabase project~:p (ref  name  region  status):~{~%~a~}"
                   (length projects) (mapcar #'project-line projects)))))

;;; --- supabase_tables -------------------------------------------------------

(nlk:define-contract tables
  (:doc "List a Supabase project's tables: schema, name, whether row level security is on (and forced), the planner's row estimate and the size on disk.")
  ("project_ref" :string :doc "the project, twenty lowercase letters; the section's project_ref when left out")
  ("schemas" :array :of :string :doc "the schemas to list, e.g. [\"public\", \"auth\"]; [\"public\"] when left out"))

(defun tables-sql (schemas)
  "The catalog query that lists SCHEMAS' tables, every name schema qualified
as the read-only endpoint requires."
  (format nil "select n.nspname as schema, c.relname as table, case c.relkind when 'p' then 'partitioned' else 'table' end as kind, c.relrowsecurity as rls, c.relforcerowsecurity as rls_forced, case when c.reltuples < 0 then null else c.reltuples::bigint end as rows_estimate, pg_catalog.pg_size_pretty(pg_catalog.pg_total_relation_size(c.oid)) as size from pg_catalog.pg_class c join pg_catalog.pg_namespace n on n.oid = c.relnamespace where c.relkind in ('r', 'p') and not c.relispartition and n.nspname in (~{~a~^, ~}) order by 1, 2"
          (mapcar #'literal schemas)))

(define-tool list-tables (call)
  "supabase_tables: a project's tables with RLS and row estimates."
  (let* ((ref (project-ref (tables-project-ref call)))
         (given (remove-if #'blank-p (coerce (or (tables-schemas call) '()) 'list)))
         (schemas (if given (mapcar (lambda (schema) (identifier schema "each of schemas")) given) '("public")))
         (rows (listed (call-api :post (format nil "/v1/projects/~a/database/query/read-only" ref)
                                 :body (nlk:json-object "query" (tables-sql schemas)
                                                        "disable_statement_timeout" nil)))))
    (rows-answer (format nil "Tables of ~a in ~{~a~^, ~} (rls: row level security on; rows_estimate: the planner's, NULL before the first analyze)" ref schemas)
                 rows)))

;;; --- supabase_query --------------------------------------------------------

(nlk:define-contract run-sql
  (:doc "Run one SQL statement on a Supabase project's Postgres through the Management API. A read (SELECT, WITH, VALUES, TABLE, EXPLAIN, SHOW) runs as the read-only role supabase_read_only_user; name every table with its schema (public.orders). A statement that changes anything needs write: true and the operator's allow_writes.")
  ("sql" :text :required t :doc "one SQL statement; tables schema-qualified, e.g. select id, email from public.users limit 10")
  ("project_ref" :string :doc "the project, twenty lowercase letters; the section's project_ref when left out")
  ("write" :boolean :slot write-mode :doc "true to run a statement that changes data or schema, outside the read-only role; refused unless the supabase section's allow_writes is on"))

(define-tool run-sql (call)
  "supabase_query: one statement, read-only unless the call and the section both allow writing."
  (let* ((ref (project-ref (run-sql-project-ref call)))
         (sql (single-statement (run-sql-sql call)))
         (write (eq t (run-sql-write-mode call))))
    (cond ((and write (not (setting :allow-writes)))
           (fail "write is refused: the supabase section's allow_writes is off, so every statement runs read-only. The operator turns it on in the config"))
          ((and (not write) (not (reads-p sql)))
           (fail "this statement opens with ~a, not a read (SELECT, WITH, VALUES, TABLE, EXPLAIN, SHOW): ~a"
                 (or (first-keyword sql) "no keyword")
                 (if (setting :allow-writes)
                     "pass write: true to run it outside the read-only role"
                     "writes are off (the supabase section's allow_writes), so it is not sent"))))
    (let ((rows (call-api :post (if write
                                    (format nil "/v1/projects/~a/database/query" ref)
                                    (format nil "/v1/projects/~a/database/query/read-only" ref))
                          :body (if write
                                    (nlk:json-object "query" sql "read_only" nil "disable_statement_timeout" nil)
                                    (nlk:json-object "query" sql "disable_statement_timeout" nil)))))
      (rows-answer (format nil "~a on ~a" (if write "Ran with writes allowed" "Read-only (supabase_read_only_user)") ref)
                   (cond ((hash-table-p rows) (list rows))
                         (t (listed rows)))))))

;;; --- supabase_select -------------------------------------------------------

(nlk:define-contract select-rows
  (:doc "Read rows of one table through the section's project's Data API (PostgREST), as the API key's role, so row level security applies to a publishable key. Filters are ANDed.")
  ("table" :string :required t :doc "the table or view, a plain name, e.g. orders")
  ("schema" :string :doc "its schema; public when left out (another schema must be exposed in the project's Data API settings)")
  ("columns" :array :of :string :doc "the columns to return, e.g. [\"id\", \"email\"]; every column when left out")
  ("filters" :array :of :object :doc "conditions, each {\"column\": \"status\", \"op\": \"eq\", \"value\": \"paid\"}; op is eq, neq, gt, gte, lt, lte, like, ilike (* or % as wildcard), is (null, true, false, unknown) or in (value an array)")
  ("order" :array :of :string :doc "sort keys, each column, column.asc or column.desc, optionally .nullsfirst or .nullslast, e.g. [\"created_at.desc\"]")
  ("limit" :integer :doc "how many rows, 1 to the section's max_rows (its default)")
  ("offset" :integer :doc "rows to skip first, for the next page"))

(defparameter +operators+ '("eq" "neq" "gt" "gte" "lt" "lte" "like" "ilike" "is" "in")
  "The PostgREST operators a filter may use.")

(defparameter +reserved-names+ '("select" "order" "limit" "offset" "and" "or" "not" "on_conflict" "columns")
  "Query parameter names PostgREST reads as its own, never as a column.")

(defun column-name (text what)
  "TEXT as a column PostgREST may filter or sort on: a plain name that is
not one of its own query parameters."
  (let ((name (identifier text what)))
    (when (member name +reserved-names+ :test #'string-equal)
      (fail "~a ~s is a name PostgREST reads as its own parameter; it cannot be filtered on here" what name))
    name))

(defun scalar-text (value what)
  "VALUE, a JSON string, number or boolean, as the text PostgREST compares."
  (cond ((stringp value) value)
        ((integerp value) (princ-to-string value))
        ((realp value) (let ((*read-default-float-format* 'double-float)) (princ-to-string value)))
        ((eq value t) "true")
        ((null value) "false")
        (t (fail "~a must be a string, a number or a boolean, got ~a" what (cell-text value)))))

(defun in-list (values)
  "VALUES as PostgREST's in list, (\"a\",\"b\"): each one double-quoted, its
backslashes and double quotes escaped, so a comma or parenthesis inside
stays inside."
  (let ((items (listed values)))
    (when (null items)
      (fail "an in filter's value is a non-empty array, e.g. [\"paid\", \"refunded\"]"))
    (format nil "(~{~a~^,~})"
            (mapcar (lambda (item)
                      (with-output-to-string (stream)
                        (write-char #\" stream)
                        (loop for c across (scalar-text item "each value of an in filter")
                              do (when (find c "\\\"") (write-char #\\ stream))
                                 (write-char c stream))
                        (write-char #\" stream)))
                    items))))

(defun filter-pair (filter)
  "FILTER, {column, op, value}, as one (COLUMN . op.value) query pair."
  (unless (hash-table-p filter)
    (fail "each filter is an object {\"column\": ..., \"op\": ..., \"value\": ...}"))
  (let* ((column (column-name (gethash "column" filter) "a filter's column"))
         (op (let ((op (gethash "op" filter)))
               (and (stringp op) (string-downcase (nlk:trimmed op)))))
         (value (gethash "value" filter)))
    (unless (member op +operators+ :test #'string=)
      (fail "a filter's op is one of ~{~a~^, ~}; got ~s" +operators+ (gethash "op" filter)))
    (unless (nth-value 1 (gethash "value" filter))
      (fail "the filter on ~a has no value" column))
    (cons column
          (format nil "~a.~a" op
                  (cond ((string= op "is")
                         (let ((word (cond ((eq value :null) "null") ((eq value t) "true")
                                           ((and (null value) (nth-value 1 (gethash "value" filter))) "false")
                                           ((stringp value) (string-downcase (nlk:trimmed value))))))
                           (unless (member word '("null" "true" "false" "unknown") :test #'equal)
                             (fail "an is filter's value is null, true, false or unknown"))
                           word))
                        ((string= op "in") (in-list value))
                        ((eq value :null) (fail "a ~a filter compares with a value; use op is for null" op))
                        (t (scalar-text value "a filter's value")))))))

(defun order-key (text)
  "TEXT, column[.asc|.desc][.nullsfirst|.nullslast], checked."
  (let* ((parts (uiop:split-string (nlk:trimmed (or text "")) :separator '(#\.)))
         (column (column-name (first parts) "an order column")))
    (dolist (part (rest parts))
      (unless (member part '("asc" "desc" "nullsfirst" "nullslast") :test #'string=)
        (fail "an order key is column, column.asc or column.desc, then optionally .nullsfirst or .nullslast; got ~s" text)))
    (format nil "~a~{.~a~}" column (rest parts))))

(define-tool select-rows (call)
  "supabase_select: rows of one table through PostgREST."
  (let* ((table (identifier (select-rows-table call) "table"))
         (schema (if (blank-p (select-rows-schema call)) "public" (identifier (select-rows-schema call) "schema")))
         (columns (let ((given (remove-if #'blank-p (coerce (or (select-rows-columns call) '()) 'list))))
                    (if given
                        (mapcar (lambda (c) (if (string= "*" (nlk:trimmed c)) "*" (identifier c "each of columns"))) given)
                        '("*"))))
         (filters (mapcar #'filter-pair (coerce (or (select-rows-filters call) '()) 'list)))
         (order (mapcar #'order-key (remove-if #'blank-p (coerce (or (select-rows-order call) '()) 'list))))
         (max (setting :max-rows))
         (limit (let ((given (select-rows-limit call)))
                  (cond ((null given) max)
                        ((and (integerp given) (<= 1 given max)) given)
                        (t (fail "limit is 1 to ~d (the supabase section's max_rows), got ~s" max given)))))
         (offset (let ((given (select-rows-offset call)))
                   (cond ((null given) nil)
                         ((and (integerp given) (>= given 0)) given)
                         (t (fail "offset is a count of rows, 0 or more, got ~s" given)))))
         (rows (listed (call-rest table
                                  (append (list (cons "select" (format nil "~{~a~^,~}" columns)))
                                          filters
                                          (and order (list (cons "order" (format nil "~{~a~^,~}" order))))
                                          (list (cons "limit" (princ-to-string limit)))
                                          (and offset (list (cons "offset" (princ-to-string offset)))))
                                  :schema schema))))
    (rows-answer (format nil "~a.~a" schema table) rows
                 :note (and (= (length rows) limit)
                            (format nil "(more rows may follow: offset ~d reads the next page)" (+ limit (or offset 0)))))))

;;; --- supabase_migrations ---------------------------------------------------

(nlk:define-contract migrations
  (:doc "List the migrations applied to a Supabase project's database, newest first: version and name.")
  ("project_ref" :string :doc "the project, twenty lowercase letters; the section's project_ref when left out"))

(define-tool list-migrations (call)
  "supabase_migrations: the migration history, newest first."
  (let* ((ref (project-ref (migrations-project-ref call)))
         (all (sort (listed (call-api :get (format nil "/v1/projects/~a/database/migrations" ref)))
                    #'string> :key (lambda (m) (or (text m "version") ""))))
         (limit (setting :max-rows)))
    (whole (format nil "~d migration~:p applied to ~a, newest first~@[ (the newest ~d, the supabase section's max_rows)~]:~{~%~a~}"
                   (length all) ref (and (> (length all) limit) limit)
                   (mapcar (lambda (m) (format nil "~a  ~a" (or (text m "version") "?") (or (text m "name") "")))
                           (subseq all 0 (min limit (length all))))))))

;;; --- supabase_logs ---------------------------------------------------------

(nlk:define-contract logs
  (:doc "Read a Supabase project's recent logs (edge, Postgres, auth, functions, storage, realtime...), newest first, from the unified logs stream; at most the last 24 hours.")
  ("project_ref" :string :doc "the project, twenty lowercase letters; the section's project_ref when left out")
  ("source" :string :doc "the log source: edge_logs (the default), postgres_logs, auth_logs, function_logs, function_edge_logs, storage_logs, realtime_logs, postgrest_logs, supavisor_logs")
  ("minutes" :integer :doc "how far back to read, 1 to 1440 (24 hours); 60 when left out")
  ("search" :text :slot search-text :doc "only entries whose message holds this text, any case")
  ("limit" :integer :doc "how many entries, 1 to the section's max_rows; 50 or max_rows when left out")
  ("sql" :text :doc "instead of source, search and limit: your own ClickHouse SQL over the table logs, e.g. select timestamp, event_message from logs where source_name = 'auth_logs' order by timestamp desc limit 20"))

(defvar *clock* 'get-universal-time
  "What tells the time a log window ends at, as a universal time.")

(defun iso-time (universal)
  "UNIVERSAL as 2026-01-31T12:00:00Z."
  (multiple-value-bind (second minute hour day month year) (decode-universal-time universal 0)
    (format nil "~4,'0d-~2,'0d-~2,'0dT~2,'0d:~2,'0d:~2,'0dZ" year month day hour minute second)))

(defun clickhouse-string (text)
  "TEXT as a ClickHouse string literal, its backslashes and quotes escaped."
  (with-output-to-string (stream)
    (write-char #\' stream)
    (loop for c across text
          do (when (find c "\\'") (write-char #\\ stream))
             (write-char c stream))
    (write-char #\' stream)))

(defun logs-query (source search limit)
  "The ClickHouse SQL that reads SOURCE's newest LIMIT entries, holding SEARCH when given."
  (format nil "select timestamp, event_message from logs where source_name = ~a~@[ and positionCaseInsensitive(event_message, ~a) > 0~] order by timestamp desc limit ~d"
          (clickhouse-string source) (and search (clickhouse-string search)) limit))

(define-tool read-logs (call)
  "supabase_logs: recent log entries of one source."
  (let* ((ref (project-ref (logs-project-ref call)))
         (minutes (let ((given (logs-minutes call)))
                    (cond ((null given) 60)
                          ((and (integerp given) (<= 1 given 1440)) given)
                          (t (fail "minutes is 1 to 1440 (Supabase reads at most 24 hours), got ~s" given)))))
         (source (if (blank-p (logs-source call)) "edge_logs" (string-downcase (identifier (logs-source call) "source"))))
         (max (setting :max-rows))
         (limit (let ((given (logs-limit call)))
                  (cond ((null given) (min 50 max))
                        ((and (integerp given) (<= 1 given max)) given)
                        (t (fail "limit is 1 to ~d (the supabase section's max_rows), got ~s" max given)))))
         (custom (and (not (blank-p (logs-sql call))) (nlk:trimmed (logs-sql call))))
         (sql (or custom (logs-query source (and (not (blank-p (logs-search-text call))) (logs-search-text call)) limit)))
         (end (funcall *clock*))
         (object (call-api :get (format nil "/v1/projects/~a/analytics/endpoints/logs" ref)
                           :params (list (cons "sql" sql)
                                         (cons "iso_timestamp_start" (iso-time (- end (* 60 minutes))))
                                         (cons "iso_timestamp_end" (iso-time end)))))
         (problem (field object "error")))
    (when problem
      (fail "Supabase's logs refused the query: ~a"
            (nlk:clip (scrub (nlk:one-line (or (and (stringp problem) problem) (text problem "message") (cell-text problem)))) 500)))
    (rows-answer (if custom
                     (format nil "Logs of ~a, your query over the last ~d minute~:p" ref minutes)
                     (format nil "~a of ~a, last ~d minute~:p, newest first~@[, holding ~s~]" source ref minutes
                             (and (not (blank-p (logs-search-text call))) (logs-search-text call))))
                 (listed (field object "result")))))
