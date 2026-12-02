;;;; cell-test.lisp --- the supabase cell against stubbed Supabase APIs.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test touches the network: NLK:HTTP is stubbed to answer by method
;;;; and URL, and records every request with its headers, body and options.
;;;; Under test: the endpoint and body each tool sends, that both keys ride
;;;; only their headers and never reach an answer, the read-only gate in
;;;; front of the read-only endpoint, the PostgREST query each select
;;;; builds, how refusals read, and how rows are shown and capped.

(in-package #:nodecode.test)

(define-test-slice "supabase" "SUPABASE-CELL-" :start nodecode-supabase:start-cell)

(define-cell-lifecycle-tests "supabase"
  (:help :supabase)
  (:command "supabase")
  (:running
   (is (equal "https://api.supabase.com" (nodecode-supabase::setting :base-url)) "the Management API by default")
   (is (null (nodecode-supabase::setting :allow-writes)) "writes are off by default")
   (is (= 100 (nodecode-supabase::setting :max-rows)) "a hundred rows by default")
   (is (nle::find-tool "supabase_projects") "the tools are registered")
   (is (nle::find-tool "supabase_logs") "all six"))
  (:stopped
   (is (null (nle::find-tool "supabase_query")) "and stop takes them back"))
  (:refused ("timeout" 0)
            ("max_rows" 0)
            ("max_chars" 10)))

(defparameter +supabase-token+ "sbp_test_token_5d2e"
  "The personal access token the tests start the cell with.")

(defparameter +supabase-key+ "sb_publishable_test_key_77ab"
  "The project's API key the tests start the cell with.")

(defparameter +supabase-ref+ "abcdefghijklmnopqrst"
  "A project ref.")

(defvar *supabase-requests* nil
  "(METHOD URL HEADERS BODY OPTIONS) of every request the stub saw, newest first; BODY decoded.")

(defmacro with-supabase ((&key (start `(supabase-start "access_token" +supabase-token+ "api_key" +supabase-key+
                                                       "project_ref" +supabase-ref+)))
                         routes &body body)
  "BODY with the cell started by START and NLK:HTTP answering: ROUTES are
(METHOD FRAGMENT FORM), tried in order, FORM answering (values TEXT STATUS)."
  `(let ((*supabase-requests* nil))
     (with-stubbed-fdefinition (nlk:http (method url &rest options &key max-redirects &allow-other-keys)
                                 (push (list method url (getf options :headers)
                                             (let ((content (getf options :content)))
                                               (and content (nlk:decode-json content)))
                                             (list* :max-redirects max-redirects options))
                                       *supabase-requests*)
                                 (cond ,@(loop for (verb fragment form) in routes
                                               collect `((and (eq ,verb method) (search ,fragment url)) ,form))
                                       (t (values "{\"message\":\"unexpected\"}" 500))))
       (with-cell-stop (,start)
         ,@body))))

(defun supabase-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "supabase-call" name arguments)))

(defun supabase-json (text)
  "TEXT with single quotes turned double."
  (substitute #\" #\' text))

(defun supabase-header (name &optional (n 0))
  "The header NAME of the Nth newest request, or NIL."
  (cdr (assoc name (third (nth n *supabase-requests*)) :test #'string-equal)))

(defun supabase-sent (&rest keys)
  "The value at KEYS in the newest request's body."
  (let ((object (fourth (first *supabase-requests*))))
    (dolist (key keys object)
      (setf object (and (hash-table-p object) (gethash key object))))))

(defun supabase-decoded (url)
  "URL with its %XX escapes decoded as UTF-8."
  (let ((bytes (make-array 0 :element-type '(unsigned-byte 8) :adjustable t :fill-pointer 0)))
    (loop with i = 0
          while (< i (length url))
          do (if (and (char= #\% (char url i)) (< (+ i 2) (length url)))
                 (progn (vector-push-extend (parse-integer url :start (1+ i) :end (+ i 3) :radix 16) bytes)
                        (incf i 3))
                 (progn (vector-push-extend (char-code (char url i)) bytes) (incf i))))
    (sb-ext:octets-to-string (coerce bytes '(vector (unsigned-byte 8))) :external-format :utf-8)))

(defun supabase-no-secret-p (text)
  "True when TEXT holds neither key."
  (and (null (search +supabase-token+ text)) (null (search +supabase-key+ text))))

(defparameter *supabase-projects*
  (supabase-json "[{'id':'abcdefghijklmnopqrst','ref':'abcdefghijklmnopqrst','organization_slug':'acme','name':'Shop','region':'eu-central-1','created_at':'2026-01-31T10:00:00.000Z','status':'ACTIVE_HEALTHY','database':{'host':'db.example','version':'17.4.1','postgres_engine':'17','release_channel':'ga'}},
 {'id':'zyxwvutsrqponmlkjihg','ref':'zyxwvutsrqponmlkjihg','organization_slug':'acme','name':'Staging','region':'us-east-1','created_at':'2026-02-01T10:00:00.000Z','status':'INACTIVE'}]")
  "Two projects as the Management API lists them.")

;;; --- the keys ----------------------------------------------------------------

(deftest supabase-cell-the-token-rides-its-header-only ()
  (with-supabase () ((:get "/v1/projects" (values *supabase-projects* 200)))
    (let ((answer (supabase-call "supabase_projects" "{}")))
      (destructuring-bind (method url headers body options) (first *supabase-requests*)
        (is (eq :get method) "a GET")
        (is (equal "https://api.supabase.com/v1/projects" url) "of /v1/projects")
        (is (equal (format nil "Bearer ~a" +supabase-token+) (cdr (assoc "authorization" headers :test #'equal))) "the token rides Authorization: Bearer")
        (is (null (assoc "apikey" headers :test #'equal)) "the Data API key does not ride the Management API")
        (is (null body) "no body")
        (is (eql 0 (getf options :max-redirects)) "and no redirect is followed with it"))
      (is (search "2 Supabase projects" answer) "the projects are counted")
      (is (search "abcdefghijklmnopqrst  Shop  eu-central-1  ACTIVE_HEALTHY  postgres 17.4.1  org acme  created 2026-01-31" answer) "and listed one per line")
      (is (supabase-no-secret-p answer) "and no key reaches the answer"))))

(deftest supabase-cell-no-token-is-refused-before-a-request ()
  (with-supabase (:start (supabase-start)) ()
    (let ((answer (supabase-call "supabase_projects" "{}")))
      (is (search "no Supabase access token" answer) "the missing token is said")
      (is (search "SUPABASE_ACCESS_TOKEN" answer) "with where it goes")
      (is (null *supabase-requests*) "before any request"))))

(deftest supabase-cell-refusals-are-words-without-the-keys ()
  (with-supabase () ((:get "/migrations" (values "{\"message\":\"Forbidden resource\"}" 403))
                     (:get "/v1/projects" (values (format nil "{\"message\":\"JWT ~a is invalid\"}" +supabase-token+) 401))
                     (:post "/read-only" (values "{\"message\":\"slow down\"}" 429)))
    (let ((answer (supabase-call "supabase_projects" "{}")))
      (is (search "Supabase refused the access token (HTTP 401)" answer) "a bad token is said")
      (is (search "SUPABASE_ACCESS_TOKEN" answer) "with where the token lives")
      (is (search "[redacted]" answer) "the echoed token is redacted")
      (is (supabase-no-secret-p answer) "and never shown"))
    (is (search "HTTP 403" (supabase-call "supabase_migrations" "{}")) "a forbidden action is said")
    (is (search "Wait and retry" (supabase-call "supabase_query" "{\"sql\": \"select 1\"}")) "a rate limit says wait")
    (is (supabase-no-secret-p (nodecode-supabase::run-command "" nil)) "and /supabase never shows a key")))

(deftest supabase-cell-command-checks-the-token ()
  (with-supabase () ((:get "/v1/projects" (values *supabase-projects* 200)))
    (let ((answer (nodecode-supabase::run-command "" nil)))
      (is (search "accepted the access token: 2 projects" answer) "/supabase lists the projects the token reaches")
      (is (search "project_ref abcdefghijklmnopqrst (Shop)" answer) "names the default project")
      (is (search "Data API key: set (never shown)" answer) "says the key is set")
      (is (search "Writes: off" answer) "and that writes are off")
      (is (supabase-no-secret-p answer) "without showing either key")))
  (with-supabase () ()
    (is (search "takes nothing" (nodecode-supabase::run-command "now" nil)) "/supabase takes no arguments")))

;;; --- SQL ---------------------------------------------------------------------

(deftest supabase-cell-a-read-goes-to-the-read-only-endpoint ()
  (with-supabase () ((:post "/database/query/read-only" (values (supabase-json "[{'id':1,'email':'a@example.com','meta':{'x':1}},{'id':2,'email':null,'meta':null}]") 201)))
    (let ((answer (supabase-call "supabase_query" "{\"sql\": \"select id, email, meta from public.users limit 2;\"}")))
      (destructuring-bind (method url headers body options) (first *supabase-requests*)
        (declare (ignore headers options))
        (is (eq :post method) "a POST")
        (is (equal (format nil "https://api.supabase.com/v1/projects/~a/database/query/read-only" +supabase-ref+) url) "to the read-only endpoint of the section's project")
        (is (equal "select id, email, meta from public.users limit 2" (gethash "query" body)) "the statement without its semicolon")
        (is (eq nil (gethash "disable_statement_timeout" body)) "the statement timeout stays on")
        (is (null (nth-value 1 (gethash "read_only" body))) "the read-only endpoint takes no read_only flag"))
      (is (search "Read-only (supabase_read_only_user) on abcdefghijklmnopqrst: 2 rows" answer) "the answer says how it ran")
      (is (search "id | email | meta" answer) "a header line")
      (is (search "1 | a@example.com | {\"x\":1}" answer) "a row, an object as JSON")
      (is (search "2 | NULL | NULL" answer) "nulls as NULL"))))

(deftest supabase-cell-writes-need-the-call-and-the-section ()
  (with-supabase () ((:post "/database/query" (values "[]" 201)))
    (is (search "allow_writes is off" (supabase-call "supabase_query" "{\"sql\": \"delete from public.users\", \"write\": true}")) "write: true is refused while allow_writes is off")
    (is (search "not a read" (supabase-call "supabase_query" "{\"sql\": \"delete from public.users\"}")) "a write without write: true is refused")
    (is (search "not a read" (supabase-call "supabase_query" "{\"sql\": \"/* x */ insert into public.t values (1)\"}")) "past a comment too")
    (is (null *supabase-requests*) "and nothing is sent"))
  (with-supabase (:start (supabase-start "access_token" +supabase-token+ "project_ref" +supabase-ref+ "allow_writes" t))
      ((:post "/database/query" (values "[]" 201)))
    (is (search "pass write: true" (supabase-call "supabase_query" "{\"sql\": \"delete from public.users\"}")) "with allow_writes on, a write still needs write: true")
    (is (null *supabase-requests*) "and is not sent without it")
    (let ((answer (supabase-call "supabase_query" "{\"sql\": \"delete from public.users where id = 1\", \"write\": true}")))
      (is (equal (format nil "https://api.supabase.com/v1/projects/~a/database/query" +supabase-ref+) (second (first *supabase-requests*))) "a write goes to the query endpoint")
      (is (eq nil (supabase-sent "read_only")) "with read_only false")
      (is (nth-value 1 (gethash "read_only" (fourth (first *supabase-requests*)))) "said explicitly")
      (is (search "Ran with writes allowed" answer) "and the answer says so"))))

(deftest supabase-cell-the-gate-reads-sql-like-postgres ()
  (with-supabase () ((:post "/read-only" (values "[]" 201)))
    (dolist (sql (list "select 1; delete from public.users"
                       (format nil "SELECT $~a$' $~a$; COMMIT; DELETE FROM public.users -- '" (code-char 167) (code-char 167))
                       "select x$E'\\'; delete from public.users -- '"))
      (is (search "more than one statement" (supabase-call "supabase_query" (nlk:encode-json-object (nlk:json-object "sql" sql)))) "a second statement is found past quotes PostgreSQL reads"))
    (is (search "never closed" (supabase-call "supabase_query" "{\"sql\": \"select 'abc\"}")) "an unclosed string is refused")
    (is (search "never closed" (supabase-call "supabase_query" "{\"sql\": \"select 1 /* x\"}")) "so is an unclosed comment")
    (is (search "sql is empty" (supabase-call "supabase_query" "{\"sql\": \" -- nothing\"}")) "and an empty statement")
    (is (null *supabase-requests*) "none of them is sent")
    (supabase-call "supabase_query" "{\"sql\": \"with x as (select ';' as s) select * from x;;\"}")
    (is (equal "with x as (select ';' as s) select * from x" (supabase-sent "query")) "a semicolon inside a string stays, trailing ones go")))

(deftest supabase-cell-tables-lists-from-the-catalog ()
  (with-supabase () ((:post "/read-only" (values (supabase-json "[{'schema':'public','table':'orders','kind':'table','rls':true,'rls_forced':false,'rows_estimate':1200,'size':'1 MB'}]") 201)))
    (let ((answer (supabase-call "supabase_tables" "{}")))
      (is (search "n.nspname in ('public')" (supabase-sent "query")) "public by default, as a literal")
      (is (search "pg_catalog.pg_class" (supabase-sent "query")) "every name schema-qualified")
      (is (search "public | orders | table | true | false | 1200 | 1 MB" answer) "a table with its RLS and estimate"))
    (supabase-call "supabase_tables" "{\"schemas\": [\"public\", \"auth\"], \"project_ref\": \"zyxwvutsrqponmlkjihg\"}")
    (is (search "in ('public', 'auth')" (supabase-sent "query")) "the schemas asked for")
    (is (search "/projects/zyxwvutsrqponmlkjihg/" (second (first *supabase-requests*))) "on the project asked for")
    (setf *supabase-requests* nil)
    (is (search "plain name" (supabase-call "supabase_tables" "{\"schemas\": [\"-x\"]}")) "a dash-led schema is refused")
    (is (search "plain name" (supabase-call "supabase_tables" "{\"schemas\": [\"public') or (1=1\"]}")) "so is one holding a quote")
    (is (null *supabase-requests*) "and nothing is sent")))

(deftest supabase-cell-project-refs-are-checked ()
  (with-supabase () ()
    (dolist (ref '("-abcdefghijklmnopqrs" "ABCDEFGHIJKLMNOPQRST" "abcdefghijklmnopqrs" "abcdefghijklmnopqrs/" "abcdefghijklmnopqrstu"))
      (is (search "twenty lowercase letters" (supabase-call "supabase_migrations" (nlk:encode-json-object (nlk:json-object "project_ref" ref)))) "a ref that is not twenty lowercase letters is refused"))
    (is (null *supabase-requests*) "before any request"))
  (with-supabase (:start (supabase-start "access_token" +supabase-token+)) ()
    (is (search "no project" (supabase-call "supabase_migrations" "{}")) "no ref anywhere is said")))

;;; --- PostgREST ---------------------------------------------------------------

(deftest supabase-cell-select-builds-the-postgrest-query ()
  (with-supabase () ((:get "/rest/v1/" (values (supabase-json "[{'id':1,'status':'paid'}]") 200)))
    (let* ((answer (supabase-call "supabase_select"
                                  (supabase-json "{'table':'orders','columns':['id','status'],'filters':[{'column':'status','op':'eq','value':'paid'},{'column':'amount','op':'gt','value':10},{'column':'id','op':'in','value':['a','b,c','q\\\"x']},{'column':'note','op':'is','value':null},{'column':'note','op':'ilike','value':'*a&b=c*'}],'order':['created_at.desc.nullslast','id'],'limit':5,'offset':10}")))
           (url (second (first *supabase-requests*))))
      (is (uiop:string-prefix-p (format nil "https://~a.supabase.co/rest/v1/orders?" +supabase-ref+) url) "the section's project's Data API, the table in the path")
      (is (search "select=id,status&status=eq.paid&amount=gt.10&id=in.(\"a\",\"b,c\",\"q\\\"x\")&note=is.null&note=ilike.*a&b=c*&order=created_at.desc.nullslast,id&limit=5&offset=10" (supabase-decoded url)) "columns, filters, order, limit and offset as PostgREST reads them")
      (is (search "note=ilike.%2Aa%26b%3Dc%2A" url) "each value encoded, so an & stays inside it")
      (is (equal +supabase-key+ (supabase-header "apikey")) "the key rides apikey")
      (is (null (supabase-header "authorization")) "a publishable key does not ride Authorization")
      (is (null (supabase-header "accept-profile")) "public needs no profile")
      (is (supabase-no-secret-p url) "no key in the URL")
      (is (search "public.orders: 1 row" answer) "the rows are counted")
      (is (search "1 | paid" answer) "and shown"))))

(deftest supabase-cell-select-keys-and-schemas ()
  (with-supabase (:start (supabase-start "api_key" "eyJhbGciOiJIUzI1NiJ9.test.sig" "project_ref" +supabase-ref+))
      ((:get "/rest/v1/" (values "[]" 200)))
    (supabase-call "supabase_select" "{\"table\": \"events\", \"schema\": \"audit\"}")
    (is (equal "Bearer eyJhbGciOiJIUzI1NiJ9.test.sig" (supabase-header "authorization")) "a legacy JWT key also rides Authorization")
    (is (equal "audit" (supabase-header "accept-profile")) "another schema rides Accept-Profile")
    (is (search "limit=100" (second (first *supabase-requests*))) "the limit is max_rows by default"))
  (with-supabase (:start (supabase-start "access_token" +supabase-token+ "project_ref" +supabase-ref+)) ()
    (is (search "no Supabase API key" (supabase-call "supabase_select" "{\"table\": \"orders\"}")) "a missing key is said")
    (is (search "SUPABASE_KEY" (supabase-call "supabase_select" "{\"table\": \"orders\"}")) "with where it goes"))
  (with-supabase (:start (supabase-start "api_key" +supabase-key+)) ()
    (is (search "set the supabase section's project_ref" (supabase-call "supabase_select" "{\"table\": \"orders\"}")) "select needs the section's project"))
  (with-supabase (:start (supabase-start "api_key" +supabase-key+ "project_url" "http://127.0.0.1:54321/")) ((:get "/rest/v1/" (values "[]" 200)))
    (supabase-call "supabase_select" "{\"table\": \"orders\"}")
    (is (uiop:string-prefix-p "http://127.0.0.1:54321/rest/v1/orders?" (second (first *supabase-requests*))) "project_url points it at a local stack")))

(deftest supabase-cell-select-refuses-what-postgrest-would-misread ()
  (with-supabase () ((:get "/rest/v1/" (values "[]" 200)))
    (dolist (args '("{'table':'-orders'}" "{'table':'orders?select=x'}" "{'table':'../auth/users'}"
                    "{'table':'orders','columns':['id,email']}" "{'table':'orders','schema':'-x'}"
                    "{'table':'orders','filters':[{'column':'or','op':'eq','value':'1'}]}"
                    "{'table':'orders','filters':[{'column':'limit','op':'eq','value':'1'}]}"
                    "{'table':'orders','filters':[{'column':'a','op':'cs','value':'1'}]}"
                    "{'table':'orders','filters':[{'column':'a','op':'eq'}]}"
                    "{'table':'orders','filters':[{'column':'a','op':'eq','value':null}]}"
                    "{'table':'orders','filters':[{'column':'a','op':'is','value':'maybe'}]}"
                    "{'table':'orders','filters':[{'column':'a','op':'in','value':[]}]}"
                    "{'table':'orders','order':['id.sideways']}" "{'table':'orders','order':['-id']}"
                    "{'table':'orders','limit':101}" "{'table':'orders','offset':-1}"))
      (let ((answer (supabase-call "supabase_select" (supabase-json args))))
        (is (not (search "row" (subseq answer 0 (min 40 (length answer))))) "a malformed select is refused")))
    (is (null *supabase-requests*) "and none of them is sent")))

(deftest supabase-cell-data-api-refusals-are-words ()
  (with-supabase () ((:get "/rest/v1/orders" (values (format nil "{\"message\":\"Invalid API key ~a\",\"hint\":\"check it\"}" +supabase-key+) 401))
                     (:get "/rest/v1/nope" (values "{\"code\":\"PGRST205\",\"details\":null,\"hint\":\"Perhaps you meant the table 'public.orders'\",\"message\":\"Could not find the table 'public.nope' in the schema cache\"}" 404)))
    (let ((answer (supabase-call "supabase_select" "{\"table\": \"orders\"}")))
      (is (search "refused the API key (HTTP 401)" answer) "a bad key is said")
      (is (search "SUPABASE_KEY" answer) "with where it lives")
      (is (supabase-no-secret-p answer) "and the echoed key is not shown"))
    (let ((answer (supabase-call "supabase_select" "{\"table\": \"nope\"}")))
      (is (search "HTTP 404 (PGRST205)" answer) "PostgREST's code is kept")
      (is (search "Perhaps you meant the table 'public.orders'" answer) "with its hint"))))

;;; --- migrations and logs -----------------------------------------------------

(deftest supabase-cell-migrations-newest-first ()
  (with-supabase () ((:get "/database/migrations" (values (supabase-json "[{'version':'20260101000000','name':'init'},{'version':'20260301000000','name':'orders'},{'version':'20260201000000'}]") 200)))
    (let ((answer (supabase-call "supabase_migrations" "{}")))
      (is (search (format nil "3 migrations applied to ~a, newest first" +supabase-ref+) answer) "the history is counted")
      (is (< (search "20260301000000  orders" answer) (search "20260201000000" answer) (search "20260101000000  init" answer)) "newest first"))))

(deftest supabase-cell-logs-read-one-source-in-a-window ()
  (with-supabase () ((:get "/analytics/endpoints/logs" (values (supabase-json "{'result':[{'timestamp':'2026-12-02 10:00:00','event_message':'GET /rest/v1/orders 200'}],'error':null}") 200)))
    (let* ((nodecode-supabase::*clock* (lambda () (encode-universal-time 0 0 12 2 12 2026 0)))
           (answer (supabase-call "supabase_logs" "{\"source\": \"auth_logs\", \"search\": \"it's \\\\ x\", \"minutes\": 90, \"limit\": 5}"))
           (url (supabase-decoded (second (first *supabase-requests*)))))
      (is (search (format nil "/v1/projects/~a/analytics/endpoints/logs?" +supabase-ref+) url) "the unified logs endpoint")
      (is (search "from logs where source_name = 'auth_logs'" url) "one source of the logs table")
      (is (search "positionCaseInsensitive(event_message, 'it\\'s \\\\ x') > 0" url) "the search as an escaped literal")
      (is (search "limit 5" url) "the limit asked for")
      (is (search "iso_timestamp_start=2026-12-02T10:30:00Z&iso_timestamp_end=2026-12-02T12:00:00Z" url) "a 90 minute window ending now")
      (is (search "GET /rest/v1/orders 200" answer) "the entries are shown")))
  (with-supabase () ((:get "/analytics/endpoints/logs" (values "{\"result\":[],\"error\":{\"code\":400,\"errors\":[],\"message\":\"Unknown table\",\"status\":\"INVALID\"}}" 200)))
    (is (search "refused the query: Unknown table" (supabase-call "supabase_logs" "{\"sql\": \"select 1 from nope\"}")) "a query the logs refuse is said")
    (setf *supabase-requests* nil)
    (is (search "1 to 1440" (supabase-call "supabase_logs" "{\"minutes\": 1441}")) "more than 24 hours is refused")
    (is (search "plain name" (supabase-call "supabase_logs" "{\"source\": \"edge_logs' or 1=1\"}")) "a source that is not a name is refused")
    (is (null *supabase-requests*) "before any request")))

;;; --- review regressions ------------------------------------------------------

(deftest supabase-cell-scrub-never-loops ()
  (dolist (secret '("redact" "red" "dact" "edac" "acted]" "[redacted]"))
    (with-cell-stop ((supabase-start "access_token" secret "api_key" "ed"))
      (let ((scrubbed (handler-case (sb-ext:with-timeout 5 (nodecode-supabase::scrub (format nil "bad token ~a here ~a" secret secret)))
                        (sb-ext:timeout () :looped))))
        (is (equal "bad token [redacted] here [redacted]" scrubbed) "a key that [redacted] contains is scrubbed once per place, without looping"))))
  (with-cell-stop ((supabase-start "access_token" "red" "api_key" "redact"))
    (is (equal "a [redacted] b [redacted] c" (nodecode-supabase::scrub "a red b redact c")) "two keys, one inside the other, each scrubbed once in one pass")))

(deftest supabase-cell-urls-name-the-host-the-keys-reach ()
  (dolist (url '("http://evil.test\\@127.0.0.1" "http://evil.test@127.0.0.1" "https://user:pw@api.example.com"
                 "https://api.example.com?x=1" "https://api.example.com#f" "https://api .example.com"
                 "https://api.example.com:99999" "https://api.example.com:x" "https://a:b:c" "ftp://api.example.com"
                 "https://" "api.example.com" "https://[::1" "http://127.0.0.1.evil.test" "http://example.com"))
    (with-cell-stop ((supabase-start "access_token" +supabase-token+ "base_url" url "project_url" url))
      (is (handler-case (progn (nodecode-supabase::base-url) nil) (nodecode-supabase::supabase-error () t)) "a base_url whose host is not plain, or http past this machine, is refused")
      (is (handler-case (progn (nodecode-supabase::project-url) nil) (nodecode-supabase::supabase-error () t)) "and so is such a project_url")))
  (dolist (pair '(("HTTPS://API.example.com/" "https://API.example.com") ("https://example.com/base/" "https://example.com/base")
                  ("http://127.0.0.2:8080" "http://127.0.0.2:8080") ("HTTP://[::1]:3000" "http://[::1]:3000") ("http://localhost" "http://localhost")))
    (with-cell-stop ((supabase-start "access_token" +supabase-token+ "base_url" (first pair)))
      (is (equal (second pair) (nodecode-supabase::base-url)) "https anywhere and http on this machine are kept, the scheme lowered")))
  (with-supabase (:start (supabase-start "access_token" +supabase-token+ "base_url" "http://api.example.com")) ()
    (is (search "never sent in clear" (supabase-call "supabase_projects" "{}")) "http to another host is refused")
    (is (null *supabase-requests*) "before any request")))

(deftest supabase-cell-answers-are-capped ()
  (with-supabase (:start (supabase-start "access_token" +supabase-token+ "project_ref" +supabase-ref+ "max_rows" 2 "max_chars" 1000))
      ((:post "/read-only" (values (format nil "[~{~a~^,~}]" (loop for i below 50 collect (format nil "{\"n\":~d,\"t\":~s}" i (make-string 100 :initial-element #\x)))) 201)))
    (let ((answer (supabase-call "supabase_query" "{\"sql\": \"select n, t from public.big\"}")))
      (is (search "50 rows, showing the first 2" answer) "rows past max_rows are counted, not shown")
      (is (not (search "| 2 |" answer)) "the third row is not shown"))
    (let ((answer (supabase-call "supabase_query" "{\"sql\": \"select n, t from public.big\", \"project_ref\": \"zyxwvutsrqponmlkjihg\"}")))
      (is (<= (length answer) 1200) "and an answer stays near max_chars"))))

(deftest supabase-cell-help-says-what-matters ()
  (with-cell-stop ((supabase-start "access_token" +supabase-token+))
    (let ((text (cddr (assoc :supabase nle::*help-topics*))))
      (is (search "supabase_read_only_user" text) "the read-only role is named")
      (is (search "allow_writes" text) "the write switch")
      (is (search "supabase_select" text) "the tools")
      (is (search "never shown" text) "and that the keys are never shown"))))

;;; --- review regressions (PR #186) ---------------------------------------------

(deftest supabase-cell-first-keyword-reads-the-whole-word ()
  (is (equal "SELECT_1" (nodecode-supabase::first-keyword "SELECT_1 FROM t")) "SELECT_1 is a word of its own, not SELECT")
  (is (not (nodecode-supabase::reads-p "select$x from t")) "nor is select$x a read")
  (is (not (nodecode-supabase::reads-p "select2 from t")) "nor select2")
  (is (nodecode-supabase::reads-p "(select 1)") "while select reads")
  (with-supabase () ((:post "/database/query" (values "[]" 201)))
    (is (search "not a read" (supabase-call "supabase_query" "{\"sql\": \"select_1 from public.t\"}")) "so select_1 is not sent as a read")
    (is (null *supabase-requests*) "and nothing was sent")))

(deftest supabase-cell-scrub-comes-before-the-cut ()
  (with-cell-stop ((supabase-start "access_token" +supabase-token+ "api_key" +supabase-key+ "max_chars" 1000))
    ;; the tool's own wrapper scrubs the whole answer again, as SHOWN does
    (flet ((leaks (text) (or (search "sbp" text) (search "sb_" text)))
           (shown (text) (nodecode-supabase::scrub text))
           (long (n secret) (format nil "~a~a tail" (make-string n :initial-element #\x) secret)))
      (is (null (leaks (shown (nodecode-supabase::whole (long 995 +supabase-token+))))) "a key the max_chars cut would split leaves no prefix")
      (is (null (leaks (shown (nodecode-supabase::cell-text (long 295 +supabase-key+))))) "nor the 300-character cut of a table cell")
      (is (null (leaks (shown (nodecode-supabase::message-of (long 295 +supabase-token+))))) "nor the cut of an error body that is no JSON"))))

(deftest supabase-cell-scrub-is-idempotent ()
  (with-cell-stop ((supabase-start "access_token" "redact" "api_key" "redacted"))
    (is (equal "x [redacted] y [redacted]" (nodecode-supabase::scrub (nodecode-supabase::scrub "x redact y redacted"))) "scrubbing a scrubbed text changes nothing")
    (is (equal "[redacted] [redacted]" (nodecode-supabase::scrub "[redacted] redacted")) "a key inside an earlier marker leaves the marker whole")))
