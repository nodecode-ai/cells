;;;; cell-test.lisp --- the notion cell against a stubbed Notion API.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test touches the network: NLK:HTTP is stubbed to answer by method
;;;; and URL, and records every request with its headers and body. Under
;;;; test: ids read out of URLs, the request each tool sends, that the token
;;;; rides only its header and never reaches an answer, how Notion's objects
;;;; and refusals read, markdown into blocks, and read_only.

(in-package #:nodecode.test)

(define-test-slice "notion" "NOTION-CELL-" :start nodecode-notion:start-cell)

(define-cell-lifecycle-tests "notion"
  (:help :notion)
  (:command "notion")
  (:running
   (is (equal "https://api.notion.com" (nodecode-notion::setting :base-url)) "Notion's API by default")
   (is (equal "2026-03-11" (nodecode-notion::setting :notion-version)) "a pinned API version")
   (is (null (nodecode-notion::setting :read-only)) "it writes unless told not to")
   (is (nle::find-tool "notion_search") "the tools are registered")
   (is (nle::find-tool "notion_append_blocks") "all seven"))
  (:stopped
   (is (null (nle::find-tool "notion_search")) "and stop takes them back"))
  (:refused ("timeout" 0)
            ("max_results" 0)
            ("max_blocks" 0)
            ("max_chars" 10)))

(defparameter +notion-token+ "ntn_test_token_7f3a"
  "The integration token the tests start the cell with.")

(defparameter +page-id+ "1a2b3c4d-5e6f-7a8b-9c0d-1e2f3a4b5c6d"
  "A page id, dashed.")

(defvar *notion-requests* nil
  "(METHOD URL HEADERS BODY) of every request the stub saw, newest first; BODY decoded.")

(defmacro with-notion ((&key (start `(notion-start "token" +notion-token+))) routes &body body)
  "BODY with the cell started by START and NLK:HTTP answering: ROUTES are
(METHOD FRAGMENT FORM), tried in order, FORM answering (values TEXT STATUS)."
  `(let ((*notion-requests* nil))
     (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                 (push (list method url (getf options :headers)
                                             (let ((content (getf options :content)))
                                               (and content (nlk:decode-json content))))
                                       *notion-requests*)
                                 (cond ,@(loop for (verb fragment form) in routes
                                               collect `((and (eq ,verb method) (search ,fragment url)) ,form))
                                       (t (values "{\"object\":\"error\",\"status\":500,\"code\":\"no_route\",\"message\":\"unexpected\"}" 500))))
       (with-cell-stop (,start)
         ,@body))))

(defun notion-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "notion-call" name arguments)))

(defun notion-json (text)
  "TEXT with single quotes turned double."
  (substitute #\" #\' text))

(defun notion-sent (n &rest keys)
  "The value at KEYS in the body of the Nth newest request."
  (let ((object (fourth (nth n *notion-requests*))))
    (dolist (key keys object)
      (setf object (if (and (integerp key) (vectorp object))
                       (and (< key (length object)) (aref object key))
                       (and (hash-table-p object) (gethash key object)))))))

(defparameter *notion-page*
  (notion-json "{'object':'page','id':'1a2b3c4d-5e6f-7a8b-9c0d-1e2f3a4b5c6d','url':'https://www.notion.so/Plan-1a2b3c4d5e6f7a8b9c0d1e2f3a4b5c6d',
 'created_time':'2026-11-01T10:00:00.000Z','last_edited_time':'2026-12-01T09:00:00.000Z','in_trash':false,
 'parent':{'type':'data_source_id','data_source_id':'ds-1'},
 'properties':{
  'Name':{'type':'title','title':[{'plain_text':'Launch '},{'plain_text':'plan'}]},
  'Status':{'type':'status','status':{'name':'In progress'}},
  'Tags':{'type':'multi_select','multi_select':[{'name':'web'},{'name':'docs'}]},
  'Due':{'type':'date','date':{'start':'2026-12-10','end':null}},
  'Done':{'type':'checkbox','checkbox':false},
  'Points':{'type':'number','number':3.5},
  'Owner':{'type':'people','people':[{'id':'u1','name':'Ann'}]},
  'Blocked by':{'type':'relation','relation':[{'id':'p9'}],'has_more':false},
  'Score':{'type':'formula','formula':{'type':'number','number':42}},
  'Notes':{'type':'rich_text','rich_text':[]}}}")
  "A database row with one property of each common type, one of them empty.")

(defparameter *notion-blocks*
  (notion-json "{'object':'list','has_more':true,'next_cursor':'aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee','results':[
 {'id':'b1','type':'heading_2','has_children':false,'heading_2':{'rich_text':[{'plain_text':'Goals'}]}},
 {'id':'b2','type':'to_do','has_children':false,'to_do':{'checked':true,'rich_text':[{'plain_text':'Ship it'}]}},
 {'id':'b3','type':'code','has_children':false,'code':{'language':'python','rich_text':[{'plain_text':'print(1)'}]}},
 {'id':'b4','type':'toggle','has_children':true,'toggle':{'rich_text':[{'plain_text':'Details'}]}},
 {'id':'b5','type':'image','has_children':false,'image':{'type':'file','file':{'url':'https://s3.example/signed?X-Amz-Signature=SIGNED'},'caption':[{'plain_text':'Diagram'}]}},
 {'id':'b6','type':'child_page','has_children':true,'child_page':{'title':'Sub page'}},
 {'id':'b7','type':'mystery_block','has_children':false,'mystery_block':{}}]}")
  "A page's first blocks: a heading, a done to-do, code, a toggle with children, an image, a sub page, an unknown type.")

;;; --- the token and the ids --------------------------------------------------------

(deftest notion-cell-the-token-rides-its-header-only ()
  (with-notion () ((:get "pages/" (values *notion-page* 200)))
    (let ((answer (notion-call "notion_get_page" (format nil "{\"page_id\": ~s, \"content\": false}" +page-id+))))
      (destructuring-bind (method url headers body) (first *notion-requests*)
        (is (eq :get method) "a GET")
        (is (equal (format nil "https://api.notion.com/v1/pages/~a" +page-id+) url) "to the page")
        (is (equal (format nil "Bearer ~a" +notion-token+) (cdr (assoc "Authorization" headers :test #'equal))) "the token rides Authorization")
        (is (equal "2026-03-11" (cdr (assoc "Notion-Version" headers :test #'equal))) "with the pinned version")
        (is (null body) "and no body"))
      (is (null (search +notion-token+ answer)) "the token is never in the answer"))))

(deftest notion-cell-no-token-is-refused-before-a-request ()
  (with-notion (:start (notion-start)) ()
    (let ((answer (notion-call "notion_search" "{}")))
      (is (search "no Notion token" answer) "the missing token is said")
      (is (search "NOTION_TOKEN" answer) "with where it goes")
      (is (null *notion-requests*) "before any request"))))

(deftest notion-cell-refusals-are-words-without-the-token ()
  (with-notion () ((:post "search" (values (format nil "{\"object\":\"error\",\"status\":401,\"code\":\"unauthorized\",\"message\":\"Token ~a is invalid.\"}" +notion-token+) 401))
                   (:get "pages/" (values "{\"object\":\"error\",\"status\":404,\"code\":\"object_not_found\",\"message\":\"Could not find page.\"}" 404))
                   (:get "blocks/" (values "{\"object\":\"error\",\"status\":429,\"code\":\"rate_limited\",\"message\":\"Slow down.\"}" 429)))
    (let ((answer (notion-call "notion_search" "{\"query\": \"x\"}")))
      (is (search "Notion refused the token (HTTP 401, unauthorized)" answer) "a bad token is said")
      (is (search "NOTION_TOKEN" answer) "with where it lives")
      (is (null (search +notion-token+ answer)) "and the echoed token is scrubbed")
      (is (search "[redacted]" answer) "visibly"))
    (is (search "Share the page or database with the integration" (notion-call "notion_get_page" (format nil "{\"page_id\": ~s}" +page-id+))) "an unshared page says how to share it")
    (is (search "Wait and retry" (notion-call "notion_read_blocks" (format nil "{\"block_id\": ~s}" +page-id+))) "a rate limit says wait")
    (is (null (search +notion-token+ (nodecode-notion::run-command "" nil))) "and /notion never shows the token"))
  (with-notion (:start (notion-start "token" +notion-token+ "base_url" "http://notion.example.net")) ()
    (is (search "never sent in clear" (notion-call "notion_search" "{}")) "http to another host is refused")
    (is (null *notion-requests*) "before any request")))

(deftest notion-cell-ids-are-read-out-of-urls ()
  (with-notion () ((:get "pages/" (values *notion-page* 200)))
    (notion-call "notion_get_page" "{\"page_id\": \"https://www.notion.so/team/Launch-plan-1A2B3C4D5E6F7A8B9C0D1E2F3A4B5C6D?pvs=4#abc\", \"content\": false}")
    (is (search (format nil "/v1/pages/~a" +page-id+) (second (first *notion-requests*))) "a page URL gives its id, dashed and lowered")
    (notion-call "notion_get_page" "{\"page_id\": \"1a2b3c4d5e6f7a8b9c0d1e2f3a4b5c6d\", \"content\": false}")
    (is (search (format nil "/v1/pages/~a" +page-id+) (second (first *notion-requests*))) "so do bare hex digits"))
  (with-notion () ()
    (is (search "is a Notion id" (notion-call "notion_get_page" "{\"page_id\": \"../../users/me\"}")) "a path is no id")
    (is (search "is a Notion id" (notion-call "notion_read_blocks" "{\"block_id\": \"1a2b3c4d\"}")) "nor a short hex run")
    (is (null *notion-requests*) "and nothing was sent")))

;;; --- reading ------------------------------------------------------------------

(deftest notion-cell-search-sends-its-filter-and-lists-results ()
  (with-notion () ((:post "search" (values (notion-json "{'object':'list','has_more':true,'next_cursor':'11111111-2222-3333-4444-555555555555','results':[
 {'object':'data_source','id':'ds-1','title':[{'plain_text':'Tasks'}],'url':'https://www.notion.so/ds1','last_edited_time':'2026-12-01T00:00:00Z'},
 {'object':'page','id':'p-2','url':'https://www.notion.so/p2','last_edited_time':'2026-11-30T00:00:00Z','in_trash':true,'properties':{'title':{'type':'title','title':[{'plain_text':'Old notes'}]}}}]}") 200)))
    (let ((answer (notion-call "notion_search" "{\"query\": \"tasks\", \"kind\": \"data_source\", \"max_results\": 5}")))
      (is (equal "tasks" (notion-sent 0 "query")) "the query")
      (is (equal "data_source" (notion-sent 0 "filter" "value")) "the kind filter")
      (is (eql 5 (notion-sent 0 "page_size")) "the page size")
      (is (equal "last_edited_time" (notion-sent 0 "sort" "timestamp")) "newest edits first")
      (is (search "data source ds-1 - Tasks - https://www.notion.so/ds1 (edited 2026-12-01)" answer) "a data source line")
      (is (search "page p-2 - Old notes - https://www.notion.so/p2 (edited 2026-11-30) [in trash]" answer) "a page line, trashed")
      (is (search "start_cursor 11111111-2222-3333-4444-555555555555" answer) "and the next cursor"))
    (is (search "max_results is 1 to 25" (notion-call "notion_search" "{\"max_results\": 500}")) "past max_results is refused")))

(deftest notion-cell-a-page-reads-as-properties-and-content ()
  (with-notion (:start (notion-start "token" +notion-token+ "max_blocks" 7)) ((:get "pages/" (values *notion-page* 200))
                   (:get "/children" (values *notion-blocks* 200)))
    (let ((answer (notion-call "notion_get_page" (format nil "{\"page_id\": ~s}" +page-id+))))
      (is (search "page 1a2b3c4d-5e6f-7a8b-9c0d-1e2f3a4b5c6d - Launch plan" answer) "the title from its title property")
      (is (search "parent: data source ds-1" answer) "its parent")
      (is (search "  Name: Launch plan" answer) "the title property first")
      (dolist (line '("Status: In progress" "Tags: web, docs" "Due: 2026-12-10" "Done: no" "Points: 3.5" "Owner: Ann" "Blocked by: p9" "Score: 42"))
        (is (search line answer) "each property type reads as text"))
      (is (null (search "Notes:" answer)) "an empty property is left out")
      (is (search "Content (7 blocks):" answer) "the blocks are counted")
      (is (search "## Goals" answer) "a heading")
      (is (search "- [x] Ship it" answer) "a done to-do")
      (is (search (format nil "```python~%print(1)~%```") answer) "code with its language")
      (is (search "> Details  (has children: b4)" answer) "a toggle with children points at them")
      (is (search "[image: Diagram]" answer) "an image by its caption")
      (is (null (search "SIGNED" answer)) "not its signed URL")
      (is (search "[page] Sub page (b6)" answer) "a sub page")
      (is (search "[mystery_block]" answer) "an unknown block by its type")
      (is (search "start_cursor aaaaaaaa-bbbb-cccc-dddd-eeeeeeeeeeee" answer) "and where to read on"))))

(deftest notion-cell-read-blocks-nests-children ()
  (with-notion () ((:get "blocks/1a2b3c4d-5e6f-7a8b-9c0d-1e2f3a4b5c6d/children"
                    (values (notion-json "{'has_more':false,'results':[{'id':'11111111111111111111111111111111','type':'toggle','has_children':true,'toggle':{'rich_text':[{'plain_text':'Outer'}]}}]}") 200))
                   (:get "blocks/11111111111111111111111111111111/children"
                    (values (notion-json "{'has_more':false,'results':[{'id':'c1','type':'bulleted_list_item','has_children':false,'bulleted_list_item':{'rich_text':[{'plain_text':'Inner'}]}}]}") 200)))
    (let ((answer (notion-call "notion_read_blocks" (format nil "{\"block_id\": ~s, \"depth\": 2}" +page-id+))))
      (is (search "2 blocks under" answer) "both levels are counted")
      (is (search (format nil "> Outer  (has children: 11111111111111111111111111111111)~%  - Inner") answer) "a child is indented under its parent")
      (is (search "page_size=" (second (first *notion-requests*))) "each read names its page size")))
  (with-notion () ()
    (is (search "depth is 1 to 3" (notion-call "notion_read_blocks" (format nil "{\"block_id\": ~s, \"depth\": 4}" +page-id+))) "depth is bounded")))

(deftest notion-cell-a-database-is-queried-through-its-data-source ()
  (with-notion () ((:get "databases/" (values (notion-json "{'object':'database','id':'db','data_sources':[{'id':'ds-1','name':'Tasks'},{'id':'ds-2','name':'Archive'}]}") 200))
                   (:post "data_sources/ds-1/query" (values (format nil "{\"has_more\":false,\"results\":[~a]}" *notion-page*) 200)))
    (let ((answer (notion-call "notion_query_database" (format nil "{\"database_id\": ~s, \"filter\": {\"property\": \"Status\", \"status\": {\"equals\": \"Done\"}}, \"sorts\": [{\"property\": \"Due\", \"direction\": \"ascending\"}]}" +page-id+))))
      (is (equal "Status" (notion-sent 0 "filter" "property")) "the filter rides as given")
      (is (equal "Due" (notion-sent 0 "sorts" 0 "property")) "and the sorts")
      (is (eql 25 (notion-sent 0 "page_size")) "max_results by default")
      (is (search "1 row in data source ds-1" answer) "the database's first data source is queried")
      (is (search "row 1a2b3c4d-5e6f-7a8b-9c0d-1e2f3a4b5c6d - Launch plan | " answer) "a row by its title")
      (is (search "Status: In progress" answer) "with its properties")
      (is (null (search "| Name: Launch plan" answer)) "the title is not said twice")
      (is (search "more data sources: ds-2 (Archive)" answer) "and the others are named")))
  (with-notion () ((:get "databases/" (values "{\"object\":\"error\",\"status\":404,\"code\":\"object_not_found\",\"message\":\"no\"}" 404))
                   (:post "/query" (values "{\"has_more\":false,\"results\":[]}" 200)))
    (notion-call "notion_query_database" (format nil "{\"database_id\": ~s}" +page-id+))
    (is (search (format nil "data_sources/~a/query" +page-id+) (second (first *notion-requests*))) "an id that is no database is taken as a data source")))

;;; --- writing ------------------------------------------------------------------

(deftest notion-cell-markdown-becomes-blocks ()
  (let ((blocks (nodecode-notion::markdown-blocks (format nil "# Title~%Line one~%line two~%~%- a~%* b~%1. first~%- [ ] open~%- [x] closed~%> said~%---~%```ts~%let a = 1;~%```~%```klingon~%x~%```"))))
    (flet ((type-of-block (n) (gethash "type" (nth n blocks)))
           (text-of (n) (let ((b (nth n blocks))) (gethash "content" (gethash "text" (aref (gethash "rich_text" (gethash (gethash "type" b) b)) 0))))))
      (is (equal '("heading_1" "paragraph" "bulleted_list_item" "bulleted_list_item" "numbered_list_item" "to_do" "to_do" "quote" "divider" "code" "code")
                 (mapcar (lambda (b) (gethash "type" b)) blocks)) "each line kind becomes its block")
      (is (equal (format nil "Line one~%line two") (text-of 1)) "consecutive lines are one paragraph")
      (is (equal "first" (text-of 4)) "a numbered item drops its number")
      (is (eq :false (gethash "checked" (gethash "to_do" (nth 5 blocks)))) "an open to-do")
      (is (eq t (gethash "checked" (gethash "to_do" (nth 6 blocks)))) "a closed one")
      (is (equal "typescript" (gethash "language" (gethash "code" (nth 9 blocks)))) "a fence alias becomes Notion's language")
      (is (equal "plain text" (gethash "language" (gethash "code" (nth 10 blocks)))) "an unknown one is plain text")
      (is (equal "let a = 1;" (text-of 9)) "and the code is kept")
      (is (equal "divider" (type-of-block 8)) "a rule is a divider")))
  (let* ((long (make-string 4500 :initial-element #\z))
         (runs (gethash "rich_text" (gethash "paragraph" (first (nodecode-notion::markdown-blocks long))))))
    (is (= 3 (length runs)) "long text is cut into runs")
    (is (every (lambda (run) (<= (length (gethash "content" (gethash "text" run))) 2000)) runs) "of at most 2000 characters")))

(deftest notion-cell-create-a-page-and-a-row ()
  (with-notion () ((:post "pages" (values (notion-json "{'object':'page','id':'new-1','url':'https://www.notion.so/new1'}") 200))
                   (:get "databases/" (values (notion-json "{'object':'database','data_sources':[{'id':'ds-1','name':'Tasks'}]}") 200))
                   (:get "data_sources/ds-1" (values (notion-json "{'object':'data_source','properties':{'Task name':{'type':'title'},'Status':{'type':'status'}}}") 200)))
    (let ((answer (notion-call "notion_create_page" (format nil "{\"parent_id\": ~s, \"title\": \"Retro\", \"content\": \"## Wins\\n- shipped\"}" +page-id+))))
      (is (equal +page-id+ (notion-sent 0 "parent" "page_id")) "under the page")
      (is (equal "Retro" (notion-sent 0 "properties" "title" "title" 0 "text" "content")) "titled")
      (is (equal "heading_2" (notion-sent 0 "children" 0 "type")) "with its content as blocks")
      (is (search "created page new-1 - Retro - https://www.notion.so/new1 (2 blocks of content)" answer) "the new page is linked"))
    (let ((answer (notion-call "notion_create_page" (format nil "{\"parent_id\": ~s, \"parent_type\": \"database\", \"title\": \"Fix login\", \"properties\": {\"Status\": {\"status\": {\"name\": \"Todo\"}}}}" +page-id+))))
      (is (equal "ds-1" (notion-sent 0 "parent" "data_source_id")) "a row goes under the data source")
      (is (equal "Fix login" (notion-sent 0 "properties" "Task name" "title" 0 "text" "content")) "its title under the schema's title property")
      (is (equal "Todo" (notion-sent 0 "properties" "Status" "status" "name")) "its properties as given")
      (is (search "created row new-1" answer) "a row is said"))
    (is (search "needs a title" (notion-call "notion_create_page" (format nil "{\"parent_id\": ~s}" +page-id+))) "an empty page is refused")))

(deftest notion-cell-long-content-is-appended-in-chunks ()
  (with-notion () ((:post "pages" (values (notion-json "{'object':'page','id':'99999999999999999999999999999999'}") 200))
                   (:patch "/children" (values (notion-json "{'results':[]}") 200)))
    (let* ((content (format nil "~{- item ~d~^\\n~}" (loop for i from 1 to 230 collect i)))
           (answer (notion-call "notion_create_page" (format nil "{\"parent_id\": ~s, \"title\": \"Long\", \"content\": \"~a\"}" +page-id+ content))))
      (is (search "(230 blocks of content)" answer) "every block lands")
      (is (= 100 (length (notion-sent 2 "children"))) "100 ride the create")
      (is (= 100 (length (notion-sent 1 "children"))) "100 the first append")
      (is (= 30 (length (notion-sent 0 "children"))) "and the rest the next"))))

(deftest notion-cell-update-and-append ()
  (with-notion () ((:get "pages/" (values *notion-page* 200))
                   (:patch "pages/" (values *notion-page* 200))
                   (:patch "/children" (values (notion-json "{'results':[{'id':'n1'},{'id':'n2'}]}") 200)))
    (let ((answer (notion-call "notion_update_page" (format nil "{\"page_id\": ~s, \"title\": \"New name\", \"trash\": true}" +page-id+))))
      (is (eq :patch (first (first *notion-requests*))) "a PATCH")
      (is (equal "New name" (notion-sent 0 "properties" "Name" "title" 0 "text" "content")) "the title under the page's title property")
      (is (eq t (notion-sent 0 "in_trash")) "and into the trash")
      (is (search "updated page" answer) "said"))
    (notion-call "notion_update_page" (format nil "{\"page_id\": ~s, \"restore\": true}" +page-id+))
    (is (nth-value 1 (gethash "in_trash" (fourth (first *notion-requests*)))) "restore sends in_trash")
    (is (null (notion-sent 0 "in_trash")) "as false")
    (is (null (notion-sent 0 "properties")) "touching nothing else")
    (is (search "nothing to change" (notion-call "notion_update_page" (format nil "{\"page_id\": ~s}" +page-id+))) "an empty update is refused")
    (let ((answer (notion-call "notion_append_blocks" (format nil "{\"block_id\": ~s, \"content\": \"one\\n\\ntwo\", \"after\": \"22222222222222222222222222222222\"}" +page-id+))))
      (is (equal "after_block" (notion-sent 0 "position" "type")) "after a block")
      (is (equal "22222222-2222-2222-2222-222222222222" (notion-sent 0 "position" "after_block" "id")) "the one named")
      (is (= 2 (length (notion-sent 0 "children"))) "two paragraphs")
      (is (search "appended 2 blocks" answer) "said"))
    (notion-call "notion_append_blocks" (format nil "{\"block_id\": ~s, \"content\": \"end\"}" +page-id+))
    (is (null (notion-sent 0 "position")) "no after, the end")))

(deftest notion-cell-read-only-refuses-every-write ()
  (with-notion (:start (notion-start "token" +notion-token+ "read_only" t)) ()
    (is (search "read_only" (notion-call "notion_create_page" (format nil "{\"parent_id\": ~s, \"title\": \"x\"}" +page-id+))) "create")
    (is (search "read_only" (notion-call "notion_update_page" (format nil "{\"page_id\": ~s, \"title\": \"x\"}" +page-id+))) "update")
    (is (search "read_only" (notion-call "notion_append_blocks" (format nil "{\"block_id\": ~s, \"content\": \"x\"}" +page-id+))) "append")
    (is (null *notion-requests*) "all before any request")))

(deftest notion-cell-the-manual-says-sharing-and-the-token ()
  (with-notion () ()
    (let ((text (cddr (assoc :notion nle::*help-topics*))))
      (is (search "notion_query_database" text) "the tools are named")
      (is (search "shared" text) "that pages must be shared")
      (is (search "read_only" text) "read_only")
      (is (search "never shown" text) "and that the token is never shown"))))

;;; --- review regressions --------------------------------------------------------

(deftest notion-cell-scrub-never-loops ()
  (dolist (secret '("redact" "dact" "edac" "acted]" "[redacted]"))
    (with-cell-stop ((notion-start "token" secret))
      (let ((scrubbed (handler-case (sb-ext:with-timeout 5 (nodecode-notion::scrub (format nil "bad token ~a here ~a" secret secret)))
                        (sb-ext:timeout () :looped))))
        (is (equal "bad token [redacted] here [redacted]" scrubbed) "a token that [redacted] contains is scrubbed once per place, without looping")))))

(deftest notion-cell-base-url-names-the-host-the-token-reaches ()
  (dolist (url '("http://evil.test\\@127.0.0.1" "http://evil.test@127.0.0.1" "https://user:pw@api.example.com"
                 "https://api.example.com?x=1" "https://api.example.com#f" "https://api .example.com"
                 "https://api.example.com:99999" "https://api.example.com:x" "https://a:b:c" "ftp://api.example.com"
                 "https://" "api.example.com" "https://[::1" "http://127.0.0.1.evil.test" "http://example.com"))
    (with-cell-stop ((notion-start "token" +notion-token+ "base_url" url))
      (is (handler-case (progn (nodecode-notion::base-url) nil) (nodecode-notion::notion-error () t)) "a base_url whose host is not plain, or http past this machine, is refused")))
  (dolist (pair '(("HTTPS://API.example.com/" "https://API.example.com") ("https://example.com/base/" "https://example.com/base")
                  ("http://127.0.0.2:8080" "http://127.0.0.2:8080") ("HTTP://[::1]:3000" "http://[::1]:3000") ("http://localhost" "http://localhost")))
    (with-cell-stop ((notion-start "token" +notion-token+ "base_url" (first pair)))
      (is (equal (second pair) (nodecode-notion::base-url)) "https anywhere and http on this machine are kept, the scheme lowered"))))

(deftest notion-cell-block-paging-cannot-loop ()
  (with-notion () ((:get "children" (values (notion-json "{'has_more':true,'next_cursor':'same','results':[]}") 200)))
    (let ((answer (handler-case (sb-ext:with-timeout 10 (notion-call "notion_read_blocks" (format nil "{\"block_id\": ~s}" +page-id+)))
                    (sb-ext:timeout () :looped))))
      (is (stringp answer) "a page of no blocks that says more exist ends the read")
      (is (= 1 (length *notion-requests*)) "after one request")))
  (with-notion () ((:get "children" (values (notion-json "{'has_more':true,'next_cursor':'same','results':[{'id':'c1','type':'paragraph','has_children':false,'paragraph':{'rich_text':[{'plain_text':'x'}]}}]}") 200)))
    (let ((answer (handler-case (sb-ext:with-timeout 10 (notion-call "notion_read_blocks" (format nil "{\"block_id\": ~s}" +page-id+)))
                    (sb-ext:timeout () :looped))))
      (is (stringp answer) "a cursor Notion already gave ends the read")
      (is (= 2 (length *notion-requests*)) "once it comes back"))))
