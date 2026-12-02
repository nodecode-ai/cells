;;;; cell-test.lisp --- the context7 cell against a stubbed Context7 API.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test touches the network: NLK:HTTP is stubbed to answer by URL, and
;;;; records every request with its headers. Under test: the URLs and
;;;; parameters each tool sends, that a key rides only its header and never
;;;; reaches an answer, how Context7's refusals read, and how matches and
;;;; docs are shown.

(in-package #:nodecode.test)

(define-test-slice "context7" "CONTEXT7-CELL-" :start nodecode-context7:start-cell)

(define-cell-lifecycle-tests "context7"
  (:help :context7)
  (:command "context7")
  (:running
   (is (equal "https://context7.com" (nodecode-context7::setting :base-url)) "Context7's public API by default")
   (is (= 20000 (nodecode-context7::setting :max-chars)) "docs are clipped at 20000 characters")
   (is (nle::find-tool "context7_resolve") "the tools are registered")
   (is (nle::find-tool "context7_docs") "both of them"))
  (:stopped
   (is (null (nle::find-tool "context7_docs")) "and stop takes them back"))
  (:refused ("timeout" 0)
            ("max_chars" 10)
            ("max_results" 0)))

(defparameter +context7-key+ "ctx7sk-test-key-8812"
  "The API key the tests start the cell with.")

(defvar *context7-requests* nil
  "(URL HEADERS) of every request the stub saw, newest first.")

(defmacro with-context7 ((&key (start `(context7-start "api_key" +context7-key+))) routes &body body)
  "BODY with the cell started by START and NLK:HTTP answering by URL: ROUTES
are (FRAGMENT FORM), tried in order, FORM answering (values TEXT STATUS)."
  `(let ((*context7-requests* nil))
     (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                 (push (list url (getf options :headers)) *context7-requests*)
                                 (cond ,@(loop for (fragment form) in routes
                                               collect `((search ,fragment url) ,form))
                                       (t (values "{\"error\":\"no_route\",\"message\":\"unexpected\"}" 500))))
       (with-cell-stop (,start)
         ,@body))))

(defun context7-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "context7-call" name arguments)))

(defparameter *context7-matches*
  (substitute #\" #\' "{'results':[
 {'id':'/vercel/next.js','title':'Next.js','description':'The React framework.','state':'finalized','totalSnippets':8316,'stars':131745,'trustScore':9.7,'benchmarkScore':78.55,'versions':['v16.4.5','__branch__x','v15.5.28','v14.2.35']},
 {'id':'/websites/nextjs','title':'Next.js docs','description':'Next.js site.','state':'finalized','totalSnippets':9524,'stars':-1,'trustScore':10,'versions':[]},
 {'id':'/someone/next-clone','title':'Clone','state':'initial','totalSnippets':3,'stars':2}]}")
  "Three matches: a repo with versions, a website without stars, an unfinished one.")

;;; --- the key ---------------------------------------------------------------

(deftest context7-cell-a-key-rides-its-header-only ()
  (with-context7 () (("libs/search" (values *context7-matches* 200)))
    (let ((answer (context7-call "context7_resolve" "{\"library_name\": \"next.js\"}")))
      (destructuring-bind (url headers) (first *context7-requests*)
        (is (equal "https://context7.com/api/v2/libs/search?libraryName=next.js&query=next.js" url) "the name is the query when none is given")
        (is (null (search +context7-key+ url)) "the key is not in the URL")
        (is (equal (format nil "Bearer ~a" +context7-key+) (cdr (assoc "Authorization" headers :test #'equal))) "it rides Authorization as a bearer"))
      (is (null (search +context7-key+ answer)) "and never the answer")))
  (with-context7 (:start (context7-start)) (("libs/search" (values *context7-matches* 200)))
    (context7-call "context7_resolve" "{\"library_name\": \"next.js\"}")
    (is (null (assoc "Authorization" (second (first *context7-requests*)) :test #'equal)) "no key, no Authorization header")))

(deftest context7-cell-refusals-are-words-without-the-key ()
  (with-context7 () (("libs/search" (values (format nil "{\"error\":\"invalid_api_key\",\"message\":\"Invalid key ~a.\"}" +context7-key+) 401))
                     ("context?" (values "{\"error\":\"library_not_found\",\"message\":\"Library not found.\"}" 404)))
    (let ((answer (context7-call "context7_resolve" "{\"library_name\": \"react\"}")))
      (is (search "refused the API key (HTTP 401, invalid_api_key)" answer) "a bad key is said")
      (is (search "CONTEXT7_API_KEY" answer) "with where the key lives")
      (is (null (search +context7-key+ answer)) "and the key it echoed is scrubbed")
      (is (search "[redacted]" answer) "visibly"))
    (is (search "context7_resolve first" (context7-call "context7_docs" "{\"library_id\": \"/no/such\", \"query\": \"x\"}")) "an unknown id points at resolve")
    (is (null (search +context7-key+ (nodecode-context7::run-command "" nil))) "and /context7 never shows it")))

(deftest context7-cell-a-rate-limit-says-what-helps ()
  (with-context7 (:start (context7-start)) (("libs/search" (values "{\"error\":\"rate_limited\",\"message\":\"Too many requests.\"}" 429)))
    (is (search "context7.com/dashboard" (context7-call "context7_resolve" "{\"library_name\": \"react\"}")) "without a key it says a key raises the limit"))
  (with-context7 () (("libs/search" (values "{\"error\":\"rate_limited\",\"message\":\"Too many requests.\"}" 429)))
    (is (search "Wait and retry" (context7-call "context7_resolve" "{\"library_name\": \"react\"}")) "with one it says wait")))

(deftest context7-cell-an-unreachable-api-and-a-cleartext-url ()
  (with-stubbed-fdefinition (nlk:http (method url &rest options)
                              (error "connection reset (~a)" +context7-key+))
    (with-cell-stop ((context7-start "api_key" +context7-key+))
      (let ((answer (context7-call "context7_resolve" "{\"library_name\": \"react\"}")))
        (is (search "did not answer" answer) "the failure is said")
        (is (null (search +context7-key+ answer)) "without the key"))))
  (with-context7 (:start (context7-start "api_key" +context7-key+ "base_url" "http://docs.example.net")) ()
    (is (search "must be https://" (context7-call "context7_resolve" "{\"library_name\": \"react\"}")) "http to another host is refused")
    (is (null *context7-requests*) "before any request")))

;;; --- resolve ---------------------------------------------------------------

(deftest context7-cell-resolve-lists-ids-best-first ()
  (with-context7 () (("libs/search" (values *context7-matches* 200)))
    (let ((answer (context7-call "context7_resolve" "{\"library_name\": \"next.js\", \"query\": \"app router cookies\"}")))
      (is (search "query=app%20router%20cookies" (first (first *context7-requests*))) "the task ranks the matches, percent-encoded")
      (is (search "3 libraries match \"next.js\"" answer) "the matches are counted")
      (is (search "/vercel/next.js - Next.js: The React framework. (8316 snippets, 131745 stars, trust 9.7, benchmark 78.55)" answer) "a match names its id and numbers")
      (is (search "versions: v16.4.5, v15.5.28, v14.2.35" answer) "with its versions, internal branches left out")
      (is (null (search "-1 stars" answer)) "an unknown star count is not shown")
      (is (search "(3 snippets, 2 stars, initial)" answer) "an unfinished index says so")
      (is (< (search "/vercel/next.js" answer) (search "/websites/nextjs" answer)) "in Context7's order")))
  (with-context7 (:start (context7-start "max_results" 1)) (("libs/search" (values *context7-matches* 200)))
    (is (search "...and 2 more" (context7-call "context7_resolve" "{\"library_name\": \"next.js\"}")) "past max_results the rest are counted"))
  (with-context7 () (("libs/search" (values "{\"results\":[]}" 200)))
    (is (search "indexes no library" (context7-call "context7_resolve" "{\"library_name\": \"zzz\"}")) "no match is said")
    (is (search "empty" (context7-call "context7_resolve" "{\"library_name\": \"  \"}")) "a blank name is refused")))

;;; --- docs ------------------------------------------------------------------

(deftest context7-cell-docs-for-one-id-and-version ()
  (with-context7 () (("context?" (values "### Cookies\n\nSource: https://example.com/docs\n\n```ts\ncookies().set('a','b')\n```" 200)))
    (let ((answer (context7-call "context7_docs" "{\"library_id\": \"/vercel/next.js\", \"query\": \"set a cookie\", \"version\": \"v15.5.28\"}")))
      (is (equal "https://context7.com/api/v2/context?libraryId=%2Fvercel%2Fnext.js&query=set%20a%20cookie&version=v15.5.28&type=txt" (first (first *context7-requests*))) "the id, question and version ride the query")
      (is (search "Context7 docs for /vercel/next.js (version v15.5.28) on \"set a cookie\"" answer) "the answer names what it read")
      (is (search "cookies().set" answer) "and carries the snippets"))
    (context7-call "context7_docs" "{\"library_id\": \"/vercel/next.js\", \"query\": \"x\"}")
    (is (null (search "version=" (first (first *context7-requests*)))) "no version, no version parameter")))

(deftest context7-cell-docs-refuse-a-bad-id-or-version ()
  (with-context7 () ()
    (is (search "library_id is an id" (context7-call "context7_docs" "{\"library_id\": \"vercel/next.js\", \"query\": \"x\"}")) "an id starts with a slash")
    (is (search "library_id is an id" (context7-call "context7_docs" "{\"library_id\": \"/a/../../admin\", \"query\": \"x\"}")) "no dot-dot")
    (is (search "library_id is an id" (context7-call "context7_docs" "{\"library_id\": \"/a/b?x=1\", \"query\": \"x\"}")) "no query smuggled in")
    (is (search "version is a tag" (context7-call "context7_docs" "{\"library_id\": \"/a/b\", \"query\": \"x\", \"version\": \"1.0&type=json\"}")) "a version is a tag")
    (is (search "query is empty" (context7-call "context7_docs" "{\"library_id\": \"/a/b\", \"query\": \" \"}")) "a question is needed")
    (is (null *context7-requests*) "and nothing was sent")))

(deftest context7-cell-docs-are-clipped-and-empty-docs-said ()
  (with-context7 (:start (context7-start "max_chars" 500)) (("context?" (values (make-string 1200 :initial-element #\x) 200)))
    (let ((answer (context7-call "context7_docs" "{\"library_id\": \"/a/b\", \"query\": \"x\"}")))
      (is (search "[clipped at 500 of 1200 characters" answer) "past max_chars the docs are cut, saying so")
      (is (null (search (make-string 501 :initial-element #\x) answer)) "at max_chars")))
  (with-context7 () (("context?" (values "  " 200)))
    (is (search "no snippets" (context7-call "context7_docs" "{\"library_id\": \"/a/b\", \"query\": \"x\"}")) "empty docs are said")))

(deftest context7-cell-the-manual-says-the-two-steps ()
  (with-context7 () ()
    (let ((text (cddr (assoc :context7 nle::*help-topics*))))
      (is (search "context7_resolve" text) "resolve is named")
      (is (search "context7_docs" text) "docs too")
      (is (search "never shown" text) "and that the key is never shown"))))

;;; --- review regressions --------------------------------------------------------

(deftest context7-cell-scrub-never-loops ()
  (dolist (secret '("redact" "dact" "edac" "acted]" "[redacted]"))
    (with-cell-stop ((context7-start "api_key" secret))
      (let ((scrubbed (handler-case (sb-ext:with-timeout 5 (nodecode-context7::scrub (format nil "bad key ~a here ~a" secret secret)))
                        (sb-ext:timeout () :looped))))
        (is (equal "bad key [redacted] here [redacted]" scrubbed) "a key that [redacted] contains is scrubbed once per place, without looping")))))

(deftest context7-cell-base-url-names-the-host-the-key-reaches ()
  (dolist (url '("http://evil.test\\@127.0.0.1" "http://evil.test@127.0.0.1" "https://user:pw@api.example.com"
                 "https://api.example.com?x=1" "https://api.example.com#f" "https://api .example.com"
                 "https://api.example.com:99999" "https://api.example.com:x" "https://a:b:c" "ftp://api.example.com"
                 "https://" "api.example.com" "https://[::1" "http://127.0.0.1.evil.test" "http://example.com"))
    (with-cell-stop ((context7-start "api_key" +context7-key+ "base_url" url))
      (is (handler-case (progn (nodecode-context7::base-url) nil) (nodecode-context7::context7-error () t)) "a base_url whose host is not plain, or http past this machine, is refused")))
  (dolist (pair '(("HTTPS://API.example.com/" "https://API.example.com") ("https://example.com/base/" "https://example.com/base")
                  ("http://127.0.0.2:8080" "http://127.0.0.2:8080") ("HTTP://[::1]:3000" "http://[::1]:3000") ("http://localhost" "http://localhost")))
    (with-cell-stop ((context7-start "api_key" +context7-key+ "base_url" (first pair)))
      (is (equal (second pair) (nodecode-context7::base-url)) "https anywhere and http on this machine are kept, the scheme lowered"))))
