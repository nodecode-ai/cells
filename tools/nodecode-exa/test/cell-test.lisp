;;;; cell-test.lisp --- the exa cell against a stubbed Exa API.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test touches the network: NLK:HTTP is stubbed to answer by URL, and
;;;; records every request with its headers and body. Under test: the body
;;;; each tool sends, that the key rides only its header and never reaches an
;;;; answer, how Exa's refusals read, and how results are shown and clipped.

(in-package #:nodecode.test)

(define-test-slice "exa" "EXA-CELL-" :start nodecode-exa:start-cell)

(define-cell-lifecycle-tests "exa"
  (:help :exa)
  (:command "exa")
  (:running
   (is (equal "https://api.exa.ai" (nodecode-exa::setting :base-url)) "Exa's API by default")
   (is (= 10 (nodecode-exa::setting :max-results)) "ten results by default")
   (is (nle::find-tool "exa_search") "the tools are registered")
   (is (nle::find-tool "exa_answer") "all four"))
  (:stopped
   (is (null (nle::find-tool "exa_search")) "and stop takes them back"))
  (:refused ("timeout" 0)
            ("max_results" 0)
            ("max_chars" 10)))

(defparameter +exa-key+ "exa-test-key-40c9"
  "The API key the tests start the cell with.")

(defvar *exa-requests* nil
  "(URL HEADERS BODY) of every request the stub saw, newest first; BODY decoded.")

(defmacro with-exa ((&key (start `(exa-start "api_key" +exa-key+))) routes &body body)
  "BODY with the cell started by START and NLK:HTTP answering by URL: ROUTES
are (FRAGMENT FORM), tried in order, FORM answering (values TEXT STATUS)."
  `(let ((*exa-requests* nil))
     (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                 (push (list url (getf options :headers)
                                             (let ((content (getf options :content)))
                                               (and content (nlk:decode-json content))))
                                       *exa-requests*)
                                 (cond ,@(loop for (fragment form) in routes
                                               collect `((search ,fragment url) ,form))
                                       (t (values "{\"error\":\"unexpected\"}" 500))))
       (with-cell-stop (,start)
         ,@body))))

(defun exa-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "exa-call" name arguments)))

(defun exa-sent (&rest keys)
  "The value at KEYS in the newest request's body."
  (let ((object (third (first *exa-requests*))))
    (dolist (key keys object)
      (setf object (and (hash-table-p object) (gethash key object))))))

(defparameter *exa-results*
  (substitute #\" #\' "{'requestId':'r1','results':[
 {'id':'https://a.example/post','title':'Async runtimes compared','url':'https://a.example/post','publishedDate':'2025-03-04T00:00:00.000Z','author':'Ann','highlights':['Tokio leads.','Smol is small.'],'summary':'A comparison.'},
 {'id':'https://b.example/','title':'','url':'https://b.example/','text':'Body text here.'}],
 'costDollars':{'total':0.0075}}")
  "Two results: one with a date, author, highlights and summary; one untitled with text.")

;;; --- the key ---------------------------------------------------------------

(deftest exa-cell-the-key-rides-its-header-only ()
  (with-exa () (("/search" (values *exa-results* 200)))
    (let ((answer (exa-call "exa_search" "{\"query\": \"a blog post comparing Rust async runtimes\"}")))
      (destructuring-bind (url headers body) (first *exa-requests*)
        (is (equal "https://api.exa.ai/search" url) "POST to /search")
        (is (equal +exa-key+ (cdr (assoc "x-api-key" headers :test #'equal))) "the key rides x-api-key")
        (is (null (search +exa-key+ (nlk:encode-json-object body))) "not the body"))
      (is (null (search +exa-key+ answer)) "and never the answer"))))

(deftest exa-cell-no-key-is-refused-before-a-request ()
  (with-exa (:start (exa-start)) ()
    (let ((answer (exa-call "exa_search" "{\"query\": \"x\"}")))
      (is (search "no Exa API key" answer) "the missing key is said")
      (is (search "EXA_API_KEY" answer) "with where it goes")
      (is (null *exa-requests*) "before any request"))))

(deftest exa-cell-refusals-are-words-without-the-key ()
  (with-exa () (("/search" (values (format nil "{\"requestId\":\"r\",\"error\":\"Invalid API key ~a\",\"tag\":\"INVALID_API_KEY\"}" +exa-key+) 401))
                ("/answer" (values "{\"error\":\"No credits left\"}" 402))
                ("/contents" (values "{\"error\":\"slow down\"}" 429)))
    (let ((answer (exa-call "exa_search" "{\"query\": \"x\"}")))
      (is (search "Exa refused the API key (HTTP 401, INVALID_API_KEY)" answer) "a bad key is said")
      (is (search "EXA_API_KEY" answer) "with where the key lives")
      (is (null (search +exa-key+ answer)) "and the key it echoed is scrubbed")
      (is (search "[redacted]" answer) "visibly"))
    (is (search "lack of credits" (exa-call "exa_answer" "{\"query\": \"x\"}")) "no credit is said")
    (is (search "Wait and retry" (exa-call "exa_contents" "{\"urls\": [\"https://a.example/\"]}")) "a rate limit too")
    (is (null (search +exa-key+ (nodecode-exa::run-command "" nil))) "and /exa never shows the key"))
  (with-stubbed-fdefinition (nlk:http (method url &rest options)
                              (error "TLS failure (~a)" +exa-key+))
    (with-cell-stop ((exa-start "api_key" +exa-key+))
      (let ((answer (exa-call "exa_search" "{\"query\": \"x\"}")))
        (is (search "did not answer" answer) "an unreachable API is said")
        (is (null (search +exa-key+ answer)) "without the key")))))

(deftest exa-cell-a-cleartext-base-url-is-refused ()
  (with-exa (:start (exa-start "api_key" +exa-key+ "base_url" "http://exa.example.net")) ()
    (is (search "never sent in clear" (exa-call "exa_search" "{\"query\": \"x\"}")) "http to another host is refused")
    (is (null *exa-requests*) "before any request")))

;;; --- search ----------------------------------------------------------------

(deftest exa-cell-search-sends-its-filters ()
  (with-exa () (("/search" (values *exa-results* 200)))
    (exa-call "exa_search" "{\"query\": \"rust runtimes\", \"type\": \"deep\", \"num_results\": 3, \"include_domains\": [\"a.example\", \" \"], \"start_published_date\": \"2025-01-31\", \"category\": \"news\"}")
    (is (equal "rust runtimes" (exa-sent "query")) "the query")
    (is (equal "deep" (exa-sent "type")) "the type")
    (is (eql 3 (exa-sent "numResults")) "the count")
    (is (equalp #("a.example") (exa-sent "includeDomains")) "the domains, blanks dropped")
    (is (equal "2025-01-31" (exa-sent "startPublishedDate")) "the date")
    (is (equal "news" (exa-sent "category")) "the category")
    (is (null (exa-sent "excludeDomains")) "what the call left out is not sent")
    (is (equal "rust runtimes" (exa-sent "contents" "highlights" "query")) "highlights for the query by default")
    (exa-call "exa_search" "{\"query\": \"x\", \"contents\": \"text\"}")
    (is (eql 3000 (exa-sent "contents" "text" "maxCharacters")) "text is capped at max_chars_per_result")
    (is (eql 10 (exa-sent "numResults")) "max_results when no count is asked")
    (exa-call "exa_search" "{\"query\": \"x\", \"contents\": \"none\"}")
    (is (null (exa-sent "contents")) "none fetches no contents")))

(deftest exa-cell-search-refuses-bad-values ()
  (with-exa () ()
    (is (search "num_results is 1 to 10" (exa-call "exa_search" "{\"query\": \"x\", \"num_results\": 50}")) "past max_results")
    (is (search "ISO 8601" (exa-call "exa_search" "{\"query\": \"x\", \"end_published_date\": \"last week\"}")) "a date is a date")
    (is (search "domains like" (exa-call "exa_search" "{\"query\": \"x\", \"exclude_domains\": [\"a b\"]}")) "a domain has no blanks")
    (is (search "query is empty" (exa-call "exa_search" "{\"query\": \"  \"}")) "a query is needed")
    (is (null *exa-requests*) "and nothing was sent")))

(deftest exa-cell-results-read-as-numbered-blocks ()
  (with-exa () (("/search" (values *exa-results* 200)))
    (let ((answer (exa-call "exa_search" "{\"query\": \"runtimes\"}")))
      (is (search "Exa search for \"runtimes\": 2 results (cost $0.0075)" answer) "the count and the cost")
      (is (search "1. Async runtimes compared - https://a.example/post (published 2025-03-04, by Ann)" answer) "title, URL, date and author")
      (is (search "summary: A comparison." answer) "the summary")
      (is (search "highlights: Tokio leads. ... Smol is small." answer) "the passages")
      (is (search "2. (untitled) - https://b.example/" answer) "an untitled page")
      (is (search "text: Body text here." answer) "and its text")))
  (with-exa (:start (exa-start "api_key" +exa-key+ "max_chars" 1000 "max_chars_per_result" 100))
      (("/search" (values (format nil "{\"results\":[{\"url\":\"https://c.example/\",\"text\":\"~a\"}]}" (make-string 5000 :initial-element #\y)) 200)))
    (let ((answer (exa-call "exa_search" "{\"query\": \"y\"}")))
      (is (null (search (make-string 101 :initial-element #\y) answer)) "one page's text stops at max_chars_per_result"))))

;;; --- contents, similar, answer --------------------------------------------

(deftest exa-cell-contents-read-urls ()
  (with-exa () (("/contents" (values (substitute #\" #\' "{'results':[{'url':'https://a.example/','title':'A','text':'Hello.'}],'statuses':[{'id':'https://a.example/','status':'success'},{'id':'https://gone.example/','status':'error','error':{'tag':'CRAWL_NOT_FOUND'}}]}") 200)))
    (let ((answer (exa-call "exa_contents" "{\"urls\": [\"https://a.example/\", \"https://gone.example/\"], \"query\": \"greeting\", \"max_age_hours\": 0}")))
      (is (equalp #("https://a.example/" "https://gone.example/") (exa-sent "urls")) "the URLs")
      (is (equal "greeting" (exa-sent "summary" "query")) "a query asks for a summary")
      (is (eql 0 (exa-sent "maxAgeHours")) "and max_age_hours rides")
      (is (search "text: Hello." answer) "a page's text")
      (is (search "could not read https://gone.example/ (CRAWL_NOT_FOUND)" answer) "a page Exa could not read is said")))
  (with-exa () ()
    (is (search "http:// or https://" (exa-call "exa_contents" "{\"urls\": [\"file:///etc/passwd\"]}")) "only web URLs")
    (is (search "urls is empty" (exa-call "exa_contents" "{\"urls\": []}")) "at least one")
    (is (null *exa-requests*) "and nothing was sent")))

(deftest exa-cell-find-similar-and-answer ()
  (with-exa () (("/findSimilar" (values *exa-results* 200))
                ("/answer" (values (substitute #\" #\' "{'answer':'Tokio is the most used.','citations':[{'title':'Survey','url':'https://s.example/','publishedDate':'2025-05-01'}],'costDollars':{'total':0.005}}") 200)))
    (let ((answer (exa-call "exa_find_similar" "{\"url\": \"https://a.example/post\", \"exclude_source_domain\": true}")))
      (is (equal "https://a.example/post" (exa-sent "url")) "the URL")
      (is (eq t (exa-sent "excludeSourceDomain")) "and the source domain left out")
      (is (null (exa-sent "contents")) "no contents by default")
      (is (search "Pages like https://a.example/post: 2 results" answer) "the pages"))
    (let ((answer (exa-call "exa_answer" "{\"query\": \"most used rust runtime?\"}")))
      (is (search "Exa's answer to \"most used rust runtime?\" (cost $0.0050)" answer) "the answer is headed with its cost")
      (is (search "Tokio is the most used." answer) "and said")
      (is (search "1. Survey - https://s.example/ (published 2025-05-01)" answer) "with its sources"))))

(deftest exa-cell-the-manual-says-the-tools-and-the-cost ()
  (with-exa () ()
    (let ((text (cddr (assoc :exa nle::*help-topics*))))
      (is (search "exa_find_similar" text) "the tools are named")
      (is (search "credit" text) "that calls cost")
      (is (search "never shown" text) "and that the key is never shown"))))

;;; --- review regressions --------------------------------------------------------

(deftest exa-cell-scrub-never-loops ()
  (dolist (secret '("redact" "dact" "edac" "acted]" "[redacted]"))
    (with-cell-stop ((exa-start "api_key" secret))
      (let ((scrubbed (handler-case (sb-ext:with-timeout 5 (nodecode-exa::scrub (format nil "bad key ~a here ~a" secret secret)))
                        (sb-ext:timeout () :looped))))
        (is (equal "bad key [redacted] here [redacted]" scrubbed) "a key that [redacted] contains is scrubbed once per place, without looping")))))

(deftest exa-cell-base-url-names-the-host-the-key-reaches ()
  (dolist (url '("http://evil.test\\@127.0.0.1" "http://evil.test@127.0.0.1" "https://user:pw@api.example.com"
                 "https://api.example.com?x=1" "https://api.example.com#f" "https://api .example.com"
                 "https://api.example.com:99999" "https://api.example.com:x" "https://a:b:c" "ftp://api.example.com"
                 "https://" "api.example.com" "https://[::1" "http://127.0.0.1.evil.test" "http://example.com"))
    (with-cell-stop ((exa-start "api_key" +exa-key+ "base_url" url))
      (is (handler-case (progn (nodecode-exa::base-url) nil) (nodecode-exa::exa-error () t)) "a base_url whose host is not plain, or http past this machine, is refused")))
  (dolist (pair '(("HTTPS://API.example.com/" "https://API.example.com") ("https://example.com/base/" "https://example.com/base")
                  ("http://127.0.0.2:8080" "http://127.0.0.2:8080") ("HTTP://[::1]:3000" "http://[::1]:3000") ("http://localhost" "http://localhost")))
    (with-cell-stop ((exa-start "api_key" +exa-key+ "base_url" (first pair)))
      (is (equal (second pair) (nodecode-exa::base-url)) "https anywhere and http on this machine are kept, the scheme lowered"))))
