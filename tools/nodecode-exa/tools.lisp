;;;; tools.lisp --- the Exa tools: search, contents, similar pages, answers.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Each tool builds one JSON body from the call, sends it, and reads the
;;;; results down to title, URL, date, author and whatever contents were
;;;; asked for, each page's text clipped to max_chars_per_result and the
;;;; whole answer to max_chars. Every answer says what the call cost when
;;;; Exa reports it, and is scrubbed of the key.

(in-package #:nodecode-exa)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has the API key scrubbed."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (handler-case (scrub (progn ,@body))
         (exa-error (condition)
           (error 'exa-error :detail (scrub (exa-error-detail condition))))))))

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

(defun items (object &rest keys)
  "The JSON array at KEYS as a list, empty when there is none."
  (let ((found (apply #'field object keys)))
    (if (and (vectorp found) (not (stringp found))) (coerce found 'list) '())))

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun body (&rest pairs)
  "A JSON object of PAIRS, (name value ...), leaving out every NIL value."
  (let ((object (nlk:json-object)))
    (loop for (name value) on pairs by #'cddr
          when value do (setf (gethash name object) value))
    object))

(defun required-text (value what)
  "VALUE trimmed, refused when it is empty."
  (when (blank-p value)
    (fail "~a is empty" what))
  (nlk:trimmed value))

(defun web-url (value what)
  "VALUE trimmed, refused unless it is an http(s) URL."
  (let ((url (required-text value what)))
    (unless (and (or (uiop:string-prefix-p "http://" url) (uiop:string-prefix-p "https://" url))
                 (notany (lambda (c) (member c '(#\Space #\Tab #\Newline))) url))
      (fail "~a must be an http:// or https:// URL, got ~s" what value))
    url))

(defun domains (value what)
  "VALUE, an array of domains, as a vector of trimmed strings, NIL when empty."
  (let ((list (remove-if #'blank-p (coerce (or value '()) 'list))))
    (dolist (domain list)
      (when (find-if (lambda (c) (member c '(#\Space #\Tab #\Newline))) (nlk:trimmed domain))
        (fail "~a holds domains like example.com, got ~s" what domain)))
    (and list (coerce (mapcar #'nlk:trimmed list) 'vector))))

(defun date (value what)
  "VALUE as an ISO 8601 date or date-time, or NIL when the call left it out."
  (unless (blank-p value)
    (let ((text (nlk:trimmed value)))
      (unless (and (>= (length text) 10)
                   (every #'digit-char-p (subseq text 0 4))
                   (char= #\- (char text 4)) (char= #\- (char text 7))
                   (every #'digit-char-p (subseq text 5 7))
                   (every #'digit-char-p (subseq text 8 10))
                   (every (lambda (c) (or (alphanumericp c) (find c "-:.+Z"))) text))
        (fail "~a is an ISO 8601 date like 2025-01-31, got ~s" what value))
      text)))

(defun result-count (value)
  "VALUE as how many results to ask for: the section's max_results when the
call left it out, refused outside 1 to max_results."
  (let ((limit (setting :max-results)))
    (cond ((null value) limit)
          ((and (integerp value) (<= 1 value limit)) value)
          (t (fail "num_results is 1 to ~d (the exa section's max_results), got ~s" limit value)))))

(defun contents-for (mode query)
  "The contents object for MODE (none, highlights, text or summary), or NIL
for none."
  (let ((chars (setting :max-chars-per-result)))
    (cond ((equal mode "text") (body "text" (body "maxCharacters" chars)))
          ((equal mode "summary") (body "summary" (body "query" query)))
          ((equal mode "highlights") (body "highlights" (body "query" query "maxCharacters" (min chars 2000))))
          (t nil))))

(defun clip-to (text limit)
  "TEXT on one line, cut at LIMIT characters."
  (nlk:clip (nlk:one-line text) limit))

(defun result-lines (results)
  "RESULTS, Exa's result objects, as numbered blocks."
  (let ((limit (setting :max-chars-per-result)))
    (loop for result in results
          for n from 1
          collect (with-output-to-string (stream)
                    (format stream "~d. ~a - ~a~@[ (~{~a~^, ~})~]" n
                            (or (text result "title") "(untitled)") (or (text result "url") "?")
                            (remove nil (list (let ((d (text result "publishedDate"))) (and d (format nil "published ~a" (subseq d 0 (min 10 (length d))))))
                                              (let ((a (text result "author"))) (and a (format nil "by ~a" a))))))
                    (let ((summary (text result "summary")))
                      (when summary (format stream "~%   summary: ~a" (clip-to summary limit))))
                    (let ((highlights (remove-if #'blank-p (items result "highlights"))))
                      (when highlights
                        (format stream "~%   highlights: ~a" (clip-to (format nil "~{~a~^ ... ~}" highlights) limit))))
                    (let ((body (field result "text")))
                      (when (and (stringp body) (plusp (length (nlk:trimmed body))))
                        (format stream "~%   text: ~a" (clip-to body limit))))))))

(defun cost (object)
  "The call's cost as words, or NIL when Exa did not report one."
  (let ((total (field object "costDollars" "total")))
    (and (realp total) (format nil "cost $~,4f" total))))

(defun whole (text)
  "TEXT cut at the section's max_chars, saying so when it is."
  (let ((limit (setting :max-chars)))
    (if (> (length text) limit)
        (format nil "~a~%[clipped at ~d of ~d characters]" (subseq text 0 limit) limit (length text))
        text)))

(defun results-answer (heading object)
  "HEADING, the results of OBJECT and their cost as one answer."
  (let ((results (items object "results")))
    (whole (format nil "~a: ~d result~:p~@[ (~a)~]~%~{~a~^~%~}"
                   heading (length results) (cost object) (result-lines results)))))


;;; --- exa_search --------------------------------------------------------------

(nlk:define-contract search-web
  (:doc "Search the web with Exa's embeddings-based search: describe the page you want in plain words and get the best matches with their URL, date and the passages that answer the query. Narrow by domain, date and category.")
  ("query" :text :required t :doc "what to find, phrased the way a page about it would read")
  ("type" :string :slot search-type :options '("auto" "fast" "instant" "deep") :default "auto" :doc "auto lets Exa choose; fast and instant trade depth for speed; deep searches harder and costs more")
  ("num_results" :integer :doc "how many results, 1 to the section's max_results (its default)")
  ("include_domains" :array :of :string :doc "only results from these domains, e.g. [\"arxiv.org\"]")
  ("exclude_domains" :array :of :string :doc "no results from these domains")
  ("start_published_date" :string :doc "only pages published on or after this ISO date, e.g. 2025-01-31")
  ("end_published_date" :string :doc "only pages published on or before this ISO date")
  ("category" :string :options '("company" "publication" "news" "personal site" "financial report" "people") :doc "a kind of page to focus on")
  ("contents" :string :options (quote ("highlights" "text" "summary" "none")) :default "highlights" :doc "what to fetch of each result: the passages matching the query (highlights), its text, a summary, or none"))

(define-tool search-web (call)
  "exa_search: a query => the best pages, with their passages."
  (let* ((query (required-text (search-web-query call) "query"))
         (object (call-api "search"
                           (body "query" query
                                 "type" (or (search-web-search-type call) "auto")
                                 "numResults" (result-count (search-web-num-results call))
                                 "includeDomains" (domains (search-web-include-domains call) "include_domains")
                                 "excludeDomains" (domains (search-web-exclude-domains call) "exclude_domains")
                                 "startPublishedDate" (date (search-web-start-published-date call) "start_published_date")
                                 "endPublishedDate" (date (search-web-end-published-date call) "end_published_date")
                                 "category" (search-web-category call)
                                 "contents" (contents-for (or (search-web-contents call) "highlights") query)))))
    (results-answer (format nil "Exa search for ~s" query) object)))

;;; --- exa_contents ------------------------------------------------------------

(nlk:define-contract contents
  (:doc "Fetch the clean text of web pages by URL through Exa, cached or crawled live, optionally with the passages or a summary that answer a question.")
  ("urls" :array :of :string :required t :doc "the http(s) URLs to read, at most the section's max_results")
  ("query" :text :doc "a question: Exa then answers it per page as highlights and a summary")
  ("max_age_hours" :integer :doc "crawl live when Exa's copy is older than this many hours; 0 always crawls"))

(define-tool contents (call)
  "exa_contents: URLs => their text."
  (let* ((urls (mapcar (lambda (url) (web-url url "each of urls"))
                       (remove-if #'blank-p (coerce (or (contents-urls call) '()) 'list))))
         (query (and (not (blank-p (contents-query call))) (nlk:trimmed (contents-query call))))
         (age (contents-max-age-hours call))
         (chars (setting :max-chars-per-result)))
    (cond ((null urls) (fail "urls is empty"))
          ((> (length urls) (setting :max-results))
           (fail "urls holds ~d; at most ~d (the exa section's max_results) per call" (length urls) (setting :max-results))))
    (when (and age (not (and (integerp age) (>= age 0))))
      (fail "max_age_hours is a count of hours, got ~s" age))
    (let ((object (call-api "contents"
                            (body "urls" (coerce urls 'vector)
                                  "text" (body "maxCharacters" chars)
                                  "highlights" (and query (body "query" query "maxCharacters" (min chars 2000)))
                                  "summary" (and query (body "query" query))
                                  "maxAgeHours" age))))
      (let ((failed (remove-if (lambda (status) (equal (text status "status") "success"))
                               (items object "statuses"))))
        (concatenate 'string
                     (results-answer "Exa contents" object)
                     (format nil "~{~%could not read ~a~^~}"
                             (mapcar (lambda (status)
                                       (format nil "~a (~a)" (or (text status "id") "?")
                                               (or (text status "error" "tag") (text status "status") "error")))
                                     failed)))))))

;;; --- exa_find_similar ---------------------------------------------------------

(nlk:define-contract similar
  (:doc "Find pages like a given page through Exa: competitors, related papers, other posts on the same topic.")
  ("url" :text :required t :doc "the http(s) URL of the page to find others like")
  ("num_results" :integer :doc "how many results, 1 to the section's max_results (its default)")
  ("include_domains" :array :of :string :doc "only results from these domains")
  ("exclude_domains" :array :of :string :doc "no results from these domains")
  ("exclude_source_domain" :boolean :doc "leave out pages from the URL's own domain")
  ("contents" :string :options (quote ("highlights" "text" "summary" "none")) :default "none" :doc "what to fetch of each result: highlights, text, a summary, or none"))

(define-tool similar (call)
  "exa_find_similar: a URL => pages like it."
  (let* ((url (web-url (similar-url call) "url"))
         (object (call-api "findSimilar"
                           (body "url" url
                                 "numResults" (result-count (similar-num-results call))
                                 "includeDomains" (domains (similar-include-domains call) "include_domains")
                                 "excludeDomains" (domains (similar-exclude-domains call) "exclude_domains")
                                 "excludeSourceDomain" (and (eq t (similar-exclude-source-domain call)) t)
                                 "contents" (contents-for (or (similar-contents call) "none") nil)))))
    (results-answer (format nil "Pages like ~a" url) object)))

;;; --- exa_answer --------------------------------------------------------------

(nlk:define-contract answer
  (:doc "Ask Exa a question: it searches the web and answers in a few sentences, with the pages it cites.")
  ("query" :text :required t :doc "the question")
  ("citation_text" :boolean :doc "also carry each cited page's text, clipped"))

(define-tool answer (call)
  "exa_answer: a question => Exa's answer and its citations."
  (let* ((query (required-text (answer-query call) "query"))
         (object (call-api "answer" (body "query" query "text" (and (eq t (answer-citation-text call)) t))))
         (reply (field object "answer")))
    (whole (format nil "Exa's answer to ~s~@[ (~a)~]:~%~a~@[~%~%Sources:~%~{~a~^~%~}~]"
                   query (cost object)
                   (cond ((stringp reply) (nlk:trimmed reply))
                         ((null reply) "(no answer)")
                         (t (nlk:encode-json-object reply)))
                   (result-lines (items object "citations"))))))
