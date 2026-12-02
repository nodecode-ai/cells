;;;; cell.lisp --- the primer, the section, the key, the /exa command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "exa": {"api_key_env": "EXA_API_KEY", "timeout": 60, "max_results": 10,
;;;;           "max_chars_per_result": 3000, "max_chars": 30000}
;;;; A vetoed section ("enabled": false) installs nothing. The key is read
;;;; from the environment variable api_key_env names (or, second, the
;;;; section's api_key) and sent only as the x-api-key header.

(in-package #:nodecode-exa)

(defparameter +primer+
  "Exa web search is available through the nodecode-exa cell: an embeddings-based search engine
that finds pages by meaning, and reads them.
  exa_search        a query => the best pages with URL, date, author and the passages that
                    answer it; narrow by domain, published date or category (news, research
                    people, financial report...).
  exa_contents      URLs => their clean text, optionally with the passages and a summary
                    for a question.
  exa_find_similar  a URL => pages like it.
  exa_answer        a question => a short answer with the pages it cites.
How to work: phrase a search the way the page you want would describe itself (\"a blog post
comparing Rust async runtimes\"), not as keywords. Read the passages first; exa_contents a page
only when you need all of it. Every call costs the operator Exa credit, shown in the answer:
ask for what you need. Cite the URLs you use. The key is never shown in any answer.
The operator checks the connection with /exa."
  "What (help :exa) answers while the cell runs.")

(defun read-settings (values table)
  "The declared VALUES, plus the key: the environment variable api_key_env
names first, a literal api_key second, NIL when neither holds one."
  (declare (ignore table))
  (let* ((env (nlk:trimmed (or (getf values :api-key-env) "")))
         (literal (nlk:trimmed (or (getf values :api-key) "")))
         (from-env (and (plusp (length env))
                        (let ((value (nle::credential-env env)))
                          (and value (plusp (length (nlk:trimmed value)))
                               (nlk:trimmed value))))))
    (list* :api-key (or from-env (and (plusp (length literal)) literal))
           values)))

(defun run-command (args session-id)
  "One /exa invocation: one minimal search, which proves the key."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (handler-case
          (let ((object (call-api "search" (body "query" "Exa search engine" "numResults" 1 "type" "fast"))))
            (scrub (format nil "Exa at ~a accepted the key from api_key_env (~d result~:p~@[, ~a~])"
                           (base-url) (length (items object "results")) (cost object))))
        (exa-error (condition) (scrub (exa-error-detail condition))))
      (format nil "/exa takes nothing, and checks the connection and the key with one small search; it read ~s" args)))

(nle:define-cell exa
  (:section ("exa")
    (:guide "put an API key from https://dashboard.exa.ai/api-keys in the environment variable api_key_env names (EXA_API_KEY)")
    ("base_url" :string :default "https://api.exa.ai"
     :doc "where Exa's API answers: https://, or http:// on this machine")
    ("api_key_env" :env :default "EXA_API_KEY"
     :doc "the environment variable holding the Exa API key")
    ("api_key" :secret
     :doc "a key written here instead of named in api_key_env; the environment variable wins")
    ("timeout" :integer :default 60 :min 1
     :doc "how long one API call may take, in seconds")
    ("max_results" :integer :default 10 :min 1
     :doc "the most results one call asks for, and the default")
    ("max_chars_per_result" :integer :default 3000 :min 100
     :doc "how many characters of one page's text, passages or summary an answer carries")
    ("max_chars" :integer :default 30000 :min 1000
     :doc "how many characters one answer carries in all"))
  (:settings #'read-settings)
  (:help :exa
         "exa: Exa web search, page contents, similar pages and cited answers - (help :exa)"
         +primer+)
  (:tool "exa_search" (nlk:contract 'search-web) #'search-web)
  (:tool "exa_contents" (nlk:contract 'contents) #'contents)
  (:tool "exa_find_similar" (nlk:contract 'similar) #'similar)
  (:tool "exa_answer" (nlk:contract 'answer) #'answer)
  (:command "exa" 'run-command
            :description "Exa: check the connection and the key with one small search"
            :session nil))
