;;;; cell.lisp --- the primer, the section, the key, the /context7 command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "context7": {"api_key_env": "CONTEXT7_API_KEY", "timeout": 30,
;;;;                "max_chars": 20000, "max_results": 10}
;;;; A vetoed section ("enabled": false) installs nothing. The key is
;;;; optional, read from the environment variable api_key_env names (or,
;;;; second, the section's api_key) and sent only as the Authorization header.

(in-package #:nodecode-context7)

(defparameter +primer+
  "Context7 is available through the nodecode-context7 cell: current, version-specific
documentation and code examples for thousands of libraries, read from Context7's index.
  context7_resolve  a library name => the Context7 ids that match, best first, with snippet
                    counts, trust scores and the versions indexed.
  context7_docs     one id and a question => the snippets that answer it, with their sources;
                    pin a version the project uses.
How to work: before writing code against a library whose API may have moved since your
training, context7_resolve its name (skip it when the operator gave an id like
/vercel/next.js), pick the best-trusted id, then context7_docs that id with a specific
question. Prefer what the docs say over what you remember; cite the source URL they give.
No key is needed; with one, Context7 allows more calls. The key is never shown in any answer.
The operator checks the connection with /context7."
  "What (help :context7) answers while the cell runs.")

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
  "One /context7 invocation: the connection and whether a key rides it."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (handler-case
          (let ((object (nlk:decode-json (call-api "libs/search" "libraryName" "react" "query" "react"))))
            (scrub (format nil "Context7 at ~a answers (~d matches for react), ~:[without a key~;with the key from api_key_env~]"
                           (base-url) (length (items object "results")) (api-key))))
        (context7-error (condition) (scrub (context7-error-detail condition))))
      (format nil "/context7 takes nothing, and checks the connection to Context7; it read ~s" args)))

(nle:define-cell context7
  (:section ("context7")
    (:guide "works without a key; for a higher rate limit put a free key from https://context7.com/dashboard in the environment variable api_key_env names (CONTEXT7_API_KEY)")
    ("base_url" :string :default "https://context7.com"
     :doc "where Context7's API answers: https://, or http:// on this machine")
    ("api_key_env" :env :default "CONTEXT7_API_KEY"
     :doc "the environment variable holding an optional Context7 API key")
    ("api_key" :secret
     :doc "a key written here instead of named in api_key_env; the environment variable wins")
    ("timeout" :integer :default 30 :min 1
     :doc "how long one API call may take, in seconds")
    ("max_chars" :integer :default 20000 :min 500
     :doc "how many characters of documentation one context7_docs answer carries")
    ("max_results" :integer :default 10 :min 1
     :doc "how many libraries one context7_resolve answer lists"))
  (:settings #'read-settings)
  (:help :context7
         "context7: current, version-pinned library docs from Context7 - (help :context7)"
         +primer+)
  (:tool "context7_resolve" (nlk:contract 'resolve) #'resolve)
  (:tool "context7_docs" (nlk:contract 'docs) #'docs)
  (:command "context7" 'run-command
            :description "Context7: check the connection and the key"
            :session nil))
