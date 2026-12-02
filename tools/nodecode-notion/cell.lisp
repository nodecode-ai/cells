;;;; cell.lisp --- the primer, the section, the token, the /notion command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "notion": {"token_env": "NOTION_TOKEN", "notion_version": "2026-03-11",
;;;;              "read_only": false, "timeout": 30, "max_results": 25,
;;;;              "max_blocks": 300, "max_chars": 30000}
;;;; A vetoed section ("enabled": false) installs nothing. The token is read
;;;; from the environment variable token_env names (or, second, the section's
;;;; token) and sent only as the Authorization header.

(in-package #:nodecode-notion)

(defparameter +primer+
  "Notion is available through the nodecode-notion cell: the pages and databases the operator
shared with its integration.
  notion_search          titles => pages and data sources (databases), newest edits first.
  notion_get_page        one page: title, URL, parent, properties, content.
  notion_read_blocks     the blocks under a page or block, nested children to depth 3.
  notion_query_database  a database's rows, with Notion's filter and sorts objects.
  notion_create_page     a page under a page, or a row in a database.
  notion_update_page     a page's title or properties; trash or restore it.
  notion_append_blocks   content added to a page or block, at the end or after a block.
Ids: pass a page's URL or id as given; any form works. Content is written markdown-like
(# headings, - bullets, 1. numbers, - [ ] to-dos, > quotes, ``` code, --- dividers);
inline bold, italics and links are kept as plain text.
How to work: notion_search to find the page, notion_get_page to read it, then change only
what the operator asked for; say what you changed and link the page. Notion cannot see a
page until it is shared with the integration (its ... menu, Connections). With the section's
read_only on, the three writing tools refuse. The token is never shown in any answer.
The operator checks the connection with /notion."
  "What (help :notion) answers while the cell runs.")

(defun read-settings (values table)
  "The declared VALUES, plus the token: the environment variable token_env
names first, a literal token second, NIL when neither holds one."
  (declare (ignore table))
  (let* ((env (nlk:trimmed (or (getf values :token-env) "")))
         (literal (nlk:trimmed (or (getf values :token) "")))
         (from-env (and (plusp (length env))
                        (let ((value (nle::credential-env env)))
                          (and value (plusp (length (nlk:trimmed value)))
                               (nlk:trimmed value))))))
    (list* :token (or from-env (and (plusp (length literal)) literal))
           values)))

(defun run-command (args session-id)
  "One /notion invocation: the token's bot and workspace."
  (declare (ignore session-id))
  (if (string= "" (nlk:trimmed (or args "")))
      (handler-case
          (let ((me (call-api :get "users/me")))
            (scrub (format nil "Notion at ~a accepted the token: integration ~s~@[ in workspace ~s~], Notion-Version ~a, ~:[reads and writes~;read_only~]"
                           (base-url) (or (field me "name") "?") (field me "bot" "workspace_name")
                           (setting :notion-version) (setting :read-only))))
        (notion-error (condition) (scrub (notion-error-detail condition))))
      (format nil "/notion takes nothing, and checks the connection and the token; it read ~s" args)))

(nle:define-cell notion
  (:section ("notion")
    (:guide "create an internal integration at https://www.notion.so/profile/integrations, share the pages it may use with it (... menu, Connections), and put its token in the environment variable token_env names (NOTION_TOKEN)")
    ("base_url" :string :default "https://api.notion.com"
     :doc "where Notion's API answers: https://, or http:// on this machine")
    ("token_env" :env :default "NOTION_TOKEN"
     :doc "the environment variable holding the integration token")
    ("token" :secret
     :doc "a token written here instead of named in token_env; the environment variable wins")
    ("notion_version" :string :default "2026-03-11"
     :doc "the Notion-Version header: the API version this cell reads and writes")
    ("read_only" :boolean :default nil
     :doc "refuse notion_create_page, notion_update_page and notion_append_blocks")
    ("timeout" :integer :default 30 :min 1
     :doc "how long one API call may take, in seconds")
    ("max_results" :integer :default 25 :min 1
     :doc "the most search results or rows one call asks for (Notion's ceiling is 100), and the default")
    ("max_blocks" :integer :default 300 :min 1
     :doc "how many blocks one page or block read takes in")
    ("max_chars" :integer :default 30000 :min 1000
     :doc "how many characters one answer carries"))
  (:settings #'read-settings)
  (:help :notion
         "notion: Notion search, pages, databases and blocks - (help :notion)"
         +primer+)
  (:tool "notion_search" (nlk:contract 'search-pages) #'search-pages)
  (:tool "notion_get_page" (nlk:contract 'get-page) #'get-page)
  (:tool "notion_read_blocks" (nlk:contract 'read-blocks) #'read-blocks)
  (:tool "notion_query_database" (nlk:contract 'query-database) #'query-database)
  (:tool "notion_create_page" (nlk:contract 'create-page) #'create-page)
  (:tool "notion_update_page" (nlk:contract 'update-page) #'update-page)
  (:tool "notion_append_blocks" (nlk:contract 'append-blocks) #'append-blocks)
  (:command "notion" 'run-command
            :description "Notion: check the connection and the token"
            :session nil))
