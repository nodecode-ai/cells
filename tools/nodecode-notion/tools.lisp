;;;; tools.lisp --- the Notion tools: search, pages, blocks, data sources.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Four tools read (search, get a page, read blocks, query a database) and
;;;; three write (create a page, update one, append blocks); with the
;;;; section's read_only on, the three refuse before any request. What the
;;;; integration may see and change is what the operator shared with it in
;;;; Notion: this cell adds no reach of its own. Every answer is scrubbed of
;;;; the token and clipped to max_chars.

(in-package #:nodecode-notion)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has the token scrubbed."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (handler-case (scrub (progn ,@body))
         (notion-error (condition)
           (error 'notion-error :detail (scrub (notion-error-detail condition))))))))

(defun body (&rest pairs)
  "A JSON object of PAIRS, (name value ...), leaving out every NIL value."
  (let ((object (nlk:json-object)))
    (loop for (name value) on pairs by #'cddr
          when value do (setf (gethash name object) value))
    object))

(defun whole (text)
  "TEXT cut at the section's max_chars, saying so when it is."
  (let ((limit (setting :max-chars)))
    (if (> (length text) limit)
        (format nil "~a~%[clipped at ~d of ~d characters]" (subseq text 0 limit) limit (length text))
        text)))

(defun page-size (value)
  "VALUE as how many results to ask for: the section's max_results when the
call left it out, refused outside 1 to max_results."
  (let ((limit (min 100 (setting :max-results))))
    (cond ((null value) limit)
          ((and (integerp value) (<= 1 value limit)) value)
          (t (fail "max_results is 1 to ~d (the notion section's max_results), got ~s" limit value)))))

(defun cursor (value)
  "VALUE as a start_cursor, or NIL when the call left it out."
  (unless (blank-p value)
    (notion-id value "start_cursor")))

(defun writable ()
  "Refuse when the section is read_only."
  (when (setting :read-only)
    (fail "the notion section is read_only: this cell only reads; the operator turns read_only off to let it write")))

(defun more (object)
  "Words for a next page of results, or NIL."
  (and (eq t (field object "has_more")) (stringp (field object "next_cursor"))
       (format nil "more exist: pass start_cursor ~a" (field object "next_cursor"))))

;;; --- reading blocks ------------------------------------------------------------

(defun children (id budget &optional start)
  "Up to BUDGET child blocks of block or page ID from START => (values
BLOCKS NEXT-CURSOR), NEXT-CURSOR when more remain."
  (let ((blocks '()) (next start) (seen '()))
    (loop
      (let* ((size (min 100 (- budget (length blocks))))
             (object (call-api :get (format nil "blocks/~a/children?page_size=~d~@[&start_cursor=~a~]" id size next)))
             (page (items object "results")))
        (setf blocks (append blocks page)
              next (and (eq t (field object "has_more")) (field object "next_cursor")))
        (when (or (not (stringp next)) (>= (length blocks) budget))
          (return (values blocks (and (stringp next) next))))
        ;; A page with no blocks, or a cursor Notion already gave, would
        ;; never end: stop there rather than ask again.
        (when (or (null page) (member next seen :test #'string=) (equal next start))
          (return (values blocks nil)))
        (push next seen)))))

(defun block-text (id depth &optional start)
  "The blocks under ID as lines, children indented to DEPTH levels, inside
the section's max_blocks => (values TEXT NEXT-CURSOR COUNT)."
  (let ((budget (setting :max-blocks)) (count 0) (lines '()) (top-next nil))
    (labels ((walk (id level start)
               (multiple-value-bind (blocks next) (children id (max 1 (- budget count)) start)
                 (when (= level 0) (setf top-next next))
                 (dolist (block blocks)
                   (incf count)
                   (let ((line (block-line block)))
                     (when line
                       (push (format nil "~a~a" (make-string (* 2 level) :initial-element #\Space)
                                     (if (> level 0)
                                         (substitute #\Space #\Newline line)
                                         line))
                             lines)))
                   (when (and (eq t (field block "has_children")) (< (1+ level) depth) (< count budget))
                     (walk (field block "id") (1+ level) nil))))))
      (walk id 0 start))
    (values (format nil "~{~a~^~%~}" (nreverse lines)) top-next count)))

;;; --- notion_search -------------------------------------------------------------

(nlk:define-contract search-pages
  (:doc "Search the pages and data sources (databases) the integration can see, by title, newest edits first.")
  ("query" :text :doc "words in the title; all shared pages when left out")
  ("kind" :string :options '("page" "data_source") :doc "only pages, or only data sources")
  ("max_results" :integer :doc "how many, 1 to the section's max_results (its default)")
  ("start_cursor" :string :doc "the cursor a previous answer gave, for the next results"))

(define-tool search-pages (call)
  "notion_search: titles => pages and data sources."
  (let* ((query (and (not (blank-p (search-pages-query call))) (nlk:trimmed (search-pages-query call))))
         (object (call-api :post "search"
                           (body "query" query
                                 "filter" (and (search-pages-kind call)
                                               (body "property" "object" "value" (search-pages-kind call)))
                                 "sort" (body "direction" "descending" "timestamp" "last_edited_time")
                                 "page_size" (page-size (search-pages-max-results call))
                                 "start_cursor" (cursor (search-pages-start-cursor call)))))
         (results (items object "results")))
    (if (null results)
        (format nil "Notion found nothing~@[ titled like ~s~] that the integration can see; share the page with it (its ... menu, Connections) if it should" query)
        (whole (format nil "~d result~:p~@[ for ~s~]:~%~{  ~a~^~%~}~@[~%~a~]"
                       (length results) query (mapcar #'object-line results) (more object))))))

;;; --- notion_get_page -------------------------------------------------------------

(nlk:define-contract get-page
  (:doc "Read one page: its title, URL, parent, properties and, unless asked not to, its content as markdown-like lines.")
  ("page_id" :text :required t :doc "the page's id or URL")
  ("content" :boolean :default t :doc "also read the page's blocks; true unless the call says false"))

(defun parent-text (object)
  "OBJECT's parent as words."
  (let* ((parent (field object "parent"))
         (type (field parent "type")))
    (cond ((equal type "workspace") "the workspace")
          ((stringp type) (format nil "~a ~a" (substitute #\Space #\_ (string-right-trim "_id" type)) (field parent type)))
          (t "?"))))

(define-tool get-page (call)
  "notion_get_page: one page, its properties and content."
  (let* ((id (notion-id (get-page-page-id call) "page_id"))
         (page (call-api :get (format nil "pages/~a" id))))
    (whole
     (with-output-to-string (stream)
       (format stream "page ~a - ~a~%~@[~a~%~]parent: ~a~%created ~a, edited ~a~:[~;~%[in trash]~]"
               (field page "id") (let ((title (title-of page))) (if (blank-p title) "(untitled)" title))
               (field page "url") (parent-text page)
               (field page "created_time") (field page "last_edited_time")
               (or (eq t (field page "in_trash")) (eq t (field page "archived"))))
       (let ((lines (property-lines page)))
         (when lines (format stream "~%Properties:~%~{  ~a~^~%~}" lines)))
       (when (get-page-content call)
         (multiple-value-bind (text next count) (block-text id 1)
           (format stream "~%~%Content (~d block~:p):~%~a~@[~%[more blocks: notion_read_blocks block_id ~a, start_cursor ~a]~]"
                   count (if (blank-p text) "(empty)" text) (and next id) next)))))))

;;; --- notion_read_blocks ---------------------------------------------------------

(nlk:define-contract read-blocks
  (:doc "Read the blocks under a page or block as markdown-like lines, nested children indented, up to the section's max_blocks. A line ending in (has children: ID) can be read deeper by passing that ID.")
  ("block_id" :text :required t :doc "the page's or block's id or URL")
  ("depth" :integer :default 1 :doc "how many levels of children to read, 1 to 3")
  ("start_cursor" :string :doc "the cursor a previous answer gave, for the next blocks"))

(define-tool read-blocks (call)
  "notion_read_blocks: a block's children as text."
  (let ((id (notion-id (read-blocks-block-id call) "block_id"))
        (depth (or (read-blocks-depth call) 1)))
    (unless (and (integerp depth) (<= 1 depth 3))
      (fail "depth is 1 to 3, got ~s" depth))
    (multiple-value-bind (text next count) (block-text id depth (cursor (read-blocks-start-cursor call)))
      (whole (format nil "~d block~:p under ~a:~%~a~@[~%more exist: pass start_cursor ~a~]"
                     count id (if (blank-p text) "(empty)" text) next)))))

;;; --- notion_query_database -------------------------------------------------------

(nlk:define-contract query-database
  (:doc "Query a database's rows: filter and sort them with Notion's filter and sorts objects, and read each row's title and properties. Takes a database id or URL, or a data source id.")
  ("database_id" :text :required t :doc "the database's id or URL, or one of its data source ids")
  ("filter" :object :doc "a Notion filter object, e.g. {\"property\": \"Status\", \"status\": {\"equals\": \"Done\"}}")
  ("sorts" :array :doc "Notion sort objects, e.g. [{\"property\": \"Due\", \"direction\": \"ascending\"}]")
  ("max_results" :integer :doc "how many rows, 1 to the section's max_results (its default)")
  ("start_cursor" :string :doc "the cursor a previous answer gave, for the next rows"))

(defun data-source (id)
  "ID's data source => (values DATA-SOURCE-ID OTHERS), OTHERS the database's
further data sources as lines. ID may be a database's, whose first data source
is taken, or a data source's own."
  (multiple-value-bind (object status text) (exchange :get (format nil "databases/~a" id) nil)
    (cond ((and (<= 200 status 299) (hash-table-p object))
           (let ((sources (items object "data_sources")))
             (if sources
                 (values (field (first sources) "id")
                         (mapcar (lambda (s) (format nil "~a (~a)" (field s "id") (field s "name"))) (rest sources)))
                 (fail "Notion's database ~a lists no data source; set the notion section's notion_version to 2025-09-03 or later" id))))
          ((member status '(400 404)) (values id '()))
          (t (fail "~a" (scrub (refusal status text "databases")))))))

(defun row-line (row)
  "One database row as a line: id, title, then the other properties."
  (let ((lines (property-lines row))
        (title (title-of row)))
    (nlk:clip (format nil "row ~a - ~a~{ | ~a~}" (field row "id") (if (blank-p title) "(untitled)" (nlk:one-line title))
                      (remove-if (lambda (line) (string= line (format nil "~a: ~a" (title-property-name (field row "properties")) title)))
                                 lines))
              800)))

(define-tool query-database (call)
  "notion_query_database: a database's rows."
  (let ((filter (query-database-filter call))
        (sorts (query-database-sorts call)))
    (when (and filter (not (hash-table-p filter)))
      (fail "filter is a Notion filter object"))
    (multiple-value-bind (source others) (data-source (notion-id (query-database-database-id call) "database_id"))
      (let* ((object (call-api :post (format nil "data_sources/~a/query" source)
                               (body "filter" filter
                                     "sorts" (and sorts (plusp (length sorts)) (coerce sorts 'vector))
                                     "page_size" (page-size (query-database-max-results call))
                                     "start_cursor" (cursor (query-database-start-cursor call)))))
             (rows (items object "results")))
        (whole (format nil "~d row~:p in data source ~a:~%~{  ~a~^~%~}~@[~%~a~]~@[~%this database has more data sources: ~{~a~^, ~}; pass one as database_id~]"
                       (length rows) source (mapcar #'row-line rows) (more object) others))))))

;;; --- notion_create_page ---------------------------------------------------------

(nlk:define-contract create-page
  (:doc "Create a page under a page, or a row in a database, with a title, markdown-like content and, for a database row, its property values.")
  ("parent_id" :text :required t :doc "the parent page's id or URL, or the database's (or data source's) for a row")
  ("parent_type" :string :options '("page" "database") :default "page" :doc "what parent_id names")
  ("title" :text :doc "the page's title")
  ("content" :text :doc "the page's body: # headings, - bullets, 1. numbers, - [ ] to-dos, > quotes, ``` code, --- dividers, paragraphs")
  ("properties" :object :doc "for a database row, Notion property values, e.g. {\"Status\": {\"status\": {\"name\": \"Todo\"}}}"))

(defun append-chunks (id blocks &optional after)
  "Append BLOCKS under ID in chunks of 100, after block AFTER when given =>
the number appended."
  (loop with appended = 0
        while blocks
        do (let* ((chunk (subseq blocks 0 (min 100 (length blocks))))
                  (object (call-api :patch (format nil "blocks/~a/children" id)
                                    (body "children" (coerce chunk 'vector)
                                          "position" (and after (body "type" "after_block"
                                                                      "after_block" (body "id" after)))))))
             (setf blocks (nthcdr (length chunk) blocks))
             (incf appended (length chunk))
             (when after
               (let ((last (car (last (items object "results")))))
                 (setf after (or (field last "id") after)))))
        finally (return appended)))

(define-tool create-page (call)
  "notion_create_page: a new page or row."
  (writable)
  (let* ((row (equal (create-page-parent-type call) "database"))
         (parent (notion-id (create-page-parent-id call) "parent_id"))
         (properties (or (create-page-properties call) (nlk:json-object)))
         (title (and (not (blank-p (create-page-title call))) (nlk:trimmed (create-page-title call))))
         (blocks (markdown-blocks (create-page-content call))))
    (unless (hash-table-p properties)
      (fail "properties is an object of Notion property values"))
    (let ((source (and row (data-source parent))))
      (when title
        (let ((name (if row
                        (or (title-property-name (field (call-api :get (format nil "data_sources/~a" source)) "properties"))
                            (fail "the data source ~a has no title property" source))
                        "title")))
          (setf (gethash name properties) (nlk:json-object "title" (rich title)))))
      (when (zerop (hash-table-count properties))
        (fail "a new page needs a title, or properties for a row"))
      (let* ((page (call-api :post "pages"
                             (body "parent" (if row (body "data_source_id" source) (body "page_id" parent))
                                   "properties" properties
                                   "children" (and blocks (coerce (subseq blocks 0 (min 100 (length blocks))) 'vector)))))
             (id (field page "id"))
             (rest (append-chunks id (nthcdr 100 blocks))))
        (format nil "created ~:[page~;row~] ~a - ~a~@[ - ~a~] (~d block~:p of content)"
                row id (or title (title-of page)) (field page "url") (+ (min 100 (length blocks)) rest))))))

;;; --- notion_update_page ---------------------------------------------------------

(nlk:define-contract update-page
  (:doc "Change a page's title or property values, or move it to the trash or back. Content is changed with notion_append_blocks.")
  ("page_id" :text :required t :doc "the page's id or URL")
  ("title" :text :doc "the new title")
  ("properties" :object :doc "Notion property values to set, e.g. {\"Status\": {\"status\": {\"name\": \"Done\"}}}")
  ("trash" :boolean :doc "move the page to the trash")
  ("restore" :boolean :doc "take the page out of the trash"))

(define-tool update-page (call)
  "notion_update_page: a page's title, properties or trash state."
  (writable)
  (let* ((id (notion-id (update-page-page-id call) "page_id"))
         (properties (or (update-page-properties call) (nlk:json-object)))
         (title (and (not (blank-p (update-page-title call))) (nlk:trimmed (update-page-title call))))
         (trash (eq t (update-page-trash call)))
         (restore (eq t (update-page-restore call))))
    (unless (hash-table-p properties)
      (fail "properties is an object of Notion property values"))
    (when (and trash restore)
      (fail "trash and restore cannot both be true"))
    (when title
      (let ((name (or (title-property-name (field (call-api :get (format nil "pages/~a" id)) "properties"))
                      "title")))
        (setf (gethash name properties) (nlk:json-object "title" (rich title)))))
    (when (and (zerop (hash-table-count properties)) (not trash) (not restore))
      (fail "nothing to change: give a title, properties, trash or restore"))
    (let ((page (call-api :patch (format nil "pages/~a" id)
                          (body "properties" (and (plusp (hash-table-count properties)) properties)
                                "in_trash" (cond (trash t) (restore :false))))))
      (format nil "updated page ~a - ~a~@[ - ~a~]~:[~; [in trash]~]"
              (field page "id") (let ((title (title-of page))) (if (blank-p title) "(untitled)" title))
              (field page "url") (or (eq t (field page "in_trash")) (eq t (field page "archived")))))))

;;; --- notion_append_blocks -------------------------------------------------------

(nlk:define-contract append-blocks
  (:doc "Add markdown-like content to the end of a page or block, or after one of its blocks.")
  ("block_id" :text :required t :doc "the page's or block's id or URL")
  ("content" :text :required t :doc "# headings, - bullets, 1. numbers, - [ ] to-dos, > quotes, ``` code, --- dividers, paragraphs")
  ("after" :string :doc "the id of the child block to insert after; the end when left out"))

(define-tool append-blocks (call)
  "notion_append_blocks: content added to a page or block."
  (writable)
  (let* ((id (notion-id (append-blocks-block-id call) "block_id"))
         (after (and (not (blank-p (append-blocks-after call))) (notion-id (append-blocks-after call) "after")))
         (blocks (markdown-blocks (append-blocks-content call))))
    (unless blocks
      (fail "content is empty"))
    (format nil "appended ~d block~:p to ~a~@[ after ~a~]" (append-chunks id blocks after) id after)))
