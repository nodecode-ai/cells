;;;; tools.lisp --- the Context7 tools: resolve a library, read its docs.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Two steps, as Context7 means them: context7_resolve turns a name into
;;;; the library ids Context7 indexes, ranked for the task at hand, and
;;;; context7_docs reads the snippets of one id that answer a question,
;;;; optionally pinned to a version. Every answer is scrubbed of the key and
;;;; clipped to the section's max_chars.

(in-package #:nodecode-context7)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has the API key scrubbed."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (handler-case (scrub (progn ,@body))
         (context7-error (condition)
           (error 'context7-error :detail (scrub (context7-error-detail condition))))))))

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun items (object &rest keys)
  "The JSON array at KEYS as a list, empty when there is none."
  (let ((found (apply #'field object keys)))
    (if (and (vectorp found) (not (stringp found))) (coerce found 'list) '())))

(defun blank-p (value)
  "True when VALUE is no string, or one with nothing but blanks."
  (not (and (stringp value) (plusp (length (nlk:trimmed value))))))

(defun required-text (value what)
  "VALUE trimmed, refused when it is empty."
  (when (blank-p value)
    (fail "~a is empty" what))
  (nlk:trimmed value))

(defun library-id (value)
  "VALUE as a Context7 library id: /owner/repo, /websites/name, optionally
with a version segment, of letters, digits and . _ - @ / only."
  (let ((id (required-text value "library_id")))
    (unless (and (char= #\/ (char id 0))
                 (> (length id) 1)
                 (every (lambda (c) (or (alphanumericp c) (find c "._-@/+"))) id)
                 (not (search ".." id))
                 (not (search "//" id)))
      (fail "library_id is an id context7_resolve answered, like /vercel/next.js; got ~s" value))
    id))

(defun version-text (value)
  "VALUE as a version tag, or NIL when the call left it out."
  (unless (blank-p value)
    (let ((version (nlk:trimmed value)))
      (unless (every (lambda (c) (or (alphanumericp c) (find c "._-+"))) version)
        (fail "version is a tag like v15.1.8 or 4.2; got ~s" value))
      version)))

(defun clipped (text)
  "TEXT cut at the section's max_chars, saying so when it is."
  (let ((limit (setting :max-chars)))
    (if (> (length text) limit)
        (format nil "~a~%[clipped at ~d of ~d characters: ask a narrower query]"
                (subseq text 0 limit) limit (length text))
        text)))

(defun number-text (value)
  "VALUE, a JSON number, as short text: an integer as is, a fraction to two
places without trailing zeros; NIL for anything else."
  (cond ((integerp value) (princ-to-string value))
        ((realp value)
         (let ((text (string-right-trim "0" (format nil "~,2f" value))))
           (string-right-trim "." text)))
        (t nil)))

;;; --- context7_resolve --------------------------------------------------------

(nlk:define-contract resolve
  (:doc "Find the Context7 library ids for a library, package or product name, best match first, with each one's snippet count, popularity, trust score and indexed versions. Call it before context7_docs unless the operator gave you an id like /vercel/next.js.")
  ("library_name" :text :required t :doc "the library, package or product, e.g. next.js, tokio, supabase")
  ("query" :text :doc "what you want to do with it; Context7 ranks the matches for it"))

(defun library-line (library)
  "One match as a line: id, title, description, numbers and versions."
  (let* ((versions (remove-if (lambda (v) (or (not (stringp v)) (uiop:string-prefix-p "__" v)))
                              (items library "versions")))
         (stars (field library "stars"))
         (state (field library "state")))
    (format nil "~a - ~a~@[: ~a~] (~@[~d snippets~]~@[, ~d stars~]~@[, trust ~a~]~@[, benchmark ~a~]~@[, ~a~])~@[~%    versions: ~{~a~^, ~}~]~@[ and ~d more~]"
            (field library "id")
            (or (field library "title") "?")
            (let ((description (field library "description")))
              (and (stringp description) (nlk:clip (nlk:one-line description) 200)))
            (field library "totalSnippets")
            (and (integerp stars) (plusp stars) stars)
            (number-text (field library "trustScore"))
            (number-text (field library "benchmarkScore"))
            (and (stringp state) (not (string= state "finalized")) state)
            (and versions (subseq versions 0 (min 8 (length versions))))
            (and (> (length versions) 8) (- (length versions) 8)))))

(define-tool resolve (call)
  "context7_resolve: a name => the matching library ids."
  (let* ((name (required-text (resolve-library-name call) "library_name"))
         (query (if (blank-p (resolve-query call)) name (nlk:trimmed (resolve-query call))))
         (body (call-api "libs/search" "libraryName" name "query" query))
         (object (handler-case (nlk:decode-json body) (error () nil)))
         (libraries (remove-if-not (lambda (l) (stringp (field l "id"))) (items object "results")))
         (shown (subseq libraries 0 (min (setting :max-results) (length libraries)))))
    (if (null libraries)
        (format nil "Context7 indexes no library matching ~s; try another spelling or the package's repository name" name)
        (format nil "~d librar~:@p match ~s; pass an id to context7_docs:~%~{  ~a~^~%~}~@[~%  ...and ~d more~]"
                (length libraries) name (mapcar #'library-line shown)
                (and (> (length libraries) (length shown)) (- (length libraries) (length shown)))))))

;;; --- context7_docs -----------------------------------------------------------

(nlk:define-contract docs
  (:doc "Read a library's current documentation from Context7: the code snippets and passages of one library id that answer a question, with their sources. Pin a version when the project uses an older release.")
  ("library_id" :text :required t :doc "the id context7_resolve answered, like /vercel/next.js")
  ("query" :text :required t :doc "the question or task, e.g. 'set a cookie in middleware'; specific beats broad")
  ("version" :string :doc "a version tag context7_resolve listed for the library, e.g. v15.1.8; the current docs when left out"))

(define-tool docs (call)
  "context7_docs: one library's snippets for a question."
  (let* ((id (library-id (docs-library-id call)))
         (query (required-text (docs-query call) "query"))
         (version (version-text (docs-version call)))
         (text (nlk:trimmed (call-api "context" "libraryId" id "query" query "version" version "type" "txt"))))
    (if (zerop (length text))
        (format nil "Context7 has no snippets in ~a for ~s; ask another way, or check the id with context7_resolve" id query)
        (format nil "Context7 docs for ~a~@[ (version ~a)~] on ~s:~%~%~a" id version query (clipped text)))))
