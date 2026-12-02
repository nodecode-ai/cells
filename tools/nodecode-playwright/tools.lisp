;;;; tools.lisp --- the playwright tools: open, snapshot, extract, screenshot, pdf, eval.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Each call is one fresh browser: nothing carries from one call to the
;;;; next, no cookie, no login, no storage. A screenshot or PDF goes to the
;;;; absolute path the call names, or to a new file under the system's temp
;;;; folder. Running the model's own JavaScript in a page (playwright_eval)
;;;; is refused unless the operator turned allow_eval on.

(in-package #:nodecode-playwright)

(defparameter +wait-until+ '("load" "domcontentloaded" "networkidle" "commit")
  "When a page counts as opened, Playwright's waitUntil values.")

(defun text-or-nil (value)
  "VALUE trimmed, or NIL when it is blank."
  (and (not (blank-p value)) (nlk:trimmed value)))

(defun wait-fields (wait-until wait-for)
  "The job fields for WAIT-UNTIL and WAIT-FOR."
  (list "wait_until" (or (text-or-nil wait-until) "load")
        "wait_for" (text-or-nil wait-for)))

(defun heading (answer)
  "The line every answer starts with: status, the URL the page ended on, its title."
  (let ((status (gethash "status" answer))
        (title (gethash "title" answer)))
    (format nil "~:[~;~:*~a ~]~a~@[ - ~a~]"
            (and (integerp status) status)
            (gethash "url" answer "")
            (and (stringp title) (plusp (length title)) title))))

(defun clipped-note (answer)
  "A line saying the answer's text was clipped, or NIL."
  (let ((total (gethash "clipped" answer)))
    (and (integerp total)
         (format nil "[clipped at ~d of ~d characters]" (setting :max-chars) total))))

(defun output-path (given action extensions)
  "Where a screenshot or PDF goes: GIVEN, when it is an absolute path ending
in one of EXTENSIONS in a folder that exists, else a new file under the
system's temp folder when GIVEN is blank."
  (if (blank-p given)
      (let ((folder (merge-pathnames "nodecode-playwright/" (uiop:temporary-directory))))
        (ensure-directories-exist folder)
        (namestring (merge-pathnames (format nil "~a-~d-~4,'0d.~a" action (get-universal-time) (random 10000) (first extensions))
                                     folder)))
      (let* ((path (nlk:trimmed given))
             (pathname (uiop:parse-native-namestring path)))
        (unless (uiop:absolute-pathname-p pathname)
          (fail "path must be absolute, e.g. /tmp/page.~a; it read ~s" (first extensions) path))
        (unless (some (lambda (extension) (uiop:string-suffix-p (string-downcase path) (format nil ".~a" extension)))
                      extensions)
          (fail "path must end in ~{.~a~^ or ~}; it read ~s" extensions path))
        (unless (uiop:directory-exists-p (uiop:pathname-directory-pathname pathname))
          (fail "the folder ~a does not exist" (namestring (uiop:pathname-directory-pathname pathname))))
        (when (uiop:directory-exists-p (uiop:ensure-directory-pathname pathname))
          (fail "~a is a folder; name a file in it" path))
        path)))

;;; --- open -----------------------------------------------------------------------

(nlk:define-contract open-page
  (:doc "Open a web page in a fresh headless browser and say whether it loads: the HTTP status, the URL it ended on after redirects, its title, how long it took, and the errors its scripts logged.")
  ("url" :text :required t :doc "the http(s) URL to open")
  ("wait_until" :string :options +wait-until+ :default "load" :doc "when the page counts as opened: load (default), domcontentloaded, networkidle (no requests for 500 ms) or commit")
  ("wait_for" :string :doc "a CSS selector to wait for before answering, for a page that renders late"))

(defun open-page (call)
  "playwright_open: a URL => whether and how it loads."
  (let* ((answer (apply #'drive "open" "url" (checked-url (open-page-url call))
                        (wait-fields (open-page-wait-until call) (open-page-wait-for call))))
         (errors (coerce (gethash "console_errors" answer #()) 'list)))
    (format nil "~a~%loaded in ~d ms (~a, Playwright ~a)~%~:[no script errors~;~:*~d script error~:p:~{~%- ~a~}~]"
            (heading answer) (gethash "ms" answer 0) (setting :browser) (gethash "playwright" answer "")
            (and errors (length errors)) errors)))

;;; --- snapshot -------------------------------------------------------------------

(nlk:define-contract snapshot
  (:doc "Read a page's structure the way a screen reader does: its headings, links, buttons, form fields and text as an indented accessibility tree. The best way to understand a page before extracting from it.")
  ("url" :text :required t :doc "the http(s) URL to read")
  ("selector" :string :doc "a CSS selector for the part of the page to read; the whole body by default")
  ("wait_until" :string :options +wait-until+ :default "load" :doc "when the page counts as opened")
  ("wait_for" :string :doc "a CSS selector to wait for first, for a page that renders late"))

(defun snapshot (call)
  "playwright_snapshot: a URL => its accessibility tree."
  (let ((answer (apply #'drive "snapshot" "url" (checked-url (snapshot-url call))
                       "selector" (text-or-nil (snapshot-selector call))
                       (wait-fields (snapshot-wait-until call) (snapshot-wait-for call)))))
    (format nil "~a~%~a~%~a~@[~%~a~]"
            (heading answer)
            (if (equal "aria" (gethash "format" answer))
                "accessibility tree:"
                "text (this Playwright has no accessibility snapshot; 1.49 or later has):")
            (gethash "text" answer "")
            (clipped-note answer))))

;;; --- extract --------------------------------------------------------------------

(nlk:define-contract extract
  (:doc "Pull the text, an attribute, or the links out of the elements a CSS selector matches on a rendered page (JavaScript run), one item per element.")
  ("url" :text :required t :doc "the http(s) URL to read")
  ("selector" :string :default "body" :doc "a CSS selector, e.g. article h2, table tr, .price")
  ("attribute" :string :doc "answer this attribute of each match (href, src, content, data-id) instead of its text")
  ("links" :boolean :doc "answer the links (text and absolute URL) inside each match instead of its text")
  ("max_matches" :integer :default 50 :doc "how many matching elements to read, 1 to 500")
  ("wait_until" :string :options +wait-until+ :default "load" :doc "when the page counts as opened")
  ("wait_for" :string :doc "a CSS selector to wait for first, for a page that renders late"))

(defun item-line (index item links)
  "One extracted ITEM as its numbered line."
  (cond (links (format nil "[~d] ~a -> ~a" index
                       (let ((text (gethash "text" item ""))) (if (equal text "") "(no text)" text))
                       (gethash "href" item "")))
        ((stringp item) (format nil "[~d] ~a" index item))
        (t (format nil "[~d] (none)" index))))

(defun extract (call)
  "playwright_extract: a URL and a selector => what the matches hold."
  (let* ((selector (or (text-or-nil (extract-selector call)) "body"))
         (links (extract-links call))
         (attribute (and (not links) (text-or-nil (extract-attribute call))))
         (answer (apply #'drive "extract" "url" (checked-url (extract-url call))
                        "selector" selector "attribute" attribute "links" (and links t)
                        "max_matches" (max 1 (min 500 (or (extract-max-matches call) 50)))
                        (wait-fields (extract-wait-until call) (extract-wait-for call))))
         (items (coerce (gethash "items" answer #()) 'list))
         (total (gethash "total" answer 0))
         (dropped (gethash "dropped" answer 0)))
    (format nil "~a~%~d element~:p matched ~a~:[~*~;; ~a~]~:[~*~;, ~d more items left out past max_chars~]~:[~;:~]~{~%~a~}"
            (heading answer) total selector
            (or links attribute) (cond (links "their links") (attribute (format nil "their ~a" attribute)))
            (and (integerp dropped) (plusp dropped)) dropped
            items
            (loop for item in items for index from 1 collect (item-line index item links)))))

;;; --- screenshot and pdf ---------------------------------------------------------

(nlk:define-contract screenshot
  (:doc "Screenshot a web page, or one element of it, to a PNG or JPEG file, and say where it went.")
  ("url" :text :required t :doc "the http(s) URL to shoot")
  ("path" :string :doc "the absolute .png, .jpg or .jpeg path to write; a new file in the temp folder when left out")
  ("full_page" :boolean :doc "the whole scrollable page instead of the first screen")
  ("selector" :string :doc "a CSS selector: shoot only the first element it matches")
  ("wait_until" :string :options +wait-until+ :default "load" :doc "when the page counts as opened")
  ("wait_for" :string :doc "a CSS selector to wait for first, for a page that renders late"))

(defun screenshot (call)
  "playwright_screenshot: a URL => a picture of it, on disk."
  (let* ((url (checked-url (screenshot-url call)))
         (path (output-path (screenshot-path call) "screenshot" '("png" "jpg" "jpeg")))
         (answer (apply #'drive "screenshot" "url" url "path" path
                        "full_page" (and (screenshot-full-page call) t)
                        "selector" (text-or-nil (screenshot-selector call))
                        (wait-fields (screenshot-wait-until call) (screenshot-wait-for call)))))
    (format nil "wrote ~a (~:d bytes)~%~a" (gethash "path" answer path) (gethash "bytes" answer 0) (heading answer))))

(nlk:define-contract pdf
  (:doc "Print a web page to a PDF file the way the browser's print dialog would, and say where it went. Needs the chromium browser.")
  ("url" :text :required t :doc "the http(s) URL to print")
  ("path" :string :doc "the absolute .pdf path to write; a new file in the temp folder when left out")
  ("paper" :string :options '("A4" "Letter" "Legal" "A3" "Tabloid") :default "A4" :doc "the paper size")
  ("landscape" :boolean :doc "print landscape instead of portrait")
  ("wait_until" :string :options +wait-until+ :default "load" :doc "when the page counts as opened")
  ("wait_for" :string :doc "a CSS selector to wait for first, for a page that renders late"))

(defun pdf (call)
  "playwright_pdf: a URL => it printed, on disk."
  (unless (equal "chromium" (setting :browser))
    (fail "only chromium prints to PDF, and the playwright section's browser is ~a" (setting :browser)))
  (let* ((url (checked-url (pdf-url call)))
         (path (output-path (pdf-path call) "page" '("pdf")))
         (answer (apply #'drive "pdf" "url" url "path" path
                        "format" (or (text-or-nil (pdf-paper call)) "A4")
                        "landscape" (and (pdf-landscape call) t)
                        (wait-fields (pdf-wait-until call) (pdf-wait-for call)))))
    (format nil "wrote ~a (~:d bytes)~%~a" (gethash "path" answer path) (gethash "bytes" answer 0) (heading answer))))

;;; --- eval -----------------------------------------------------------------------

(nlk:define-contract evaluate
  (:doc "Run a JavaScript expression in a web page after it loads and answer its value as JSON, e.g. document.querySelectorAll('a').length or () => [...document.images].map(i => i.src). Off unless the operator set allow_eval.")
  ("url" :text :required t :doc "the http(s) URL to open")
  ("script" :text :required t :doc "a JavaScript expression, or a function with no arguments that Playwright calls; its value must be JSON")
  ("wait_until" :string :options +wait-until+ :default "load" :doc "when the page counts as opened")
  ("wait_for" :string :doc "a CSS selector to wait for first, for a page that renders late"))

(defun evaluate (call)
  "playwright_eval: a URL and a script => the script's value in the page."
  (unless (setting :allow-eval)
    (fail "playwright_eval is off: the operator turns it on with allow_eval in the playwright section. playwright_extract and playwright_snapshot read a page without running code"))
  (let ((script (text-or-nil (evaluate-script call))))
    (unless script (fail "script is empty"))
    (let ((answer (apply #'drive "eval" "url" (checked-url (evaluate-url call)) "script" script
                         (wait-fields (evaluate-wait-until call) (evaluate-wait-for call)))))
      (format nil "~a~%=> ~a~@[~%~a~]" (heading answer) (gethash "text" answer "") (clipped-note answer)))))
