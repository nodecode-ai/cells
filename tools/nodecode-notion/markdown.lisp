;;;; markdown.lisp --- text the model writes, as Notion blocks.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A small, line-based reading of markdown: # to ### headings, - and *
;;;; bullets, 1. numbers, - [ ] and - [x] to-dos, > quotes, ``` code fences
;;;; with a language, --- dividers, and paragraphs (consecutive lines joined).
;;;; Inline marks are kept as written: no bold, italics or links are parsed.
;;;; Rich text is cut into runs of at most 2000 characters, Notion's limit.

(in-package #:nodecode-notion)

(defparameter +run-limit+ 2000
  "Notion's ceiling on one rich text run's content, in characters.")

(defparameter +languages+
  '("abap" "agda" "arduino" "ascii art" "assembly" "bash" "basic" "bnf" "c" "c#" "c++"
    "clojure" "coffeescript" "coq" "css" "dart" "dhall" "diff" "docker" "ebnf" "elixir"
    "elm" "erlang" "f#" "flow" "fortran" "gherkin" "glsl" "go" "graphql" "groovy" "haskell"
    "hcl" "html" "idris" "java" "javascript" "json" "julia" "kotlin" "latex" "less" "lisp"
    "livescript" "llvm ir" "lua" "makefile" "markdown" "markup" "matlab" "mathematica"
    "mermaid" "nix" "notion formula" "objective-c" "ocaml" "pascal" "perl" "php" "plain text"
    "powershell" "prolog" "protobuf" "purescript" "python" "r" "racket" "reason" "ruby"
    "rust" "sass" "scala" "scheme" "scss" "shell" "smalltalk" "solidity" "sql" "swift" "toml"
    "typescript" "vb.net" "verilog" "vhdl" "visual basic" "webassembly" "xml" "yaml")
  "The code languages Notion accepts; any other is refused by its API.")

(defparameter +language-aliases+
  '(("js" . "javascript") ("jsx" . "javascript") ("ts" . "typescript") ("tsx" . "typescript")
    ("py" . "python") ("sh" . "shell") ("zsh" . "shell") ("console" . "shell") ("rb" . "ruby")
    ("rs" . "rust") ("yml" . "yaml") ("md" . "markdown") ("cpp" . "c++") ("cs" . "c#")
    ("csharp" . "c#") ("golang" . "go") ("dockerfile" . "docker") ("tex" . "latex")
    ("cl" . "lisp") ("common-lisp" . "lisp") ("elisp" . "lisp") ("text" . "plain text")
    ("txt" . "plain text") ("ps1" . "powershell") ("proto" . "protobuf") ("kt" . "kotlin"))
  "Fence names models write, mapped to Notion's language names.")

(defun code-language (fence)
  "FENCE, the word after ```, as a language Notion accepts; plain text when
it is none Notion knows."
  (let ((word (string-downcase (nlk:trimmed (or fence "")))))
    (or (find word +languages+ :test #'string=)
        (cdr (assoc word +language-aliases+ :test #'string=))
        "plain text")))

(defun rich (text)
  "TEXT as a rich text array, cut into runs Notion accepts."
  (coerce (loop for start from 0 below (max 1 (length text)) by +run-limit+
                collect (nlk:json-object "type" "text"
                                         "text" (nlk:json-object "content" (subseq text start (min (length text) (+ start +run-limit+))))))
          'vector))

(defun block-of (type text &rest extra)
  "A block of TYPE holding TEXT, with EXTRA (name value ...) beside its rich text."
  (let ((value (apply #'nlk:make-json-object "rich_text" (rich text) extra)))
    (nlk:make-json-object "object" "block" "type" type type value)))

(defun prefixed (line prefix)
  "LINE without PREFIX when it starts with it, else NIL."
  (and (uiop:string-prefix-p prefix line) (subseq line (length prefix))))

(defun numbered (line)
  "LINE without its N. prefix when it is a numbered item, else NIL."
  (let ((dot (position #\. line)))
    (and dot (plusp dot) (every #'digit-char-p (subseq line 0 dot))
         (< (1+ dot) (length line)) (char= #\Space (char line (1+ dot)))
         (subseq line (+ 2 dot)))))

(defun markdown-blocks (text)
  "TEXT, markdown-like, as a list of Notion block objects."
  (let ((lines (uiop:split-string (remove #\Return (or text "")) :separator '(#\Newline)))
        (blocks '())
        (paragraph '()))
    (flet ((flush ()
             (when paragraph
               (push (block-of "paragraph" (format nil "~{~a~^~%~}" (reverse paragraph))) blocks)
               (setf paragraph '()))))
      (loop while lines
            do (let* ((raw (pop lines))
                      (line (string-right-trim '(#\Space #\Tab) raw))
                      (bare (string-left-trim '(#\Space #\Tab) line)))
                 (cond ((zerop (length bare)) (flush))
                       ((uiop:string-prefix-p "```" bare)
                        (flush)
                        (let ((language (nlk:trimmed (subseq bare 3)))
                              (code '()))
                          (loop while (and lines (not (uiop:string-prefix-p "```" (string-left-trim '(#\Space #\Tab) (first lines)))))
                                do (push (pop lines) code))
                          (pop lines)
                          (push (block-of "code" (format nil "~{~a~^~%~}" (reverse code))
                                          "language" (code-language language))
                                blocks)))
                       ((member bare '("---" "***" "___") :test #'string=)
                        (flush)
                        (push (nlk:json-object "object" "block" "type" "divider" "divider" (nlk:json-object)) blocks))
                       ((prefixed bare "### ") (flush) (push (block-of "heading_3" (prefixed bare "### ")) blocks))
                       ((prefixed bare "## ") (flush) (push (block-of "heading_2" (prefixed bare "## ")) blocks))
                       ((prefixed bare "# ") (flush) (push (block-of "heading_1" (prefixed bare "# ")) blocks))
                       ((or (prefixed bare "- [ ] ") (prefixed bare "* [ ] "))
                        (flush) (push (block-of "to_do" (subseq bare 6) "checked" :false) blocks))
                       ((or (prefixed bare "- [x] ") (prefixed bare "- [X] ") (prefixed bare "* [x] "))
                        (flush) (push (block-of "to_do" (subseq bare 6) "checked" t) blocks))
                       ((or (prefixed bare "- ") (prefixed bare "* "))
                        (flush) (push (block-of "bulleted_list_item" (subseq bare 2)) blocks))
                       ((numbered bare) (flush) (push (block-of "numbered_list_item" (numbered bare)) blocks))
                       ((prefixed bare "> ") (flush) (push (block-of "quote" (prefixed bare "> ")) blocks))
                       (t (push line paragraph)))))
      (flush))
    (nreverse blocks)))
