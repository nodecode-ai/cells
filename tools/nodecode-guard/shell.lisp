;;;; shell.lisp --- what a shell command deletes: its words, its variables, its paths.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A pattern sees `rm -rf /home' and misses `rm -rf /cache /home', and it can
;;;; say nothing of `rm -rf $D/home' with D empty, which is the same command. So
;;;; a deletion is read as the shell would run it: cut into words, quotes taken
;;;; off, each variable the text itself assigns put in, `cd' followed, and every
;;;; path the command names judged. `bash -c' and `ssh HOST' are read into.
;;;;
;;;; A script file is not opened here. What a script deletes is the sandbox's to
;;;; hold (sandbox.lisp): it binds the process, whatever the text said.

(in-package #:nodecode-guard)

;;; --- the commands of a text -------------------------------------------------

(defparameter +backslash+ (code-char 92) "The shell's escape character.")
(defparameter +quote-chars+ (format nil "~c~c" (code-char 34) (code-char 39))
  "The characters that open and close a shell quotation.")
(defparameter +command-breaks+ ";|&"
  "An unquoted one of these starts the next command.")
(defun heredoc-word (text i)
  "The word that ends the here-document opened by the << at I in TEXT, or NIL
for <<<, a here-string."
  (cl-ppcre:register-groups-bind (nil word)
      ("\\A<<-?\\s*(['\"\\\\]?)([A-Za-z_][\\w.-]*)" text :start i)
    word))

(defun heredoc-end (text word start)
  "Where the here-document from START that WORD ends stops => (values BODY-END NEXT)."
  (loop with n = (length text)
        for at = start then (1+ stop)
        for stop = (if (< at n) (or (position #\Newline text :start at) n) n)
        when (or (>= at n) (string= word (string-trim '(#\Tab #\Return) (subseq text at stop))))
          do (return (values (min at n) stop))))

(defun heredoc-command (line body)
  "The command LINE's here-document BODY is, when LINE feeds it to a shell."
  ;; `cat > x.sh <<E' writes a text and runs none of it.
  (cl-ppcre:register-groups-bind (reader)
      ("(?:^|[\\s/])(ssh|bash|sh|zsh|dash)(?=\\s|$)" line)
    (format nil "~a '~a'" (if (string= reader "ssh") "ssh there" "sh -c")
            (cl-ppcre:regex-replace-all "'" body (list "'" (format nil "~c''" +backslash+))))))

(defun command-list (text)
  "TEXT's commands, trimmed: an unquoted ; & | or newline starts the next one, a
quoted one is part of the word it sits in, a comment is no command, and a
here-document is one only where a shell reads it."
  (let ((commands '()) (out '()) (i 0) (n (length text)) (quote nil) (word nil) (documents '()))
    (labels ((take (from to) (when (< from to) (push (subseq text from to) out)))
             (finish ()
               (let ((command (string-trim '(#\Space #\Tab #\Return)
                                           (apply #'concatenate 'string (reverse out)))))
                 (setf out '() word nil)
                 (unless (string= command "") (push command commands))
                 command)))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond ((and (char= c +backslash+) (not (eql quote (code-char 39))))
                        (take i (min n (+ i 2))) (setf word t) (incf i 2))
                       (quote (when (char= c quote) (setf quote nil)) (take i (1+ i)) (incf i))
                       ((position c +quote-chars+) (setf quote c word t) (take i (1+ i)) (incf i))
                       ((and (char= c #\#) (not word))
                        (setf i (or (position #\Newline text :start i) n)))
                       ((and (char= c #\<) (< (1+ i) n) (char= #\< (char text (1+ i))))
                        (let ((ends (heredoc-word text i))
                              (past (or (position #\< text :start i :test #'char/=) n)))
                          (when ends (push ends documents))
                          (take i past) (setf i past)))
                       ((char= c #\Newline)
                        (let ((line (subseq text (1+ (or (position #\Newline text :end i :from-end t) -1)) i)))
                          (finish) (incf i)
                          (dolist (ends (reverse (shiftf documents '())))
                            (multiple-value-bind (stop next) (heredoc-end text ends i)
                              (let ((command (heredoc-command line (subseq text i stop))))
                                (when command (push command commands)))
                              (setf i next)))))
                       ((find c +command-breaks+) (finish) (incf i))
                       (t (setf word (not (member c '(#\Space #\Tab #\Return)))) (take i (1+ i)) (incf i)))))
      (finish))
    (nreverse commands)))

(defun command-lines (text)
  "TEXT's commands (COMMAND-LIST), one per line."
  (format nil "~{~a~^~%~}" (command-list text)))

;;; --- paths ------------------------------------------------------------------

(defvar *home* nil "The home directory, no trailing slash; NIL reads the user's own.")

(defun home-directory ()
  "The user's home directory, its links resolved, without a trailing slash."
  (or *home*
      (let ((home (user-homedir-pathname)))
        (string-right-trim "/" (uiop:native-namestring (or (ignore-errors (truename home)) home))))))

(defun nodecode-directory ()
  "Nodecode's own home, without a trailing slash."
  (string-right-trim "/" (uiop:native-namestring (nlk:home))))

(defun components (path)
  "PATH's names, `.' and empty ones dropped and `..' taken back."
  (let ((names '()))
    (dolist (name (uiop:split-string path :separator "/") (nreverse names))
      (cond ((or (string= name "") (string= name ".")))
            ((string= name "..") (pop names))
            (t (push name names))))))

(defun absolute-path (path directory &optional (home (home-directory)))
  "PATH as an absolute one with no `.' or `..' left: ~ is HOME, a relative PATH
is under DIRECTORY, and NIL when there is no DIRECTORY to say."
  (let ((whole (cond ((string= path "") nil)
                     ((string= path "~") home)
                     ((uiop:string-prefix-p "~/" path) (concatenate 'string home (subseq path 1)))
                     ((char= #\/ (char path 0)) path)
                     (directory (format nil "~a/~a" directory path)))))
    (and whole (format nil "/~{~a~^/~}" (components whole)))))

(defun within-p (path folder)
  "Whether PATH is FOLDER or under it."
  (or (string= path folder)
      (string= folder "/")
      (uiop:string-prefix-p (format nil "~a/" folder) path)))

(defun under-home (path)
  "PATH's names below the home it is in -- this user's, or any /home/NAME --
as (values NAMES T), or NIL."
  (let ((home (home-directory)))
    (if (within-p path home)
        (values (components (subseq path (length home))) t)
        (let ((names (components path)))
          (cond ((and (equal "home" (first names)) (rest names)) (values (cddr names) t))
                ((equal "root" (first names)) (values (rest names) t))
                (t nil))))))

;;; --- one command's words ----------------------------------------------------
;;; A word is a list of pieces: a string, (:var NAME DEFAULT) for a variable the
;;; text names, (:some) for what is never empty, (:maybe) for what may be.

(defparameter +answers-something+
  '("mktemp" "pwd" "date" "whoami" "id" "hostname" "uuidgen" "nproc")
  "Commands whose $(...) is never empty in practice.")

(defun name-char-p (c) (and c (or (alphanumericp c) (char= c #\_))))

(defun closing (text start open close)
  "The index past the CLOSE that ends the group opened before START, or the end."
  (loop with depth = 1
        for i from start below (length text)
        do (let ((c (char text i)))
             (cond ((char= c open) (incf depth))
                   ((char= c close) (when (zerop (decf depth)) (return (1+ i))))))
        finally (return (length text))))

(defun read-expansion (text i)
  "What the $ at I in TEXT stands for => (values PIECE NEXT-INDEX)."
  (let* ((n (length text)) (c (and (< (1+ i) n) (char text (1+ i)))))
    (cond ((null c) (values "$" (1+ i)))
          ((char= c #\{)
           (let* ((end (closing text (+ i 2) #\{ #\}))
                  (body (string-right-trim "}" (subseq text (+ i 2) end)))
                  (cut (or (position-if-not #'name-char-p body) (length body)))
                  (rest (string-left-trim ":" (subseq body cut))))
             (values (cond ((zerop cut) '(:maybe))
                           ((uiop:string-prefix-p "?" rest) '(:some))
                           ((and (plusp (length rest)) (find (char rest 0) "-="))
                            (list :var (subseq body 0 cut) (subseq rest 1)))
                           (t (list :var (subseq body 0 cut) nil)))
                     end)))
          ((char= c #\()
           (let* ((end (closing text (+ i 2) #\( #\)))
                  (body (string-left-trim " (" (subseq text (+ i 2) end)))
                  (word (subseq body 0 (or (position-if-not #'name-char-p body) (length body)))))
             (values (if (member word +answers-something+ :test #'string=) '(:some) '(:maybe)) end)))
          ((find c "$#?!") (values '(:some) (+ i 2)))
          ((or (digit-char-p c) (find c "@*")) (values '(:maybe) (+ i 2)))
          ((name-char-p c)
           (let ((end (or (position-if-not #'name-char-p text :start (1+ i)) n)))
             (values (list :var (subseq text (1+ i) end) nil) end)))
          (t (values "$" (1+ i))))))

(defun join-pieces (pieces)
  "PIECES, newest first, in order, with neighbouring text made one string."
  (let ((joined '()))
    (dolist (piece (reverse pieces) (nreverse joined))
      (if (and (stringp piece) (stringp (first joined)))
          (setf (first joined) (concatenate 'string (first joined) piece))
          (push piece joined)))))

(defun command-words (text)
  "One command's words, each a list of pieces: quotes and backslashes taken off,
a comment, a redirection and its target left out."
  (let ((i 0) (n (length text)) (words '()) (pieces '()) (open nil) (skip nil) (double nil))
    (labels ((add (piece) (setf open t) (push piece pieces))
             (flush ()
               (when open
                 (if skip (setf skip nil) (push (join-pieces pieces) words)))
               (setf pieces '() open nil))
             (expand () (multiple-value-bind (piece next) (read-expansion text i)
                          (add piece) (setf i next)))
             (backquoted () (add '(:maybe))
               (setf i (1+ (or (position #\` text :start (1+ i)) (1- n))))))
      (loop while (< i n)
            do (let ((c (char text i)))
                 (cond
                   (double
                    (cond ((char= c #\") (setf double nil) (incf i))
                          ((and (char= c +backslash+) (< (1+ i) n))
                           (add (string (char text (1+ i)))) (incf i 2))
                          ((char= c #\$) (expand))
                          ((char= c #\`) (backquoted))
                          (t (add (string c)) (incf i))))
                   ((char= c #\") (setf double t open t) (incf i))
                   ((char= c #\')
                    (let ((end (or (position #\' text :start (1+ i)) n)))
                      (add (subseq text (1+ i) end)) (setf i (1+ end))))
                   ((char= c +backslash+)
                    (when (and (< (1+ i) n) (char/= #\Newline (char text (1+ i))))
                      (add (string (char text (1+ i)))))
                    (incf i 2))
                   ((char= c #\$) (expand))
                   ((char= c #\`) (backquoted))
                   ((and (char= c #\#) (not open)) (setf i n))
                   ((find c "<>")
                    ;; 2> is no word of the command's, and neither is the file
                    (if (and pieces (every (lambda (piece) (and (stringp piece) (every #'digit-char-p piece)))
                                           pieces))
                        (setf pieces '() open nil)
                        (flush))
                    (setf i (or (position-if-not (lambda (c) (find c "<>&-")) text :start i) n)
                          skip t))
                   ((or (find c "()") (member c '(#\Space #\Tab #\Newline #\Return))) (flush) (incf i))
                   (t (add (string c)) (incf i)))))
      (flush))
    (nreverse words)))

;;; --- variables --------------------------------------------------------------
;;; A scope is an alist of names, newest first; +REMOTE+, which no variable can
;;; be named, marks one whose commands run on another machine.

(defparameter +remote+ "@remote")

(defun remote-p (scope) (and (assoc +remote+ scope :test #'string=) t))

(defun variable-value (name scope)
  "NAME's value in SCOPE, an alist: a string, :SOME (never empty) or :MAYBE."
  (let ((bound (assoc name scope :test #'string=)))
    (cond (bound (cdr bound))
          ((remote-p scope) :maybe)
          (t (let ((value (uiop:getenv name)))
               (if (and value (plusp (length value))) value :maybe))))))

(defun word-text (word scope)
  "WORD as the shell would pass it, what may be empty left out => (values TEXT
OPENS-MAYBE-P): the second true when the word begins with what may be empty."
  (let ((parts '()) (opens nil))
    (loop for piece in word for first = t then nil
          do (let ((value (cond ((stringp piece) piece)
                                ((eq :var (first piece))
                                 (let ((value (variable-value (second piece) scope)))
                                   (if (and (eq value :maybe) (third piece))
                                       (if (string= "" (third piece)) :maybe (third piece))
                                       value)))
                                (t (first piece)))))
               (push (case value (:some "x") (:maybe (when first (setf opens t)) "") (t value)) parts)))
    (values (format nil "~{~a~}" (nreverse parts)) opens)))

(defun assignment (word)
  "The (NAME . PIECES) WORD assigns, or NIL."
  (let* ((text (first word)) (cut (and (stringp text) (position #\= text))))
    (when (and cut (plusp cut) (every #'name-char-p (subseq text 0 cut))
               (not (digit-char-p (char text 0))))
      (cons (subseq text 0 cut) (remove "" (cons (subseq text (1+ cut)) (rest word)) :test #'equal)))))

(defun assigned-value (pieces scope)
  "What assigning PIECES leaves in a variable: its text, :SOME or :MAYBE."
  (cond ((null pieces) :maybe)
        ((some (lambda (piece)
                 (and (consp piece)
                      (keywordp (if (eq :var (first piece)) (variable-value (second piece) scope) (first piece)))))
               pieces)
         (if (every (lambda (piece)
                      (and (consp piece)
                           (eq :maybe (if (eq :var (first piece))
                                          (variable-value (second piece) scope)
                                          (first piece)))))
                    pieces)
             :maybe
             :some))
        (t (word-text pieces scope))))

;;; --- walking them -----------------------------------------------------------

(defparameter +shell-keywords+ '("then" "do" "else" "elif" "if" "while" "until" "!" "{" "time"))
(defparameter +wrappers+
  '("sudo" "doas" "env" "nohup" "exec" "command" "builtin" "nice" "ionice" "setsid" "stdbuf" "timeout"))
(defparameter +declarers+ '("export" "local" "declare" "readonly" "typeset"))
(defparameter +shells+ '("bash" "sh" "zsh" "dash"))

(defun command-only (words)
  "WORDS from the command's own name on: keywords, wrappers and their options,
and the assignments in front of it stepped over."
  (loop
    (let ((text (and words (stringp (first (first words))) (null (rest (first words)))
                     (first (first words)))))
      (cond ((null words) (return nil))
            ((assignment (first words)) (pop words))
            ((member text +shell-keywords+ :test #'equal) (pop words))
            ((member text +wrappers+ :test #'equal)
             (pop words)
             ;; their options, and the number an option or `timeout' takes
             (loop for next = (first (first words))
                   while (and (stringp next) (plusp (length next))
                              (or (char= #\- (char next 0)) (digit-char-p (char next 0))))
                   do (pop words)))
            (t (return words))))))

(defun ssh-command (texts)
  "The command TEXTS, ssh's words, run on the other machine, or NIL."
  (loop while (and texts (uiop:string-prefix-p "-" (first texts)))
        do (let ((option (pop texts)))
             (when (and (= 2 (length option)) (find (char option 1) "bcDEeFIiJLlmOopQRSWw")) (pop texts))))
  (when (rest texts) (format nil "~{~a~^ ~}" (rest texts))))

(defun walk-commands (text visit &key directory scope (depth 0))
  "Call VISIT with each command TEXT runs, in order: its name, its other words
as (TEXT . OPENS-MAYBE-P), the directory it runs in or NIL, and whether it runs
on another machine."
  (dolist (line (command-list text))
    (let* ((all (command-words line)) (words (command-only all))
           (name (and words (word-text (first words) scope)))
           (base (and name (subseq name (let ((cut (position #\/ name :from-end t))) (if cut (1+ cut) 0)))))
           (operands (loop for word in (rest words)
                           collect (multiple-value-call #'cons (word-text word scope))))
           (texts (mapcar #'car operands)))
      (flet ((bind (name value) (push (cons name value) scope))
             (into (text &key remote)
               (when (and text (< depth 4))
                 (walk-commands text visit
                                :directory (if remote "/home/~" directory)
                                :scope (if remote (list (cons +remote+ t) (cons "HOME" "/home/~")) scope)
                                :depth (1+ depth)))))
        (cond ((null name)
               (dolist (word all)
                 (let ((it (assignment word)))
                   (when it (bind (car it) (assigned-value (cdr it) scope))))))
              ((member base +declarers+ :test #'string=)
               (dolist (word (rest words))
                 (let ((it (assignment word)))
                   (when it (bind (car it) (assigned-value (cdr it) scope))))))
              ;; a loop's body runs only with a value in its variable
              ((string= base "for") (when texts (bind (first texts) :some)))
              ((string= base "read")
               (dolist (text texts) (unless (uiop:string-prefix-p "-" text) (bind text :maybe))))
              ((member base '("cd" "pushd") :test #'string=)
               (let ((to (find-if-not (lambda (operand) (uiop:string-prefix-p "-" (car operand))) operands)))
                 (setf directory (cond ((null to) (scope-home scope))
                                       ((cdr to) nil)
                                       (t (absolute-path (car to) directory (scope-home scope)))))
                 (funcall visit base operands directory (remote-p scope))))
              (t
               (funcall visit base operands directory (remote-p scope))
               (cond ((member base +shells+ :test #'string=)
                      (let ((at (position-if (lambda (text) (and (uiop:string-prefix-p "-" text)
                                                                 (not (uiop:string-prefix-p "--" text))
                                                                 (find #\c text)))
                                             texts)))
                        (into (and at (nth (1+ at) texts)))))
                     ((string= base "eval") (into (format nil "~{~a~^ ~}" texts)))
                     ((string= base "ssh") (into (ssh-command texts) :remote t)))))))))

(defun scope-home (scope)
  "The home directory `~' means in SCOPE: another machine's has no name here."
  (if (remote-p scope) "/home/~" (home-directory)))

;;; --- which paths a deletion must not name -----------------------------------

(defparameter +top-folders+
  '("home" "root" "usr" "etc" "var" "opt" "srv" "boot" "data" "tmp" "lib" "lib64" "bin" "sbin"))

(defun critical-path-p (path)
  "Whether PATH is the root, a top-level folder, a home directory, or a folder
this user's home is in."
  (let ((names (components path)))
    (or (null names)
        (and (null (rest names)) (member (first names) +top-folders+ :test #'string=) t)
        (within-p (home-directory) path)
        (multiple-value-bind (below home) (under-home path) (and home (null below))))))

(defun without-glob (path)
  "PATH, or the folder a trailing /* empties."
  (if (uiop:string-suffix-p path "/*") (concatenate 'string (subseq path 0 (- (length path) 2)) "/") path))

(defun deletion-rule (operand directory home &key search)
  "The rule deleting OPERAND, a (TEXT . OPENS-MAYBE-P) run in DIRECTORY, breaks,
as (ID REASON), or NIL. SEARCH reads it as `find' does, where a filter follows."
  (destructuring-bind (text . opens) operand
    (let ((path (absolute-path (without-glob text) directory home)))
      (cond ((and opens (uiop:string-prefix-p "/" text))
             '("rm-empty-variable"
               "a path that begins with a variable: empty, it deletes from the root; write ${NAME:?}"))
            ((null path) nil)
            ((if search (or (within-p (home-directory) path) (string= path "/") (string= path home))
                 (critical-path-p path))
             '("rm-critical"
               "deletion of a critical path (the root, a top-level folder, home, or a parent directory)"))
            ((or (protected-path-p path) (cell-folder-p path))
             '("rm-protected"
               "deletion in a protected folder (settings, keys, another program's own data)"))))))

(defun deletion-refusal (text &optional directory)
  "What in the shell command TEXT, run in DIRECTORY, deletes what it must not,
as a refusal's words, or NIL."
  (walk-commands
   text
   (lambda (name operands directory remote)
     (flet ((judge (operands &rest keys)
              (dolist (operand operands)
                (let ((rule (apply #'deletion-rule operand directory (if remote "/home/~" (home-directory)) keys)))
                  (when rule
                    (return-from deletion-refusal
                      (format nil "rule ~a (~a) matched ~s" (first rule) (second rule)
                              (format nil "~a ~a" name (car operand)))))))))
       (cond ((member name '("rm" "rmdir" "unlink" "shred") :test #'string=)
              (judge (remove-if (lambda (operand) (uiop:string-prefix-p "-" (car operand))) operands)))
             ((and (string= name "find")
                   (loop for (word next) on (mapcar #'car operands)
                         thereis (or (string= word "-delete")
                                     (and (member word '("-exec" "-execdir") :test #'string=)
                                          (member next '("rm" "/bin/rm" "/usr/bin/rm") :test #'equal)))))
              (judge (loop for operand in operands
                           until (and (plusp (length (car operand))) (find (char (car operand) 0) "-!"))
                           collect operand)
                     :search t)))))
   :directory directory)
  nil)
