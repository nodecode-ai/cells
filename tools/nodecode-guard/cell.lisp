;;;; cell.lisp --- the guard's rules, the :tool hook, and the cell.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A pre-tool-call guard, and the catalogue example of the generic hook
;;;; seam: the engine is the core waist's textrules, the interception is one
;;;; NLE:HOOK on the :TOOL point, and the durable denial record is the
;;;; ordinary TURN.TOOL_RESULT fact the refusal string journals as, recorded
;;;; failed through NLE:FAILURE. A refused config signals
;;;; NLK:CONFIG-REFUSAL, which the gateway's START-CELLS turns into one loud
;;;; warning with the gateway booting regardless.
;;;;
;;;; NOT a security boundary: a rule reads what a call says, and eval has full
;;;; host authority -- this is a speed bump. What a command then does is held by
;;;; the sandbox, when `sandbox' is on (sandbox.lisp); which paths a deletion
;;;; names is read in shell.lisp and judged in deletion.lisp.
;;;;
;;;; WHAT THE RULES READ. This is a MONO-TOOL organism: EVAL's
;;;; form carries file-edit payloads, comments and test strings beside the
;;;; commands it runs. A call is READ, not grepped: the spawn calls
;;;; ((sh ...), run-program, launch-program, run-shell-command)
;;;; are found in the form, each one's command is taken from its literal
;;;; arguments (a string, a ($ "name") the strings object resolves, or a
;;;; (list ...) of strings, or a symbol the call binds once to one of those),
;;;; and only that text meets the shell rules. A command the form cannot show
;;;; -- built by a function, or the spawner passed as one -- is made of the
;;;; form's strings, so each string is read as a command on its own: two
;;;; strings side by side are never one command.
;;;; Without this, a comment naming a rule, a file name, or a test string
;;;; would be refused as if it were the command.
;;;;
;;;; A shell command is cut into the commands it runs (an unquoted ; & | or
;;;; newline separates them) and each command starts a line, so a rule reads a
;;;; command's own words and never its arguments': `rg -n sudo src' passes,
;;;; `cd x && sudo ls' does not.
;;;;
;;;; Config, a sibling top-level key next to `channels':
;;;;   "cells": ["nodecode-guard"],
;;;; ASK. With `ask' on, a matched call is not refused outright: the person
;;;; at a surface that answers questions (the web page, the desktop app) is
;;;; asked Allow once or Deny, and the call runs only on Allow once. Nobody
;;;; there to ask (a channel lane, a TUI alone), Deny, or no answer within
;;;; `ask_seconds' is the refusal as before, saying which it was. The turn
;;;; waits on the question like on any tool call, and Esc ends both.
;;;;
;;;;   "guard": {"enabled": true,
;;;;             "deny":  [{"id": "...", "pattern": "...", "reason": "...",
;;;;                        "gated": false}],
;;;;             "allow": ["..."]}
;;;; `gated' means the rule reads the commands the call runs (the built-in
;;;; family's reading); an ungated rule reads the whole call. `allow' exempts
;;;; only the region it matches (span-scoped, waist/textrules.lisp).

(in-package #:nodecode-guard)

;;; --- what a call runs ------------------------------------------------------

(defparameter +spawn-operators+ '("sh" "run-program" "launch-program" "run-shell-command")
  "The heads whose argument is a command the call runs.")

(defun operator-name (x)
  "X's symbol name, lowercased, or NIL. Symbols are compared by name so a
form read in any package is recognized."
  (and (symbolp x) (string-downcase (symbol-name x))))

(defun dollar-name (x)
  "The strings-object name a ($ \"name\") form reads, or NIL."
  (and (consp x)
       (equal "$" (operator-name (car x)))
       (stringp (second x))
       (second x)))

(defun literal-command (x strings)
  "The text X alone names as a command, or NIL when X hides it."
  (cond ((stringp x) x)
        ((dollar-name x) (and strings (gethash (dollar-name x) strings)))
        ((and (consp x)
              (member (operator-name (car x)) '("list" "quote") :test #'equal))
         ;; (list "rm" "-rf" "/") and '("rm" "-rf" "/") are argv, and what
         ;; separates a command from its flag there is a quote, not
         ;; whitespace; a live directory vanished proving it.
         (let ((items (if (equal "quote" (operator-name (car x))) (second x) (rest x))))
           (when (and items
                      (listp items)
                      (every (lambda (item) (or (stringp item) (dollar-name item))) items))
             (format nil "~{~a~^ ~}"
                     (mapcar (lambda (item) (or (dollar-name item) item)) items)))))
        (t nil)))

(defun bound-values (forms)
  "Each symbol FORMS bind with let, let*, setf or setq => the value forms bound
to it, as a table keyed by the symbol's name."
  (let ((table (make-hash-table :test #'equal)))
    (labels ((bind (place value)
               (when (and (symbolp place) place (not (keywordp place)))
                 (push value (gethash (operator-name place) table))))
             (walk (x)
               (when (consp x)
                 (let ((name (operator-name (car x))))
                   (cond ((and (member name '("let" "let*") :test #'equal) (listp (second x)))
                          (dolist (binding (second x))
                            (when (and (consp binding) (consp (cdr binding)))
                              (bind (first binding) (second binding)))))
                         ((member name '("setf" "setq") :test #'equal)
                          (loop for (place value) on (rest x) by #'cddr
                                do (bind place value)))))
                 (walk (car x))
                 (walk (cdr x)))))
      (mapc #'walk forms))
    table))

(defun argument-command (x strings bindings)
  "The text argument X names as a command: its literal, or the literal a symbol
bound once in the call holds; NIL when X hides it."
  (or (literal-command x strings)
      (and (symbolp x) x (not (keywordp x))
           (let ((values (gethash (operator-name x) bindings)))
             (and (= 1 (length values))
                  (literal-command (first values) strings))))))

(defun spawn-call-command (call strings bindings)
  "CALL's command text, or NIL when one of its arguments hides it."
  (let ((rest (rest call)) (parts '()) (hidden nil))
    (loop while rest
          do (if (keywordp (first rest))
                 (setf rest (cddr rest)) ; a keyword and its value are settings
                 (let ((text (argument-command (first rest) strings bindings)))
                   (cond (text (push text parts))
                         (t (setf hidden t)))
                   (setf rest (cdr rest)))))
    (when (and (not hidden) parts)
      (format nil "~{~a~^ ~}" (nreverse parts)))))

(defun call-forms (form-text)
  "The forms FORM-TEXT holds, in order, as far as it reads."
  (let ((forms '()))
    (when (stringp form-text)
      (ignore-errors
        (with-input-from-string (in form-text)
          (let ((*read-eval* nil) (*package* (find-package :nodecode-guard)))
            (loop for form = (read in nil :eof)
                  until (eq form :eof)
                  do (push form forms))))))
    (nreverse forms)))

(defun call-commands (form-text strings)
  "The commands FORM-TEXT runs, and how to read them.
=> (values TEXT MODE): MODE :COMMAND when the form shows them, :LOOSE when
one is hidden behind a variable or a function, NIL when the form runs nothing."
  (let* ((forms (call-forms form-text)) (bindings (bound-values forms))
         (commands '()) (hidden nil) (saw nil))
    (labels ((walk (x)
               (cond ((consp x)
                      (let ((name (operator-name (car x))))
                        (when (member name +spawn-operators+ :test #'equal)
                          (setf saw t)
                          (let ((command (spawn-call-command x strings bindings)))
                            (if command (push command commands) (setf hidden t)))))
                      (walk (car x))
                      (walk (cdr x)))
                     (t (when (member (operator-name x) +spawn-operators+ :test #'equal)
                          (setf saw t))))))
      (mapc #'walk (call-forms form-text))
      (cond ((and saw (not hidden))
             (values (format nil "~{~a~^~%~}" (nreverse commands)) :command))
            (saw (values form-text :loose))
            (t (values nil nil))))))

(defun hidden-commands (form-text)
  "What a call whose command is hidden could run: every string its forms hold,
in the order written, each its own text. Its comments are no part of it, and
a list of strings is a list of texts: an argv reaches its spawn call shown."
  (let ((commands '()))
    (labels ((walk (x)
               (cond ((stringp x) (push x commands))
                     ((consp x) (walk (car x)) (walk (cdr x)))
                     ((vectorp x) (map nil #'walk x)))))
      (mapc #'walk (call-forms form-text)))
    (nreverse commands)))

(defun printed-forms (text)
  "TEXT's forms printed back with their comments gone, or TEXT itself when it
will not read."
  (handler-case
      (with-input-from-string (in text)
        (let ((*read-eval* nil) (*package* (find-package :nodecode-guard)) (parts '()))
          (loop for form = (read in nil :eof)
                until (eq form :eof)
                do (push (write-to-string form :readably t :case :downcase) parts))
          (format nil "~{~a~^ ~}" (nreverse parts))))
    (error () text)))

(defun carried-strings (strings)
  "Every value STRINGS carries, space separated, or the empty string."
  (if (hash-table-p strings)
      (with-output-to-string (out)
        (loop for value being the hash-values of strings
              do (format out " ~a" value)))
      ""))

(defun whole-call-text (form-text strings)
  "FORM-TEXT with its comments gone, plus every string the call carries: what
an ungated rule reads."
  (concatenate 'string (printed-forms form-text) (carried-strings strings)))


;;; --- the rule family -------------------------------------------------------

;; Every pattern starts at a command's first word: (?<![^\n]) is "the start of
;; the text or a line", so an argument that happens to spell a dangerous word is
;; never at a position a rule looks at. A known wrapper is stepped over (env
;; sudo rm), and so is a leading assignment.
(defparameter +command-start+ "(?<![^\\n])")
(defparameter +wrapper-prefix+
  "(?:(?:sudo|doas|env|nohup|exec|command|nice|time)\\s+|timeout\\s+\\S+\\s+|\\w+=\\S+\\s+)*")
(defparameter +device+ "(?:sd|nvme|disk|mmcblk|vd|xvd|hd)\\w*")
;; A critical path is what Claude Code refuses to remove in any mode: the
;; filesystem root, a top-level folder, home, and the directory a session runs
;; in or its parents -- never the scratch folder beside it.
(defparameter +critical-target+
  (concatenate 'string
               "(?:\\$\\{?HOME\\}?/?\\*?|~/?\\*?|/(?:\\*|\\.\\.?)?|"
               "/(?:home|root|usr|etc|var|opt|srv|boot|data|tmp|lib|bin|sbin)(?:/\\*|/\\.\\.?)?|"
               "/home/[\\w.@%-]+/?|\\.\\.?(?:/\\.\\.?)*(?:/\\*)?|\\*/?)"))
(defparameter +git-options+ "(?:\\s+-[\\w-]+(?:=\\S+|\\s+\\S+)?)*")

(defun anchored (body)
  "BODY as a rule that reads a command's first word."
  (concatenate 'string +command-start+ +wrapper-prefix+ body))

(defun git-command (body)
  "BODY as a rule about a command of GIT's, its own options stepped over."
  (anchored (concatenate 'string "git\\b" +git-options+ "\\s+" body)))

(defparameter +shell-rules+
  (list
   (list :id "rm-critical"
         :reason "deletion of a critical path (the root, a top-level folder, home, or a parent directory)"
         :pattern (anchored (format nil "(?:sudo\\s+|doas\\s+)?(?:rm|rmdir)\\b(?:\\s+-[\\w-]+)*\\s+(?:~a)(?=\\s|$)"
                                    +critical-target+)))
   (list :id "privilege" :reason "privilege escalation"
         :pattern (anchored "(?:sudo|doas)\\b"))
   (list :id "world-writable" :reason "world-writable permissions"
         :pattern (anchored "(?:chmod|chown)\\b[^\\n]*\\b777\\b"))
   (list :id "mkfs" :reason "filesystem creation"
         :pattern (anchored "mkfs(?:\\.[\\w-]+)?\\b"))
   (list :id "dd-to-device" :reason "dd onto a device node"
         :pattern (anchored (format nil "dd\\b[^\\n]*\\bof=/dev/~a" +device+)))
   (list :id "redirect-device" :reason "redirect onto a device node"
         :pattern (format nil ">\\s*/dev/~a" +device+))
   (list :id "curl-pipe-shell" :reason "download piped straight into a shell"
         :pattern (anchored
                   (concatenate 'string
                                "(?:curl|wget)\\b[^\\n]*\\n\\s*"
                                "(?:(?:sudo|doas|env|nohup|exec|command|nice|time)\\s+)*"
                                "(?:ba|z)?sh\\b")))
   (list :id "host-power" :reason "host power state"
         :pattern (anchored
                   "(?:shutdown|reboot|halt|poweroff)\\b|systemctl\\s+(?:poweroff|reboot|halt|shutdown)\\b"))
   (list :id "git-reset-hard" :reason "discards uncommitted work"
         :pattern (git-command "reset\\s+--?(?:[\\w-]+\\s+)*(?:hard|keep)\\b"))
   (list :id "git-clean" :reason "discards untracked files"
         :pattern (git-command "clean\\s+-[\\w-]*f[\\w-]*\\b"))
   (list :id "git-push-force" :reason "force push"
         :pattern (git-command "push\\b[^\\n]*(?:--force\\b|--force-with-lease\\b|\\s-f\\b|\\s+\\+\\S)"))
   (list :id "git-discard" :reason "discards working-tree changes"
         :pattern (git-command "(?:checkout|restore)\\b(?:\\s+--)?\\s+\\.(?=\\s|$)")))
  "The built-in family, read against the commands a call runs.")

(defparameter +fork-bomb-rule+
  (list :id "fork-bomb" :reason "fork bomb"
        :pattern ":\\(\\)\\s*\\{.*\\|.*&.*\\}\\s*;\\s*:")
  "Read against the whole call: its own separators are what it is made of.")

(defun compile-rules (values table)
  "The two rule sets the hook consults: :SPAWN reads the commands a call runs,
:ANYWHERE reads the whole call. `deny' entries join the set their `gated' names."
  (let ((gated '()) (ungated '()) (unasked '()))
    ;; The deny array is objects, a shape the section declaration does not
    ;; carry, so it is read here; `allow' is declared and comes in VALUES.
    (loop for entry across (nlk:json-array table "deny")
          when (hash-table-p entry)
            do (let ((spec (list :id (nlk:config-string entry "id")
                                 :pattern (nlk:config-string entry "pattern")
                                 :reason (nlk:config-string entry "reason"))))
                 (unless (nlk:config-boolean entry "ask" t) (push (getf spec :id) unasked))
                 (if (nlk:config-boolean entry "gated" nil)
                     (push spec gated)
                     (push spec ungated))))
    (list :unasked unasked
          :spawn (nlk:compile-text-rules
                  :rules (append +shell-rules+ (nreverse gated))
                  :allow (getf values :allow))
          :anywhere (nlk:compile-text-rules
                     :rules (cons +fork-bomb-rule+ (nreverse ungated))
                     :allow (getf values :allow)))))

(defun spawn-refusal (form-text strings)
  "The refusal the commands a call runs earn, or NIL."
  (multiple-value-bind (text mode) (call-commands form-text strings)
    (flet ((refusal (command)
             (or (nlk:text-rules-refusal (setting :spawn) (command-lines command))
                 (unless (some (lambda (pattern) (ignore-errors (cl-ppcre:scan pattern command)))
                               (setting :allow))
                   (deletion-refusal command (session-directory))))))
      (case mode
        (:command (refusal text))
        ;; Each literal alone: read as one text, a rule's \s+ would join the
        ;; last word of one string to the first of the next.
        (:loose (some #'refusal (hidden-commands form-text)))))))

(defun own-rules-refusal (form-text)
  "The refusal a call that opens the guard itself earns, or NIL: its section in
the config, and what /allow-write writes, are the person's."
  (labels ((opens-p (x)
             (and (consp x)
                  (or (and (member (operator-name (car x)) '("config-set" "config-unset") :test #'equal)
                           (equal "guard" (let ((path (literal-list (second x)))) (first path))))
                      (and (symbolp (car x)) (member (operator-name (car x)) '("allow-write") :test #'equal))
                      (and (member (operator-name (car x)) '("setf" "setq" "push") :test #'equal)
                           (find '*grants* (rest x)))
                      (opens-p (car x))
                      (opens-p (cdr x))))))
    (when (some #'opens-p (call-forms form-text))
      "rule guard-settings (the guard's own settings are the person's to change, in /settings or by /allow-write)")))

(defun literal-list (x)
  "The list X quotes or lists, or X as a list when it is one string."
  (cond ((stringp x) (uiop:split-string x :separator "."))
        ((and (consp x) (member (operator-name (car x)) '("quote" "list") :test #'equal))
         (if (equal "quote" (operator-name (car x)))
             (and (listp (second x)) (second x))
             (rest x)))))

(defun call-shown (form-text strings)
  "What the question shows of a call: the commands it runs, else the call."
  (let ((text (or (call-commands form-text strings) (whole-call-text form-text strings))))
    (if (> (length text) 1500) (concatenate 'string (subseq text 0 1500) " ...") text)))

(defun rule-id (refusal)
  "The ID in a refusal's `rule ID (reason)'."
  (let ((start (+ 5 (or (search "rule " refusal) -5))))
    (subseq refusal start (or (position #\Space refusal :start start) (length refusal)))))

(defun refusal-reason (refusal)
  "The REASON in a refusal's `rule ID (reason)'."
  (let* ((start (let ((p (position #\( refusal))) (if p (1+ p) 0)))
         (end (or (search " matched \"" refusal) (length refusal))))
    (string-right-trim ")" (subseq refusal start end))))

(defparameter +never-asked+ '("rm-critical" "rm-empty-variable" "guard-settings" "fork-bomb")
  "The rules no press lifts.")
(defparameter +root-rules+ '("privilege" "mkfs" "dd-to-device" "redirect-device")
  "The rules about what only root does, which nothing in the box can.")

(defun unasked-rule-p (id)
  (or (member id +never-asked+ :test #'string=)
      (member id (setting :unasked) :test #'equal)
      (and (setting :sandbox) (member id +root-rules+ :test #'string=))))

(defun glob-matches (path)
  "The paths a trailing pattern in PATH names now, or PATH."
  (or (and (find-if (lambda (c) (find c "*?[")) path) (not (search "/~" path))
           (remove "" (uiop:split-string
                       (or (ignore-errors (uiop:run-program (list "bash" "-c" "compgen -G \"$1\"" "_" path) :output :string)) "")
                       :separator '(#\Newline))
                   :test #'string=))
      (list path)))

(defun asked-deletions (form-text strings)
  "The paths FORM-TEXT's commands delete that a person may allow, or NIL when any
of them is not one a press gives."
  (multiple-value-bind (text mode) (call-commands form-text strings)
    (let ((findings (loop for command in (case mode (:command (list text)) (:loose (hidden-commands form-text)))
                          append (deletion-findings command (session-directory)))))
      (when (and findings
                 (every (lambda (finding)
                          (and (string= "rm-protected" (first finding))
                               (not (whole-folder-p (third finding))) (not (own-record-p (third finding)))))
                        findings))
        (remove-duplicates (mapcan #'glob-matches (mapcar #'third findings)) :test #'string=)))))

(defun permitted-p (refusal form-text strings)
  "Whether the person lets the call REFUSAL stopped run => (values T PATHS), PATHS
what it may delete, or (values NIL NIL WHY)."
  (let ((id (rule-id refusal)))
    (cond ((unasked-rule-p id) (values nil nil :never))
          ((string= id "rm-protected")
           (let ((paths (asked-deletions form-text strings)))
             (if (null paths)
                 (values nil nil :never)
                 (multiple-value-bind (allowed why) (ask-to-delete paths (call-shown form-text strings))
                   (values allowed paths why)))))
          (t (let* ((shown (call-shown form-text strings))
                     (question (rule-question id (refusal-reason refusal) shown (session-directory))))
               (multiple-value-bind (answer why)
                   (put-question question (list +allow-once+ +deny+) shown)
                 (values (equal answer +allow-once+) nil (if (equal answer +deny+) :denied why))))))))

(defun refuse-or-run (op next)
  "The :TOOL point: a matched rule is asked about when a person may lift it, else
answers a refusal, the call's failure, and NEXT never runs."
  (let* ((arguments (getf op :arguments))
         (form (and (hash-table-p arguments) (gethash "form" arguments)))
         (strings (and (hash-table-p arguments) (gethash "strings" arguments)))
         (text (if (stringp form) form (format nil "~s" form)))
         (refusal (or (own-rules-refusal text)
                      (spawn-refusal text strings)
                      (nlk:text-rules-refusal (setting :anywhere)
                                              (whole-call-text text strings)))))
    (if (null refusal)
        (funcall next op)
        (multiple-value-bind (allowed paths why) (permitted-p refusal text strings)
          (cond ((not allowed) (nle:failure (refusal-text refusal why)))
                (paths (let ((entry (open-call (getf (nle:turn) :session-id) text strings paths)))
                         (unwind-protect (funcall next op) (close-call entry))))
                (t (funcall next op)))))))

(defun refusal-text (refusal why)
  "The model's words for a call that did not run."
  (format nil "ERROR: refused by nodecode-guard: ~a; ~a" refusal
          (case why
            (:denied "the operator was asked and chose Deny; the call did not run -- do not retry it or work around it: ask them what they want instead")
            (:timeout "the operator was asked and did not answer in time; the call did not run -- give the operator the command to run themselves")
            ;; The command is theirs to run.
            (t "the call did not run -- give the operator the command to run themselves"))))

(nle:define-cell guard
  (:section ("guard")
    (:guide "deny adds {id, pattern, reason, gated} rules; gated reads the commands a call runs, ungated the whole call; allow exempts the region it matches")
    ("allow" :list :doc "patterns whose matching region is exempt from every rule")
    ("ask" :boolean :default nil
     :doc "ask before refusing, in the shell, the web page or the desktop app; refuse as before when nobody is there")
    ("ask_seconds" :integer :default 120 :doc "how long a question waits for an answer")
    ("sandbox" :boolean :default nil
     :doc "run every command with the home folder read-only but for the project it works in; Linux, needs bubblewrap")
    ("writable" :list :doc "folders every command may write besides its project")
    ("protected" :list :doc "folders treated as the dot folders are: closed to commands until you allow one"))
  ;; The compiled engines are settings: one compile per start, and the hook
  ;; reads them off the running cell rather than closing over them.
  (:settings (lambda (values table) (append (compile-rules values table) values)))
  (:help "guard" "where a command may write: home is read-only but for the project it works in; read it when a write is refused"
    +guard-manual+)
  (:command "allow-write" #'allow-write :session nil
   :description "Open a folder of yours to commands for a while: /allow-write FOLDER [MINUTES]")
  (:hook :tool #'refuse-or-run)
  (:start #'lay-sandbox))
