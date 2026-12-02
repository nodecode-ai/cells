;;;; tools.lisp --- the two tools, and the Semgrep flags each one carries.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Each tool is one declaration (NLK:DEFINE-CONTRACT) of the arguments a
;;;; model may pass, and one body that turns the record into a Semgrep
;;;; command line. The declaration is the shape the provider is shown and the
;;;; shape the body reads, so the two cannot drift. Every answer and every
;;;; refusal passes through SCRUB.

(in-package #:nodecode-semgrep)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has every secret scrubbed."
  `(defun ,name ,lambda-list
     ,documentation
     (handler-case (scrub (progn ,@body))
       (semgrep-error (condition)
         (error 'semgrep-error :detail (scrub (semgrep-error-detail condition)))))))

(defun ascii-word-p (c)
  "True for an ASCII letter or digit."
  (or (char<= #\a c #\z) (char<= #\A c #\Z) (char<= #\0 c #\9)))

(defun rule-source (text)
  "TEXT as one --config value: a registry ruleset p/NAME or rule r/RULE-ID
as written, or the absolute path of a local rule file or folder; auto, URLs
and anything else are refused."
  (let ((text (value text "config")))
    (cond ((string-equal text "auto")
           (fail "config auto is refused: it needs Semgrep's metrics on and sends the project's languages to semgrep.dev. Name a ruleset instead, such as p/default, p/owasp-top-ten, p/secrets or p/python"))
          ((or (uiop:string-prefix-p "p/" text) (uiop:string-prefix-p "r/" text))
           (unless (and (> (length text) 2)
                        (every (lambda (c) (or (ascii-word-p c) (find c "._-/"))) text)
                        (not (search ".." text)) (not (search "//" text))
                        (char/= #\/ (char text (1- (length text)))))
             (fail "config ~s is not a registry name: p/NAME or r/RULE-ID, ASCII letters, digits, dots, dashes, underscores and slashes" text))
           text)
          ((member (char text 0) '(#\/ #\~))
           (absolute text :what "config"))
          (t (fail "config takes a registry ruleset p/NAME, a registry rule r/RULE-ID, or the absolute path of a local rule file or folder; ~s is none of them (URLs and auto are refused)"
                   text)))))

(defun rule-sources (named)
  "NAMED, the call's config array, or the section's default_config when it
names none, as --config values; refused when both are empty."
  (let ((list (remove-if #'blank-p (coerce (or named '()) 'list))))
    (when (null list)
      (setf list (remove-if #'blank-p (coerce (or (setting :default-config) '()) 'list))))
    (when (null list)
      (fail "no rules to scan with: name config (e.g. [\"p/default\"]), or set the semgrep section's default_config"))
    (mapcar #'rule-source list)))

(defun common-flags (folder)
  "The flags every scan carries: JSON on stdout, a SARIF copy in FOLDER
(where the rules' own words are read from), no metrics, no version check,
no progress."
  (list "scan" "--json"
        (format nil "--sarif-output=~aresults.sarif" (uiop:native-namestring folder))
        "--metrics=off" "--disable-version-check" "--quiet"))

;;; --- semgrep_scan ------------------------------------------------------------

(nlk:define-contract scan
  (:doc "Scan local code with Semgrep for security bugs and risky patterns: registry rulesets (p/default, p/owasp-top-ten, p/secrets, p/python, p/javascript...) or local rule files. Answers one line per finding, worst first: severity, rule, file:line, the rule's own message, CWE and OWASP class. The matched code is never shown.")
  ("paths" :array :of :string :required t :doc "the absolute paths of the files or folders to scan")
  ("config" :array :of :string
   :doc "the rules: registry rulesets p/NAME, registry rules r/RULE-ID, or absolute paths of local rule files or folders; the semgrep section's default_config when omitted. auto is refused")
  ("severity" :string :options '("low" "medium" "high" "critical")
   :doc "report only findings at or above this floor (Semgrep's INFO counts as low, WARNING as medium, ERROR as high); the section's severity when omitted")
  ("include" :array :of :string :doc "scan only files whose path matches one of these globs, e.g. *.py or src/")
  ("exclude" :array :of :string :doc "skip files and folders whose path matches one of these globs, e.g. tests or *.min.js")
  ("exclude_rules" :array :of :string :doc "rule ids to skip")
  ("include_ignored" :boolean :doc "also scan files .gitignore leaves out (--no-git-ignore)")
  ("max_target_bytes" :integer :doc "skip files larger than this many bytes; at most the section's max_target_bytes")
  ("jobs" :integer :doc "how many rules or files run at once; at most the section's jobs when it sets one")
  ("rule_timeout" :integer :doc "seconds one rule may spend on one file; at most the section's rule_timeout when it sets one")
  ("max_findings" :integer :doc "how many finding lines to list; at most the section's max_findings (its default)"))

(define-tool scan (call)
  "semgrep_scan: semgrep scan over absolute paths with the named rules."
  (let* ((paths (mapcar (lambda (path) (absolute path :what "each of paths"))
                        (remove-if #'blank-p (coerce (or (scan-paths call) '()) 'list))))
         (configs (rule-sources (scan-config call)))
         (floor (if (blank-p (scan-severity call)) (setting :severity) (nlk:trimmed (scan-severity call))))
         (limit (bounded (scan-max-findings call) (setting :max-findings) "max_findings"))
         (section-timeout (setting :rule-timeout))
         (timeout (cond ((null (scan-rule-timeout call)) section-timeout)
                        (t (bounded (scan-rule-timeout call) section-timeout "rule_timeout")))))
    (floor-weight floor)
    (when (null paths)
      (fail "paths is empty: name the absolute paths of the files or folders to scan"))
    (with-run-folder (folder)
      (let ((argv (append (setting :command)
                          (common-flags folder)
                          (repeated "--config" configs)
                          (repeated "--include" (strings (scan-include call) "include"))
                          (repeated "--exclude" (strings (scan-exclude call) "exclude"))
                          (repeated "--exclude-rule" (strings (scan-exclude-rules call) "exclude_rules"))
                          (switch "--no-git-ignore" (scan-include-ignored call))
                          ;; the section's 0 is no limit: said to Semgrep, whose own default is 1 MB
                          (number-option "--max-target-bytes"
                                         (if (and (null (scan-max-target-bytes call)) (zerop (setting :max-target-bytes)))
                                             0
                                             (bounded (scan-max-target-bytes call) (setting :max-target-bytes) "max_target_bytes")))
                          (number-option "--jobs" (bounded (scan-jobs call) (setting :jobs) "jobs"))
                          (number-option "--timeout" timeout)
                          (list "--")
                          paths)))
        (multiple-value-bind (out err status) (funcall *run* argv (run-environment folder))
          (let ((document (decoded out)))
            (answer argv status
                    :folder folder
                    ;; Output that is not Semgrep's JSON is never shown: a
                    ;; cut or garbled document still carries every message
                    ;; Semgrep filled with matched code.
                    :body (if document
                              (scan-report document
                                           (read-text-file (format nil "~aresults.sarif" (uiop:native-namestring folder)))
                                           floor limit)
                              (and (plusp (length (nlk:trimmed (or out ""))))
                                   (format nil "Semgrep wrote ~d characters that are not its JSON report; they are not shown, since a scan's raw output quotes the code it matched"
                                           (length out))))
                    :err err)))))))

;;; --- semgrep_validate -----------------------------------------------------------

(nlk:define-contract validate
  (:doc "Check local Semgrep rule files with semgrep --validate before using them: answers valid, or each problem with its rule and message. Nothing is scanned.")
  ("config" :array :of :string :required t :doc "the absolute paths of the rule files or folders to check"))

(define-tool validate (call)
  "semgrep_validate: semgrep scan --validate over local rule files."
  (let ((configs (mapcar (lambda (path) (absolute path :what "each of config"))
                         (remove-if #'blank-p (coerce (or (validate-config call) '()) 'list)))))
    (when (null configs)
      (fail "config is empty: name the absolute paths of the rule files or folders to check"))
    (with-run-folder (folder)
      (let ((argv (append (setting :command)
                          (list "scan" "--validate" "--json" "--metrics=off" "--disable-version-check" "--quiet")
                          (repeated "--config" configs))))
        (multiple-value-bind (out err status) (funcall *run* argv (run-environment folder))
          (let* ((document (decoded out))
                 (report (validate-report document status)))
            (answer argv status
                    :folder folder
                    :body (or report out)
                    :err (unless report err))))))))

;;; --- the operator's command --------------------------------------------------

(defun version (folder)
  "Semgrep's version, run under FOLDER's environment, as one line."
  (let ((argv (append (setting :command) (list "--version"))))
    (multiple-value-bind (out err status) (funcall *run* argv (run-environment folder))
      (if (eql status 0)
          (format nil "Semgrep ~a (~:[a login on this machine is not used: use_login is off~;use_login is on: a semgrep login applies~])"
                  (nlk:trimmed (or out "")) (setting :use-login))
          (answer argv status :body out :err err)))))
