;;;; tools.lisp --- nuclei_scan and nuclei_templates, and the flags they carry.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; nuclei_scan runs the operator's installed templates against targets
;;;; inside the section's scope, and reads Nuclei's -jsonl findings down to
;;;; one line each. Every run carries the flags that keep it contained: no
;;;; code, file, headless or javascript templates whatever the call asks
;;;; (-ept), no out-of-band interaction server unless the section allows it
;;;; (-ni), no request/response bodies or template source in the output
;;;; (-or -ot), no update check (-duc), redirects only on the same host
;;;; (-fhr), and no connections into a local or private network unless every
;;;; target is one the operator scoped (-lna). Templates are local files or
;;;; the installed tree's paths: a template URL is refused, so no remote
;;;; template is ever run.

(in-package #:nodecode-nuclei)

(defparameter +severities+ '("info" "low" "medium" "high" "critical" "unknown")
  "Nuclei's template severities.")

(defparameter +protocols+ '("http" "dns" "ssl" "tcp" "websocket" "whois")
  "The template types a call may choose.")

(defparameter +excluded-types+ "-ept=code,file,headless,javascript"
  "Passed on every run, whatever the call asks: these template types run code
or a browser on this machine, or read its files. Nuclei runs javascript
templates by default, so leaving -pt out is not enough.")

(defparameter +quiet-tags+ '("token" "tokens" "secret" "secrets" "key" "keys" "apikey" "api-key"
                             "exposure" "exposures" "credential" "credentials" "creds"
                             "password" "passwords" "auth" "jwt" "dotenv" "env" "private-key"
                             "privatekey" "session" "cookie")
  "A finding of a template tagged with any of these may have extracted a
credential: its extracted values are counted, never shown.")

(defun templates (items)
  "ITEMS as -t values: a path in the installed templates tree, or an
absolute (or ~/) path that exists; a URL, a comma (Nuclei splits on it) and
.. are refused."
  (mapcar (lambda (item)
            (cond ((search "://" item)
                   (fail "templates take local paths only; ~s is a URL, and a remote template is never run here" item))
                  ((find #\, item)
                   (fail "a template path may not hold a comma, got ~s: give each path as its own item" item))
                  ((find (char item 0) "/~") (absolute item :what "template"))
                  ((search ".." item)
                   (fail "a template path may not climb out of the templates tree with .., got ~s" item))
                  (t item)))
          (strings items "templates")))

(defun headers (items)
  "ITEMS as \"Name: value\" strings, refused when one has no colon or holds
a line break."
  (let ((items (strings items "headers")))
    (dolist (item items items)
      (unless (and (position #\: item) (plusp (position #\: item)))
        (fail "a header is \"Name: value\", got ~s" item))
      (when (find-if (lambda (c) (member c '(#\Return #\Newline))) item)
        (fail "a header may not hold a line break")))))

(defun header-secrets (items)
  "The values of the headers ITEMS that may carry a credential, which every
answer redacts wherever they appear: all but those PUBLIC-HEADER-P passes, so
a Host value is not stripped out of every URL in the answer."
  (loop for item in items
        for colon = (position #\: item)
        unless (public-header-p (subseq item 0 colon) (subseq item (1+ colon)))
          collect (nlk:trimmed (subseq item (1+ colon)))))

(defun bounded (number low high what)
  "NUMBER when it is an integer from LOW to HIGH, NIL when the call gave
none, else a refusal."
  (cond ((null number) nil)
        ((and (integerp number) (<= low number high)) number)
        (t (fail "~a takes ~d to ~d, got ~s" what low high number))))

;;; --- nuclei_scan ------------------------------------------------------------

(defun target (text)
  "TEXT as one -u value: a http(s) URL, or a bare host or host:port. Nuclei
splits -u on commas and reads a bare host/NN as a whole network and ASnnn as
an autonomous system, so a comma, a schemeless path or an AS number is
refused before the scope ever sees it."
  (let* ((text (value text "target"))
         (end (scheme-end text)))
    (when (find #\, text)
      (fail "a target may not hold a comma, got ~s: give each target as its own item" text))
    (if end
        (unless (member (string-downcase (subseq text 0 (- end 3))) '("http" "https") :test #'string=)
          (fail "a target URL is http:// or https://, got ~s; give other services as host:port" text))
        (progn
          (when (find-if (lambda (c) (find c "/?#")) text)
            (fail "a target without a scheme is host or host:port, got ~s: Nuclei would read host/NN as a whole network" text))
          (when (and (> (length text) 2) (string-equal "as" (subseq text 0 2)) (every #'digit-char-p (subseq text 2)))
            (fail "~s is an autonomous system number, which Nuclei expands to its networks; list hosts instead" text))))
    text))

(nlk:define-contract scan
  (:doc "Run Nuclei templates against targets inside the operator's scope (the nuclei section's scope): known CVEs, misconfigurations, exposed panels and files, default logins. Narrow the run with tags, template_ids, templates or severity; a run with none of them is every installed template the section does not exclude.")
  ("targets" :array :of :string :required t
   :doc "URLs (https://app.example.com), hosts or host:port, each inside the section's scope")
  ("templates" :array :of :string
   :doc "templates or template folders to run: paths in the installed tree like http/cves/2024/, or absolute local paths; never URLs")
  ("tags" :array :of :string :doc "run templates with any of these tags, e.g. cve, panel, exposure, misconfig, tech")
  ("exclude_tags" :array :of :string :doc "leave out templates with these tags, on top of the section's exclude_tags")
  ("template_ids" :array :of :string :doc "run only these template ids, e.g. CVE-2021-44228 or git-config")
  ("exclude_ids" :array :of :string :doc "leave out these template ids")
  ("severity" :array :of :string :doc "run only templates of these severities: info, low, medium, high, critical, unknown")
  ("exclude_severity" :array :of :string :doc "leave out templates of these severities")
  ("protocol_types" :array :of :string :doc "run only these template types: http, dns, ssl, tcp, websocket, whois")
  ("automatic_scan" :boolean :doc "let Nuclei pick templates from the technologies it detects on each target (-as)")
  ("follow_redirects" :boolean :doc "follow HTTP redirects that stay on the same host (-fhr); a redirect to another host is never followed")
  ("headers" :array :of :string :doc "headers or cookies to send, each \"Name: value\"; the values are redacted from the answer")
  ("rate_limit" :integer :doc "requests per second, at most the section's rate_limit")
  ("concurrency" :integer :doc "templates run in parallel, at most the section's concurrency")
  ("timeout" :integer :doc "seconds one request may take (Nuclei's default is 10)")
  ("retries" :integer :doc "retries of a failed request (Nuclei's default is 1)"))

(defun finding-tags (finding)
  "FINDING's template tags, lower case, whether Nuclei wrote them as a JSON
array or as one comma-separated string."
  (let ((tags (field finding "info" "tags")))
    (mapcar (lambda (tag) (string-downcase (nlk:trimmed tag)))
            (remove-if #'blank-p
                       (if (stringp tags)
                           (uiop:split-string tags :separator ",")
                           (remove-if-not #'stringp (items finding "info" "tags")))))))

(defun finding-line (finding)
  "One finding: severity, template id and name, where it matched, the
matcher, and what it extracted unless that may be a credential."
  (let* ((tags (finding-tags finding))
         (extracted (remove-if-not #'stringp (items finding "extracted-results")))
         (quiet (intersection tags +quiet-tags+ :test #'string=)))
    (format nil "~:@(~a~) ~a~@[ (~a)~] at ~a~@[ [~a]~]~@[ ~a~]"
            (or (text finding "info" "severity") "unknown")
            (or (text finding "template-id") "?")
            (let ((name (text finding "info" "name"))) (and name (nlk:clip name 100)))
            (or (text finding "matched-at") (text finding "url") (text finding "host") "?")
            (text finding "matcher-name")
            (cond ((null extracted) nil)
                  (quiet (format nil "~d extracted value~:p not shown (the template looks for credentials; open the URL to see)"
                                 (length extracted)))
                  (t (format nil "extracted: ~{~a~^, ~}~@[ ... ~d more~]"
                             (mapcar (lambda (one) (nlk:clip (nlk:one-line one) 80))
                                     (subseq extracted 0 (min 5 (length extracted))))
                             (and (> (length extracted) 5) (- (length extracted) 5))))))))

(defparameter +ranks+ '("critical" "high" "medium" "low" "info" "unknown")
  "Severities, worst first.")

(defun findings-report (out)
  "The answer Nuclei's JSON lines make: a count by severity, then every
finding worst first, one line each, at most max_findings."
  (let* ((findings (remove-if-not (lambda (object) (text object "template-id")) (json-lines out)))
         (limit (setting :max-findings))
         (ranked (stable-sort (copy-list findings) #'<
                              :key (lambda (finding)
                                     (or (position (string-downcase (or (text finding "info" "severity") "unknown"))
                                                   +ranks+ :test #'string=)
                                         5))))
         (hosts (remove-duplicates (mapcar (lambda (finding) (or (text finding "host") "?")) findings)
                                   :test #'string=)))
    (with-output-to-string (stream)
      (format stream "~d finding~:p on ~d host~:p" (length findings) (length hosts))
      (let ((by (loop for level in +ranks+
                      for count = (count level findings
                                         :key (lambda (finding) (string-downcase (or (text finding "info" "severity") "unknown")))
                                         :test #'string=)
                      when (plusp count) collect (format nil "~:@(~a~) ~d" level count))))
        (when by (format stream ": ~{~a~^, ~}" by)))
      (terpri stream)
      (loop for finding in ranked
            for listed from 0
            while (< listed limit)
            do (format stream "  ~a~%" (finding-line finding)))
      (when (> (length findings) limit)
        (format stream "... ~d more finding~:p not listed (the nuclei section's max_findings, ~d)~%"
                (- (length findings) limit) limit)))))

(defun scan (call)
  "nuclei_scan: one Nuclei run over targets inside the scope."
  (let* ((targets (mapcar #'target (strings (scan-targets call) "targets")))
         (hosts (mapcar (lambda (target) (in-scope target)) targets))
         (internal (count-if #'internal-p hosts))
         (headers (headers (scan-headers call))))
    (unless targets
      (fail "nuclei_scan needs at least one target"))
    (when (< 0 internal (length hosts))
      (fail "one nuclei_scan may not mix local or private targets (~{~a~^, ~}) with public ones: a run that reaches a local network cannot keep the others out of it. Scan them in separate calls"
            (remove-if-not #'internal-p hosts)))
    (run-tool (append (setting :command)
                      (mapcar (lambda (target) (format nil "-u=~a" target)) targets)
                      (list "-jsonl" "-silent" "-nc" "-duc" "-or" "-ot" +excluded-types+)
                      (unless (setting :interactsh) (list "-ni"))
                      (when (zerop internal) (list "-lna"))
                      (joined "-t" (templates (scan-templates call)))
                      (joined "-tags" (strings (scan-tags call) "tags"))
                      (joined "-etags" (remove-duplicates
                                        (append (strings (setting :exclude-tags) "the section's exclude_tags")
                                                (strings (scan-exclude-tags call) "exclude_tags"))
                                        :test #'string= :from-end t))
                      (joined "-id" (strings (scan-template-ids call) "template_ids"))
                      (joined "-eid" (strings (scan-exclude-ids call) "exclude_ids"))
                      (joined "-s" (strings (scan-severity call) "severity" +severities+))
                      (joined "-es" (strings (scan-exclude-severity call) "exclude_severity" +severities+))
                      (joined "-pt" (strings (scan-protocol-types call) "protocol_types" +protocols+))
                      (switch "-as" (scan-automatic-scan call))
                      (switch "-fhr" (scan-follow-redirects call))
                      (mapcar (lambda (header) (format nil "-H=~a" header)) headers)
                      (number-option "-rl" (ceiling-of (scan-rate-limit call) (setting :rate-limit) "rate_limit"))
                      (number-option "-c" (ceiling-of (scan-concurrency call) (setting :concurrency) "concurrency"))
                      (number-option "-timeout" (bounded (scan-timeout call) 1 120 "timeout"))
                      (number-option "-retries" (bounded (scan-retries call) 0 5 "retries")))
              :report #'findings-report
              :secrets (header-secrets headers))))

;;; --- nuclei_templates ---------------------------------------------------------

(nlk:define-contract templates-list
  (:doc "List the installed Nuclei templates a filter selects, without scanning anything: to choose tags or ids before nuclei_scan.")
  ("tags" :array :of :string :doc "templates with any of these tags")
  ("template_ids" :array :of :string :doc "these template ids")
  ("severity" :array :of :string :doc "these severities: info, low, medium, high, critical, unknown")
  ("protocol_types" :array :of :string :doc "these types: http, dns, ssl, tcp, websocket, whois"))

(defun templates-list (call)
  "nuclei_templates: nuclei -tl under the call's filters."
  (let ((filters (append (joined "-tags" (strings (templates-list-tags call) "tags"))
                         (joined "-id" (strings (templates-list-template-ids call) "template_ids"))
                         (joined "-s" (strings (templates-list-severity call) "severity" +severities+))
                         (joined "-pt" (strings (templates-list-protocol-types call) "protocol_types" +protocols+)))))
    (unless filters
      (fail "nuclei_templates needs a filter (tags, template_ids, severity or protocol_types): the whole tree is thousands of lines"))
    (run-tool (append (setting :command) (list "-tl" "-silent" "-nc" "-duc" +excluded-types+) filters)
              :report (lambda (out)
                        (let ((lines (remove "" (mapcar #'nlk:trimmed (uiop:split-string out :separator '(#\Newline)))
                                             :test #'string=)))
                          (format nil "~d template~:p~%~{~a~%~}" (length lines) lines))))))
