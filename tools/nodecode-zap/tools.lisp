;;;; tools.lisp --- the ZAP tools: spider, active scan, status, stop, alerts, report.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A spider or an active scan sends traffic to the target, so its URL must
;;;; be inside the section's scope. Status, stop, alerts and reports read or
;;;; steer what ZAP already holds and reach no target. Every answer is
;;;; scrubbed of the API key (TOOL below); an alert is read down to its name,
;;;; risk, confidence, URLs, parameter, CWE and fix: its evidence and attack
;;;; strings, which can quote a token or a password from the response, stay
;;;; in ZAP and in the exported report.

(in-package #:nodecode-zap)

(defmacro define-tool (name lambda-list documentation &body body)
  "A tool body whose answer, refusal included, has the API key scrubbed."
  (let ((declarations (loop while (and (consp (first body)) (eq 'declare (first (first body))))
                            collect (pop body))))
    `(defun ,name ,lambda-list
       ,documentation
       ,@declarations
       (handler-case (scrub (progn ,@body))
         (zap-error (condition)
           (error 'zap-error :detail (scrub (zap-error-detail condition))))))))

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun text (object &rest keys)
  "The value at KEYS as a one-line string, or NIL when there is none."
  (let ((found (apply #'field object keys)))
    (cond ((and (stringp found) (plusp (length (nlk:trimmed found)))) (nlk:one-line found))
          ((realp found) (princ-to-string found))
          (t nil))))

(defun items (object &rest keys)
  "The JSON array at KEYS as a list, empty when there is none."
  (let ((found (apply #'field object keys)))
    (if (and (vectorp found) (not (stringp found))) (coerce found 'list) '())))

(defun web-url (url what)
  "URL trimmed, refused unless it is http(s) and its host is in scope."
  (let ((url (nlk:trimmed (or url ""))))
    (unless (or (uiop:string-prefix-p "http://" url) (uiop:string-prefix-p "https://" url))
      (fail "~a must be an http:// or https:// URL, got ~s" what url))
    (in-scope url :what what)
    url))

(defun scan-id (value)
  "VALUE as ZAP's scan id: a non-negative integer."
  (unless (and (integerp value) (>= value 0))
    (fail "scan_id is the number zap_spider or zap_active_scan answered, got ~s" value))
  value)

(defun flag (value)
  "VALUE as ZAP's boolean text: true or false."
  (if (eq value t) "true" "false"))

(defun only-true (value)
  "true when VALUE is, else NIL so the parameter is left at ZAP's false."
  (and (eq value t) "true"))

(defun ok-text (object)
  "OBJECT's Result as a word."
  (or (text object "Result") "done"))

;;; --- zap_version --------------------------------------------------------------

(defun no-arguments (description)
  "The schema a tool that takes no arguments registers."
  (list :description description
        :parameters (nlk:json-object "type" "object" "properties" (nlk:json-object))))

(define-tool version (call)
  "zap_version: ZAP's version, which also proves the connection and the key."
  (declare (ignore call))
  (format nil "ZAP ~a at ~a; the API key was accepted"
          (or (text (call-api "core/view/version") "version") "?") (base-url)))

;;; --- zap_spider ---------------------------------------------------------------

(nlk:define-contract spider
  (:doc "Start ZAP's traditional spider on a URL inside the operator's scope (the zap section's scope): it follows links to map the site into ZAP's tree, and ZAP's passive scanner reads every response it sees. Answers the scan id for zap_status.")
  ("url" :text :required t :doc "the http(s) URL to start from, inside the section's scope")
  ("max_children" :integer :doc "the most child nodes to crawl under each node; ZAP's default is no limit")
  ("recurse" :boolean :default t :doc "follow links below the start URL; true unless the call says false")
  ("subtree_only" :boolean :doc "stay under the start URL's path"))

(define-tool spider (call)
  "zap_spider: start a spider => its scan id."
  (let* ((url (web-url (spider-url call) "url"))
         (children (spider-max-children call)))
    (when (and children (not (and (integerp children) (>= children 0))))
      (fail "max_children is a count, got ~s" children))
    (let ((answer (call-api "spider/action/scan" "url" url "maxChildren" children
                            "recurse" (flag (spider-recurse call)) "subtreeOnly" (only-true (spider-subtree-only call)))))
      (format nil "spider ~a started on ~a; follow it with zap_status kind spider, scan_id ~a"
              (or (text answer "scan") "?") url (or (text answer "scan") "?")))))

;;; --- zap_active_scan ----------------------------------------------------------

(nlk:define-contract active-scan
  (:doc "Start ZAP's active scanner on a URL inside the operator's scope: it attacks the site with injection, traversal and other probes, so it changes and loads the target. Spider the URL first (zap_spider), since ZAP scans what its tree holds. Answers the scan id for zap_status.")
  ("url" :text :required t :doc "the http(s) URL to scan, already in ZAP's tree, inside the section's scope")
  ("recurse" :boolean :default t :doc "scan every node below the URL too; true unless the call says false")
  ("in_scope_only" :boolean :doc "scan only what ZAP's own context scope holds")
  ("scan_policy" :string :doc "the name of a ZAP scan policy to use instead of the default"))

(define-tool active-scan (call)
  "zap_active_scan: start an active scan => its scan id."
  (let* ((url (web-url (active-scan-url call) "url"))
         (answer (call-api "ascan/action/scan" "url" url
                           "recurse" (flag (active-scan-recurse call))
                           "inScopeOnly" (only-true (active-scan-in-scope-only call))
                           "scanPolicyName" (let ((policy (active-scan-scan-policy call)))
                                              (and (stringp policy) (plusp (length (nlk:trimmed policy)))
                                                   (nlk:trimmed policy))))))
    (format nil "active scan ~a started on ~a; follow it with zap_status kind active, scan_id ~a"
            (or (text answer "scan") "?") url (or (text answer "scan") "?"))))

;;; --- zap_status and zap_stop ---------------------------------------------------

(nlk:define-contract status
  (:doc "How far a spider or active scan has got, as a percentage; a finished spider also lists the URLs it found, and the answer says how many records ZAP's passive scanner still has queued.")
  ("kind" :string :required t :options '("spider" "active") :doc "which scanner the scan id belongs to")
  ("scan_id" :integer :required t :doc "the id zap_spider or zap_active_scan answered"))

(define-tool status (call)
  "zap_status: one scan's progress."
  (let* ((spider (equal (status-kind call) "spider"))
         (id (scan-id (status-scan-id call)))
         (percent (or (text (call-api (if spider "spider/view/status" "ascan/view/status") "scanId" id) "status") "?"))
         (queued (or (text (call-api "pscan/view/recordsToScan") "recordsToScan") "?")))
    (with-output-to-string (stream)
      (format stream "~:[active scan~;spider~] ~d: ~a%; passive scanner queue: ~a record~p~%"
              spider id percent queued (if (equal queued "1") 1 2))
      (when (and spider (equal percent "100"))
        (let ((urls (remove-if-not #'stringp (items (call-api "spider/view/results" "scanId" id) "results")))
              (limit (setting :max-urls)))
          (format stream "~d URL~:p found~%" (length urls))
          (loop for url in urls for listed from 0 while (< listed limit)
                do (format stream "  ~a~%" url))
          (when (> (length urls) limit)
            (format stream "... ~d more not listed (the zap section's max_urls, ~d)~%" (- (length urls) limit) limit))))
      (when (equal percent "100")
        (format stream "Read what it found with zap_alerts.~%")))))

(nlk:define-contract stop
  (:doc "Stop a running spider or active scan.")
  ("kind" :string :required t :options '("spider" "active") :doc "which scanner the scan id belongs to")
  ("scan_id" :integer :required t :doc "the id zap_spider or zap_active_scan answered"))

(define-tool stop (call)
  "zap_stop: stop one scan."
  (let ((spider (equal (stop-kind call) "spider"))
        (id (scan-id (stop-scan-id call))))
    (format nil "~:[active scan~;spider~] ~d: stop ~a" spider id
            (ok-text (call-api (if spider "spider/action/stop" "ascan/action/stop") "scanId" id)))))

;;; --- zap_alerts ---------------------------------------------------------------

(defparameter +risks+ '("High" "Medium" "Low" "Informational")
  "ZAP's alert risks, worst first.")

(nlk:define-contract alerts
  (:doc "The alerts ZAP has raised, grouped: each kind of alert once, worst risk first, with how many places it was found, the first of them, the parameter, the CWE and the fix. Evidence and attack strings are not shown; they stay in ZAP and in zap_report.")
  ("base_url" :string :doc "only alerts on URLs starting with this, e.g. https://app.example.com")
  ("risk" :string :options '("informational" "low" "medium" "high")
   :doc "only alerts of this risk and worse; every alert when omitted"))

(define-tool alerts (call)
  "zap_alerts: ZAP's alerts, grouped by kind, worst first."
  (let* ((base (let ((value (alerts-base-url call))) (and (stringp value) (plusp (length (nlk:trimmed value))) (nlk:trimmed value))))
         (floor (let ((risk (alerts-risk call)))
                  (if risk (position risk +risks+ :test #'string-equal) 3)))
         (limit (setting :max-alerts))
         (raw (items (call-api "core/view/alerts" "baseurl" base "start" 0 "count" (setting :max-alert-instances)) "alerts"))
         (groups '()))
    (dolist (alert raw)
      (let* ((risk (or (text alert "risk") "Informational"))
             (rank (or (position risk +risks+ :test #'string-equal) 3)))
        (when (<= rank floor)
          (let* ((key (list (or (text alert "pluginId") "?") (or (text alert "alert") (text alert "name") "?") rank))
                 (group (assoc key groups :test #'equal)))
            (unless group
              (setf group (list key :alert alert :places '()))
              (push group groups))
            (pushnew (format nil "~a~@[ [~a]~]" (or (text alert "url") "?") (text alert "param"))
                     (getf (cdr group) :places) :test #'string=)))))
    (setf groups (stable-sort (nreverse groups) #'< :key (lambda (group) (third (car group)))))
    (with-output-to-string (stream)
      (format stream "~d alert kind~:p in ~d instance~:p~@[ under ~a~]"
              (length groups) (count-if (lambda (alert) (<= (or (position (or (text alert "risk") "Informational") +risks+ :test #'string-equal) 3) floor)) raw)
              base)
      (let ((by (loop for risk in +risks+ for rank from 0
                      for count = (count rank groups :key (lambda (group) (third (car group))))
                      when (plusp count) collect (format nil "~a ~d" risk count))))
        (when by (format stream ": ~{~a~^, ~}" by)))
      (terpri stream)
      (when (= (length raw) (setting :max-alert-instances))
        (format stream "(read the first ~d instances, the zap section's max_alert_instances; narrow with base_url or risk)~%"
                (setting :max-alert-instances)))
      (loop for group in groups for listed from 0 while (< listed limit)
            do (let* ((alert (getf (cdr group) :alert))
                      (places (reverse (getf (cdr group) :places))))
                 (format stream "  ~:@(~a~) ~a (confidence ~a~@[, CWE-~a~]~@[, plugin ~a~]) - ~d place~:p: ~{~a~^, ~}~@[ ...~]~%"
                         (nth (third (car group)) +risks+)
                         (second (car group))
                         (or (text alert "confidence") "?")
                         (let ((cwe (text alert "cweid"))) (and cwe (string/= cwe "0") (string/= cwe "-1") cwe))
                         (text alert "pluginId")
                         (length places)
                         (subseq places 0 (min 3 (length places)))
                         (> (length places) 3))
                 (let ((fix (text alert "solution")))
                   (when fix (format stream "    Fix: ~a~%" (nlk:clip fix 240))))))
      (when (> (length groups) limit)
        (format stream "... ~d more alert kind~:p not listed (the zap section's max_alerts, ~d)~%"
                (- (length groups) limit) limit)))))

;;; --- zap_report ---------------------------------------------------------------

(nlk:define-contract report
  (:doc "Export ZAP's full report of everything it holds (every alert with its evidence) to a file, for the operator to read or hand on.")
  ("format" :string :slot report-format :options '("html" "json" "xml" "md") :default "html" :doc "the report format; html unless named")
  ("output" :text :required t :doc "the absolute path of the file to write")
  ("overwrite" :boolean :doc "replace output when it already exists"))

(define-tool report (call)
  "zap_report: write ZAP's report to a file => where, and how big."
  (let* ((format (or (report-report-format call) "html"))
         (output (nlk:trimmed (report-output call))))
    (unless (and (plusp (length output)) (char= #\/ (char output 0)))
      (fail "output must be an absolute path, got ~s" output))
    (when (or (char= #\/ (char output (1- (length output)))) (uiop:directory-exists-p output))
      (fail "output ~a is a folder: name the file to write, e.g. ~a/zap-report.html" output (string-right-trim "/" output)))
    (when (and (probe-file output) (not (eq (report-overwrite call) t)))
      (fail "~a already exists: pass overwrite true to replace it, or name another file" output))
    (unless (uiop:directory-exists-p (uiop:pathname-directory-pathname output))
      (fail "the folder of ~a does not exist" output))
    (let ((body (fetch-document (format nil "core/other/~areport" format))))
      (with-open-file (stream output :direction :output :if-exists :supersede :external-format :utf-8)
        (write-string body stream))
      (format nil "wrote ZAP's ~a report to ~a (~d characters). It carries each alert's evidence, which can quote tokens or passwords from the target: keep it private."
              format output (length body)))))
