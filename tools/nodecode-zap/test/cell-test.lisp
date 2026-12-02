;;;; cell-test.lisp --- the zap cell against a stubbed ZAP API.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test runs ZAP or touches the network: NLK:HTTP is stubbed to answer
;;;; by URL, and records every request with its headers. Under test: the
;;;; scope, the URLs and parameters each tool sends, that the API key rides
;;;; only its header and never reaches an answer, and how alerts are read.

(in-package #:nodecode.test)

(define-test-slice "zap" "ZAP-CELL-" :start nodecode-zap:start-cell)

(define-cell-lifecycle-tests "zap"
  (:help :zap)
  (:command "zap")
  (:running
   (is (equal "http://127.0.0.1:8080" (nodecode-zap::setting :base-url)) "ZAP's default address")
   (is (null (nodecode-zap::setting :scope)) "the scope is empty until the operator sets it")
   (is (nle::find-tool "zap_spider") "the tools are registered")
   (is (nle::find-tool "zap_report") "the report too"))
  (:stopped
   (is (null (nle::find-tool "zap_spider")) "and stop takes them back"))
  (:refused ("scope" 5)
            ("timeout" 0)
            ("max_alerts" 0)))

(defparameter +zap-key+ "zap-test-key-5521"
  "The API key the tests start the cell with.")

(defvar *zap-requests* nil
  "(URL HEADERS) of every request the stub saw, newest first.")

(defmacro with-zap ((&key (start `(zap-start "api_key" +zap-key+ "scope" (vector "app.example.com" "*.example.org"))))
                    routes &body body)
  "BODY with the cell started by START and NLK:HTTP answering by URL: ROUTES
are (FRAGMENT FORM), tried in order, FORM answering (values TEXT STATUS)."
  `(let ((*zap-requests* nil))
     (with-stubbed-fdefinition (nlk:http (method url &rest options)
                                 (push (list url (getf options :headers)) *zap-requests*)
                                 (cond ,@(loop for (fragment form) in routes
                                               collect `((search ,fragment url) ,form))
                                       (t (values "{\"code\":\"no_route\",\"message\":\"unexpected\"}" 404))))
       (with-cell-stop (,start)
         ,@body))))

(defun zap-call (name arguments)
  "NAME called the way the model calls it, as the text it reads back."
  (nle::message-content (execute-wire-call "zap-call" name arguments)))

(defun zap-json (text)
  "TEXT with single quotes turned double."
  (substitute #\" #\' text))

;;; --- the key ---------------------------------------------------------------

(deftest zap-cell-the-key-rides-its-header-only ()
  (with-zap () (("core/view/version" (values "{\"version\":\"2.16.1\"}" 200)))
    (let ((answer (zap-call "zap_version" "{}")))
      (is (search "ZAP 2.16.1" answer) "the version")
      (destructuring-bind (url headers) (first *zap-requests*)
        (is (equal "http://127.0.0.1:8080/JSON/core/view/version/" url) "the JSON API path")
        (is (null (search +zap-key+ url)) "the key is not in the URL")
        (is (equal +zap-key+ (cdr (assoc "X-ZAP-API-Key" headers :test #'equal))) "it rides X-ZAP-API-Key"))
      (is (null (search +zap-key+ answer)) "and never the answer"))))

(deftest zap-cell-an-echoed-key-is-scrubbed-from-every-answer ()
  (with-zap () (("core/view/version" (values (format nil "{\"code\":\"bad_api_key\",\"message\":\"key ~a rejected\"}" +zap-key+) 400))
                ("spider/action/scan" (values (format nil "{\"scan\":\"~a\"}" +zap-key+) 200)))
    (let ((answer (zap-call "zap_version" "{}")))
      (is (search "bad_api_key" answer) "ZAP's refusal is said")
      (is (search "api_key_env" answer) "with where the key goes")
      (is (null (search +zap-key+ answer)) "and the key it echoed is scrubbed")
      (is (search "[redacted]" answer) "visibly"))
    (is (null (search +zap-key+ (zap-call "zap_spider" "{\"url\": \"https://app.example.com/\"}"))) "even out of a success")
    (is (null (search +zap-key+ (nodecode-zap::run-command "" nil))) "and out of /zap")))

(deftest zap-cell-a-cleartext-key-never-leaves-the-machine ()
  (with-zap (:start (zap-start "api_key" +zap-key+ "base_url" "http://zap.example.net:8080"))
      (("core/view/version" (values "{\"version\":\"2.16.1\"}" 200)))
    (is (search "never sent in clear" (zap-call "zap_version" "{}")) "http to another host is refused")
    (is (null *zap-requests*) "before any request"))
  (with-zap (:start (zap-start "api_key" +zap-key+ "base_url" "https://zap.example.net/"))
      (("core/view/version" (values "{\"version\":\"2.16.1\"}" 200)))
    (zap-call "zap_version" "{}")
    (is (equal "https://zap.example.net/JSON/core/view/version/" (first (first *zap-requests*))) "https is fine"))
  (with-zap (:start (zap-start "api_key" +zap-key+ "base_url" "http://localhost:8090"))
      (("core/view/version" (values "{\"version\":\"2.16.1\"}" 200)))
    (is (search "2.16.1" (zap-call "zap_version" "{}")) "and so is loopback")))

(deftest zap-cell-an-unreachable-zap-is-words ()
  (with-stubbed-fdefinition (nlk:http (method url &rest options)

                              (error "connection refused (~a)" +zap-key+))
    (with-cell-stop ((zap-start "api_key" +zap-key+))
      (let ((answer (zap-call "zap_version" "{}")))
        (is (search "did not answer" answer) "the failure is said")
        (is (search "wrong or missing key" answer) "with the likeliest cause")
        (is (search "-daemon" answer) "with how ZAP should run")
        (is (null (search +zap-key+ answer)) "and no key")))))

;;; --- scope and the scans ---------------------------------------------------

(deftest zap-cell-a-spider-and-a-scan-reach-only-the-scope ()
  (with-zap (:start (zap-start "api_key" +zap-key+)) ()
    (is (search "scope is empty" (zap-call "zap_spider" "{\"url\": \"https://app.example.com/\"}")) "an empty scope refuses")
    (is (null *zap-requests*) "before any request"))
  (with-zap () ()
    (is (search "outside" (zap-call "zap_spider" "{\"url\": \"https://other.example.com/\"}")) "a host outside is refused")
    (is (search "outside" (zap-call "zap_active_scan" "{\"url\": \"http://169.254.169.254/latest/\"}")) "and the metadata address")
    (is (search "http" (zap-call "zap_spider" "{\"url\": \"ftp://app.example.com/\"}")) "only web URLs")
    (is (null *zap-requests*) "and nothing reached ZAP")))

(deftest zap-cell-the-scans-send-their-parameters ()
  (with-zap () (("spider/action/scan" (values "{\"scan\":\"3\"}" 200))
                ("ascan/action/scan" (values "{\"scan\":\"7\"}" 200)))
    (let ((answer (zap-call "zap_spider" "{\"url\": \"https://app.example.com/a b?x=1&y=é\", \"max_children\": 5, \"recurse\": false, \"subtree_only\": true}")))
      (is (equal "http://127.0.0.1:8080/JSON/spider/action/scan/?url=https%3A%2F%2Fapp.example.com%2Fa%20b%3Fx%3D1%26y%3D%C3%A9&maxChildren=5&recurse=false&subtreeOnly=true"
                 (first (first *zap-requests*))) "every parameter is percent-encoded, UTF-8 included")
      (is (search "spider 3 started" answer) "the scan id is answered")
      (is (search "scan_id 3" answer) "with how to follow it"))
    (zap-call "zap_active_scan" "{\"url\": \"https://shop.example.org/\", \"scan_policy\": \"Light\"}")
    (is (equal "http://127.0.0.1:8080/JSON/ascan/action/scan/?url=https%3A%2F%2Fshop.example.org%2F&recurse=true&scanPolicyName=Light"
               (first (first *zap-requests*))) "an active scan under a scoped wildcard, its policy named")))

(deftest zap-cell-status-and-stop ()
  (with-zap () (("spider/view/status" (values "{\"status\":\"100\"}" 200))
                ("ascan/view/status" (values "{\"status\":\"42\"}" 200))
                ("pscan/view/recordsToScan" (values "{\"recordsToScan\":\"1\"}" 200))
                ("spider/view/results" (values (zap-json "{'results':['https://app.example.com/','https://app.example.com/login','https://app.example.com/about']}") 200))
                ("ascan/action/stop" (values "{\"Result\":\"OK\"}" 200)))
    (let ((answer (zap-call "zap_status" "{\"kind\": \"spider\", \"scan_id\": 3}")))
      (is (search "spider 3: 100%; passive scanner queue: 1 record" answer) "the percentage and the passive queue")
      (is (search "3 URLs found" answer) "a finished spider counts its URLs")
      (is (search "https://app.example.com/login" answer) "and lists them")
      (is (search "zap_alerts" answer) "and points at the alerts"))
    (is (search "active scan 7: 42%" (zap-call "zap_status" "{\"kind\": \"active\", \"scan_id\": 7}")) "an active scan's progress")
    (is (search "active scan 7: stop OK" (zap-call "zap_stop" "{\"kind\": \"active\", \"scan_id\": 7}")) "stop")
    (is (search "scanId=7" (first (first *zap-requests*))) "names the scan")
    (is (search "scan_id" (zap-call "zap_stop" "{\"kind\": \"active\", \"scan_id\": -1}")) "a negative id is refused"))
  (with-zap (:start (zap-start "api_key" +zap-key+ "max_urls" 1))
      (("spider/view/status" (values "{\"status\":\"100\"}" 200))
       ("pscan/view/recordsToScan" (values "{\"recordsToScan\":\"0\"}" 200))
       ("spider/view/results" (values (zap-json "{'results':['https://a.test/','https://a.test/b','https://a.test/c']}") 200)))
    (is (search "2 more not listed" (zap-call "zap_status" "{\"kind\": \"spider\", \"scan_id\": 3}")) "past max_urls the rest are counted")))

;;; --- alerts and the report -------------------------------------------------

(defparameter *zap-alerts*
  (zap-json "{'alerts':[
 {'pluginId':'10038','alert':'Content Security Policy (CSP) Header Not Set','risk':'Medium','confidence':'High','url':'https://app.example.com/','param':'','cweid':'693','solution':'Set the Content-Security-Policy header.','evidence':''},
 {'pluginId':'40018','alert':'SQL Injection','risk':'High','confidence':'Medium','url':'https://app.example.com/search','param':'q','cweid':'89','solution':'Use parameterized queries.','evidence':'EVIDENCE-MARKER','attack':'ATTACK-MARKER'},
 {'pluginId':'10038','alert':'Content Security Policy (CSP) Header Not Set','risk':'Medium','confidence':'High','url':'https://app.example.com/login','param':'','cweid':'693','solution':'Set the Content-Security-Policy header.'},
 {'pluginId':'10096','alert':'Timestamp Disclosure','risk':'Informational','confidence':'Low','url':'https://app.example.com/app.js','param':'','cweid':'-1','other':'OTHER-MARKER'}]}")
  "Four alert instances: one high, a medium found twice, one informational.")

(deftest zap-cell-alerts-are-grouped-worst-first-without-evidence ()
  (with-zap () (("core/view/alerts" (values *zap-alerts* 200)))
    (let ((answer (zap-call "zap_alerts" "{\"base_url\": \"https://app.example.com\"}")))
      (is (search "baseurl=https%3A%2F%2Fapp.example.com&start=0&count=5000" (first (first *zap-requests*))) "the alerts under base_url, up to max_alert_instances")
      (is (search "3 alert kinds in 4 instances under https://app.example.com: High 1, Medium 1, Informational 1" answer) "kinds, instances and risks are counted")
      (is (< (search "SQL Injection" answer) (search "Content Security Policy" answer) (search "Timestamp" answer)) "worst first")
      (is (search "HIGH SQL Injection (confidence Medium, CWE-89, plugin 40018) - 1 place: https://app.example.com/search [q]" answer) "an alert names its risk, confidence, CWE, plugin, place and parameter")
      (is (search "MEDIUM Content Security Policy (CSP) Header Not Set (confidence High, CWE-693, plugin 10038) - 2 places: https://app.example.com/, https://app.example.com/login" answer) "a kind found twice is one line with both places")
      (is (search "Fix: Use parameterized queries." answer) "with its fix")
      (is (search "(confidence Low, plugin 10096)" answer) "a CWE of -1 is no CWE")
      (is (null (search "EVIDENCE-MARKER" answer)) "evidence is never shown")
      (is (null (search "ATTACK-MARKER" answer)) "nor the attack")
      (is (null (search "OTHER-MARKER" answer)) "nor ZAP's other notes"))
    (let ((answer (zap-call "zap_alerts" "{\"risk\": \"medium\"}")))
      (is (search "2 alert kinds" answer) "a risk floor drops what is below it")
      (is (null (search "Timestamp" answer)) "the informational one"))))

(deftest zap-cell-a-report-is-written-to-the-named-file ()
  (let* ((folder (uiop:ensure-directory-pathname
                  (merge-pathnames (format nil "zap-report-~d/" (random 1000000)) (uiop:temporary-directory))))
         (output (uiop:native-namestring (merge-pathnames "report.html" folder))))
    (ensure-directories-exist folder)
    (unwind-protect
         (with-zap () (("/OTHER/core/other/htmlreport/" (values "<html>report</html>" 200))
                       ("/OTHER/core/other/jsonreport/" (values "{\"site\":[]}" 200)))
           (let ((answer (zap-call "zap_report" (format nil "{\"output\": ~s}" output))))
             (is (search "wrote ZAP's html report" answer) "an html report by default")
             (is (equal "<html>report</html>" (uiop:read-file-string output)) "the file holds what ZAP answered")
             (is (search "keep it private" answer) "and the answer says it carries evidence"))
           (is (search "already exists" (zap-call "zap_report" (format nil "{\"output\": ~s}" output))) "an existing file is not replaced unasked")
           (zap-call "zap_report" (format nil "{\"output\": ~s, \"format\": \"json\", \"overwrite\": true}" output))
           (is (equal "{\"site\":[]}" (uiop:read-file-string output)) "json when asked, replacing it")
           (is (search "absolute" (zap-call "zap_report" "{\"output\": \"report.html\"}")) "a relative path is refused"))
      (uiop:delete-directory-tree folder :validate t :if-does-not-exist :ignore))))

(deftest zap-cell-the-manual-says-scope-and-the-key ()
  (with-zap () ()
    (let ((text (cddr (assoc :zap nle::*help-topics*))))
      (is (search "zap_active_scan" text) "the tools are named")
      (is (search "scope" text) "the scope rule")
      (is (search "authorized" text) "whose targets")
      (is (search "never shown" text) "and that the key is never shown"))))

;;; --- review hardening ---------------------------------------------------------

(deftest zap-cell-base-url-is-read-strictly ()
  (with-zap (:start (zap-start "api_key" +zap-key+ "base_url" "HTTP://127.0.0.1:8080/"))
      (("core/view/version" (values "{\"version\":\"2.16.1\"}" 200)))
    (is (search "2.16.1" (zap-call "zap_version" "{}")) "an upper-case scheme is read")
    (is (equal "http://127.0.0.1:8080/JSON/core/view/version/" (first (first *zap-requests*))) "and sent lower-case"))
  (dolist (url '("https://user@zap.example.net" "https://zap.example.net\\x" "https://zap.example.net/?a=1"))
    (with-zap (:start (zap-start "api_key" +zap-key+ "base_url" url))
        (("core/view/version" (values "{\"version\":\"2.16.1\"}" 200)))
      (is (search "not a plain" (zap-call "zap_version" "{}")) (format nil "~a is refused" url))
      (is (null *zap-requests*) "before any request"))))

(deftest zap-cell-a-key-inside-the-mark-is-scrubbed-without-looping ()
  (with-zap (:start (zap-start "api_key" "redacted"))
      (("core/view/version" (values "{\"code\":\"bad_api_key\",\"message\":\"key redacted rejected\"}" 400)))
    (let ((answer (zap-call "zap_version" "{}")))
      (is (search "bad_api_key" answer) "the answer comes back")
      (is (null (search "key redacted" answer)) "with the key replaced"))))

(deftest zap-cell-an-unreachable-zap-without-a-key-says-so ()
  (with-stubbed-fdefinition (nlk:http (method url &rest options)
                              (error "connection refused"))
    (with-cell-stop ((zap-start))
      (is (search "No API key is set" (zap-call "zap_version" "{}")) "the missing key is named plainly"))))

(deftest zap-cell-a-report-is-never-written-over-a-folder ()
  (with-zap () (("OTHER/core/other" (values "<html></html>" 200)))
    (is (search "is a folder" (zap-call "zap_report" (format nil "{\"output\": ~s}" (namestring (uiop:temporary-directory))))) "a folder is not a report file")
    (is (null *zap-requests*) "and ZAP was never asked")))
