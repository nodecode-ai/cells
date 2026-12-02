;;;; cell.lisp --- the primer, the section, the key, the /zap command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "zap": {"base_url": "http://127.0.0.1:8080", "api_key_env": "ZAP_API_KEY",
;;;;           "scope": ["app.example.com"], "timeout": 60, "max_alerts": 100,
;;;;           "max_alert_instances": 5000, "max_urls": 200}
;;;; A vetoed section ("enabled": false) installs nothing. The API key is
;;;; read from the environment variable api_key_env names (or, second, the
;;;; section's api_key) and sent only as the X-ZAP-API-Key header.

(in-package #:nodecode-zap)

(defparameter +primer+
  "OWASP ZAP is available through the nodecode-zap cell: a ZAP daemon the operator runs, driven
through its REST API.
  zap_version      ZAP's version: proves the connection and the API key.
  zap_spider       crawl a site from a URL into ZAP's tree; ZAP's passive scanner reads every
                   response. Answers a scan id.
  zap_active_scan  attack what the tree holds under a URL with ZAP's active rules (injection,
                   traversal, XSS...). It changes and loads the target. Answers a scan id.
  zap_status       a spider's or active scan's percentage; a finished spider lists its URLs.
  zap_stop         stop one.
  zap_alerts       the alerts, grouped by kind, worst first, with places, CWE and fix.
  zap_report       write ZAP's full report (html, json, xml, md) to a file.
A spider or active scan reaches only URLs inside the zap section's scope, which the operator
sets to what they are authorized to test; a URL outside it is refused and you cannot widen it.
Ask the operator before an active scan: it attacks the site. Never point one at production
unless they say so for that target.
How to work: zap_spider the start URL, poll zap_status until 100, then zap_active_scan the same
URL if asked, poll again, then zap_alerts (risk high or medium first), and zap_report for the
operator. An alert's evidence and attack strings are not shown here, since they can quote a
token or a password from the target: they are in the report, which the operator keeps private.
The API key is never shown in any answer. The operator checks the connection with /zap."
  "What (help :zap) answers while the cell runs.")

(defun read-settings (values table)
  "The declared VALUES, plus the key: the environment variable api_key_env
names first, a literal api_key second, NIL when neither holds one."
  (declare (ignore table))
  (let* ((env (nlk:trimmed (or (getf values :api-key-env) "")))
         (literal (nlk:trimmed (or (getf values :api-key) "")))
         (from-env (and (plusp (length env))
                        (let ((value (nle::credential-env env)))
                          (and value (plusp (length (nlk:trimmed value)))
                               (nlk:trimmed value))))))
    (list* :api-key (or from-env (and (plusp (length literal)) literal))
           values)))

(defun run-command (args session-id)
  "One /zap invocation: the connection, the key and ZAP's version."
  (declare (ignore session-id))
  (if (member (string-downcase (nlk:trimmed (or args ""))) '("" "status" "version") :test #'string=)
      (handler-case (version nil)
        (zap-error (condition) (zap-error-detail condition)))
      (format nil "/zap takes nothing, and checks the connection to ZAP; it read ~s" args)))

(nle:define-cell zap
  (:section ("zap")
    (:guide "run ZAP as a daemon (zap.sh -daemon -port 8080 -config api.key=...), put that key in the environment variable api_key_env names (ZAP_API_KEY), and list what you are authorized to test under scope")
    ("base_url" :string :default "http://127.0.0.1:8080"
     :doc "where ZAP's API listens: http:// on a loopback address, or https://")
    ("api_key_env" :env :default "ZAP_API_KEY"
     :doc "the environment variable holding the API key ZAP was started with")
    ("api_key" :secret
     :doc "a key written here instead of named in api_key_env; the environment variable wins")
    ("scope" :list :default '()
     :doc "the hosts (app.example.com), *.domains, addresses and address blocks (192.0.2.0/24, 2001:db8::/32) a spider or active scan may reach; only what you are authorized to test")
    ("timeout" :integer :default 60 :min 1
     :doc "how long one API call may take, in seconds")
    ("max_alerts" :integer :default 100 :min 1
     :doc "how many alert kinds one zap_alerts answer lists")
    ("max_alert_instances" :integer :default 5000 :min 1
     :doc "how many alert instances zap_alerts reads from ZAP before grouping")
    ("max_urls" :integer :default 200 :min 1
     :doc "how many URLs a finished spider's status lists"))
  (:settings #'read-settings)
  (:help :zap
         "zap: OWASP ZAP spider, active scan, alerts and reports, inside the operator's scope - (help :zap)"
         +primer+)
  (:tool "zap_version"
         (no-arguments "ZAP's version, which proves the connection and the API key.")
         #'version)
  (:tool "zap_spider" (nlk:contract 'spider) #'spider)
  (:tool "zap_active_scan" (nlk:contract 'active-scan) #'active-scan)
  (:tool "zap_status" (nlk:contract 'status) #'status)
  (:tool "zap_stop" (nlk:contract 'stop) #'stop)
  (:tool "zap_alerts" (nlk:contract 'alerts) #'alerts)
  (:tool "zap_report" (nlk:contract 'report) #'report)
  (:command "zap" 'run-command
            :description "ZAP: check the connection, the key and the version"
            :session nil))
