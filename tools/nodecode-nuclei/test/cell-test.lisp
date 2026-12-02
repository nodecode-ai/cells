;;;; cell-test.lisp --- the nuclei cell against a stubbed Nuclei CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test installs Nuclei, loads a template or touches the network: every
;;;; run goes through NODECODE-NUCLEI::*RUN*, a stub that records the command
;;;; line it was handed and answers the JSON lines the test chose. Under test:
;;;; the scope that decides which targets a call may reach, the argv, and the
;;;; findings read out of -jsonl.

(in-package #:nodecode.test)

(define-test-slice "nuclei" "NUCLEI-CELL-" :start nodecode-nuclei:start-cell)

(define-cell-lifecycle-tests "nuclei"
  (:help :nuclei)
  (:command "nuclei")
  (:running
   (is (equal '("nuclei") (nodecode-nuclei::setting :command)) "the section's default command is Nuclei on PATH")
   (is (null (nodecode-nuclei::setting :scope)) "the scope is empty until the operator sets it")
   (is (nle::find-tool "nuclei_scan") "the scan tool is registered")
   (is (nle::find-tool "nuclei_templates") "and the template list"))
  (:stopped
   (is (null (nle::find-tool "nuclei_scan")) "and stop takes them back"))
  (:refused ("command" 5)
            ("scope" 5)
            ("rate_limit" 0)
            ("concurrency" 0)
            ("max_findings" 0)))

(defvar *nuclei-calls* nil
  "The command lines the stub was handed, newest first.")

(defmacro with-nuclei-cli ((&key (out "") (err "") (status 0)
                                 (start '(nuclei-start "scope" (vector "app.example.com" "*.staging.example.com" "192.0.2.0/24" "10.1.2.3"))))
                           &body body)
  "BODY with the cell started by START (a scope by default) and every Nuclei
run answered by a stub that records the argv."
  `(let* ((*nuclei-calls* nil)
          (nodecode-nuclei::*run* (lambda (argv)
                                    (push argv *nuclei-calls*)
                                    (values ,out ,err ,status))))
     (with-cell-stop (,start)
       ,@body)))

(defun nuclei-call (name arguments)
  "NAME called the way the model calls it, as the text the model reads back."
  (nle::message-content (execute-wire-call "nuclei-call" name arguments)))

(defparameter +nuclei-contained+ '("-jsonl" "-silent" "-nc" "-duc" "-or" "-ot" "-ept=code,file,headless,javascript" "-ni")
  "The flags every run carries.")

;;; --- the scope ---------------------------------------------------------------

(deftest nuclei-cell-an-empty-scope-refuses-every-target ()
  (with-nuclei-cli (:start (nuclei-start))
    (let ((answer (nuclei-call "nuclei_scan" "{\"targets\": [\"https://app.example.com\"]}")))
      (is (search "scope is empty" answer) "the refusal says why")
      (is (search "operator" answer) "and who can change it")
      (is (null *nuclei-calls*) "and Nuclei never ran"))))

(deftest nuclei-cell-the-scope-decides-which-targets-a-call-reaches ()
  (with-nuclei-cli ()
    (flet ((refused (target)
             (let ((answer (nuclei-call "nuclei_scan" (format nil "{\"targets\": [~s]}" target))))
               (and (or (search "outside" answer) (search "not a plain" answer)) t))))
      (is (not (refused "https://app.example.com/login")) "a scoped host, as a URL")
      (is (not (refused "app.example.com:8443")) "or host:port")
      (is (not (refused "https://APP.example.com.")) "case and a trailing dot do not hide the host")
      (is (refused "https://user:pw@app.example.com") "userinfo is refused, so the host checked is the host reached")
      (is (not (refused "https://api.staging.example.com")) "a wildcard covers a subdomain")
      (is (refused "https://staging.example.com") "but not the apex it is under")
      (is (refused "https://evilstaging.example.com") "nor a name that only ends the same way")
      (is (refused "https://app.example.com.evil.test") "nor a name that only starts the same way")
      (is (not (refused "http://192.0.2.77")) "an address inside a scoped block")
      (is (refused "http://192.0.3.1") "but not outside it")
      (is (not (refused "http://10.1.2.3:8080")) "a private address the scope names")
      (is (refused "http://10.1.2.4") "but not its neighbour")
      (is (refused "http://127.0.0.1") "nor loopback")
      (is (refused "http://localhost:3000") "nor localhost")
      (is (refused "http://[::1]:8080") "nor IPv6 loopback")
      (is (refused "https://example.org") "a host the scope never names is refused"))))

(deftest nuclei-cell-a-wildcard-never-reaches-an-internal-address ()
  (is (nodecode-nuclei::internal-p "169.254.169.254") "the metadata address is internal")
  (is (nodecode-nuclei::internal-p "fd00::1") "unique-local IPv6 is internal")
  (is (nodecode-nuclei::internal-p "db.internal") "and so is an .internal name")
  (is (not (nodecode-nuclei::internal-p "192.0.2.1")) "a public address is not")
  (is (not (nodecode-nuclei::entry-matches-p "*.internal" "db.internal")) "a wildcard does not reach one"))

;;; --- the command line --------------------------------------------------------

(deftest nuclei-cell-a-scan-is-contained-and-narrowed ()
  (with-nuclei-cli ()
    (nuclei-call "nuclei_scan" "{\"targets\": [\"https://app.example.com\"]}")
    (is (equal (append '("nuclei" "-u=https://app.example.com") +nuclei-contained+
                       '("-lna" "-etags=dos,intrusive" "-rl=50" "-c=10"))
               (first *nuclei-calls*)) "no interaction server, no raw bodies, no local network, the section's exclusions and ceilings")
    (nuclei-call "nuclei_scan" "{\"targets\": [\"https://app.example.com\", \"api.staging.example.com\"], \"templates\": [\"http/cves/2024/\"], \"tags\": [\"cve\", \"panel\"], \"exclude_tags\": [\"dos\", \"wordpress\"], \"template_ids\": [\"git-config\"], \"exclude_ids\": [\"tech-detect\"], \"severity\": [\"High\", \"critical\"], \"exclude_severity\": [\"info\"], \"protocol_types\": [\"http\"], \"automatic_scan\": false, \"follow_redirects\": true, \"rate_limit\": 10, \"concurrency\": 2, \"timeout\": 5, \"retries\": 0}")
    (is (equal (append '("nuclei" "-u=https://app.example.com" "-u=api.staging.example.com") +nuclei-contained+
                       '("-lna" "-t=http/cves/2024/" "-tags=cve,panel" "-etags=dos,intrusive,wordpress"
                         "-id=git-config" "-eid=tech-detect" "-s=high,critical" "-es=info" "-pt=http"
                         "-fhr" "-rl=10" "-c=2" "-timeout=5" "-retries=0"))
               (first *nuclei-calls*)) "every filter rides its flag as one argument, and the section's exclusions stay")
    (nuclei-call "nuclei_scan" "{\"targets\": [\"http://10.1.2.3\"]}")
    (is (not (member "-lna" (first *nuclei-calls*) :test #'equal)) "a private target the operator scoped is reached")))

(deftest nuclei-cell-ceilings-and-containment-are-the-operator-s ()
  (with-nuclei-cli ()
    (is (search "ceiling of 50" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"rate_limit\": 500}")) "a call cannot raise the rate")
    (is (search "ceiling of 10" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"concurrency\": 50}")) "nor the concurrency")
    (is (search "never run" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"templates\": [\"https://evil.test/t.yaml\"]}")) "a remote template is refused")
    (is (search ".." (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"templates\": [\"../../etc\"]}")) "and a path that climbs out of the tree")
    (is (search "none of them" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"protocol_types\": [\"code\"]}")) "code templates are not a type a call may choose")
    (is (search "dash" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"tags\": [\"-code\"]}")) "a value that opens with a dash is refused")
    (is (search "Name: value" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"headers\": [\"nocolon\"]}")) "a header needs its colon")
    (is (null *nuclei-calls*) "and Nuclei never ran"))
  (with-nuclei-cli (:start (nuclei-start "scope" (vector "app.example.com") "interactsh" t "exclude_tags" (vector)))
    (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"]}")
    (is (not (member "-ni" (first *nuclei-calls*) :test #'equal)) "the operator may allow the interaction servers")
    (is (notany (lambda (word) (eql 0 (search "-etags" word))) (first *nuclei-calls*)) "and clear the exclusions")))

(deftest nuclei-cell-header-values-never-reach-the-answer ()
  (with-nuclei-cli (:err "could not connect with Authorization: Bearer tok-visible-7781")
    (let ((answer (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"headers\": [\"Authorization: Bearer tok-visible-7781\", \"Cookie: sid=abc123def\", \"X-Token: q7z\", \"Host: app.example.com\"]}")))
      (is (null (search "q7z" answer)) "a value too short to scrub is still masked where the command is shown")
      (is (search "-H=Host: app.example.com" answer) "while a Host value is shown and never scrubbed out of the answer")
      (is (member "-H=Authorization: Bearer tok-visible-7781" (first *nuclei-calls*) :test #'equal) "Nuclei gets the header")
      (is (null (search "tok-visible-7781" answer)) "the answer never carries its value, in the command or in stderr")
      (is (null (search "abc123def" answer)) "nor a cookie's")
      (is (search "[redacted]" answer) "it says what it hid"))))

;;; --- the findings ------------------------------------------------------------

(defparameter *nuclei-lines*
  (format nil "~{~a~%~}"
          (mapcar (lambda (line) (substitute #\" #\' line))
                  '("{'template-id':'tech-detect','info':{'name':'Wappalyzer Technology Detection','severity':'info','tags':['tech']},'host':'app.example.com','matched-at':'https://app.example.com','matcher-name':'nginx','extracted-results':['nginx/1.25.3'],'curl-command':'curl -H Cookie: CURL-MARKER'}"
                    "{'template-id':'CVE-2021-41773','info':{'name':'Apache 2.4.49 - Path Traversal','severity':'critical','tags':['cve','lfi']},'host':'app.example.com','matched-at':'https://app.example.com/cgi-bin/.%2e/etc/passwd','request':'GET REQUEST-MARKER'}"
                    "[INF] a log line"
                    "{'template-id':'aws-access-key','info':{'name':'AWS Access Key ID','severity':'high','tags':['exposure','token','aws']},'host':'api.staging.example.com','matched-at':'https://api.staging.example.com/config.js','extracted-results':['EXTRACT-MARKER-1','EXTRACT-MARKER-2']}")))
  "Three -jsonl findings: info with an extraction, a critical, and a
credential hunt; one log line between them.")

(deftest nuclei-cell-findings-are-read-worst-first ()
  (with-nuclei-cli (:out *nuclei-lines*)
    (let ((answer (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\", \"api.staging.example.com\"]}")))
      (is (search "3 findings on 2 hosts: CRITICAL 1, HIGH 1, INFO 1" answer) "a count by severity")
      (is (< (search "CVE-2021-41773" answer) (search "aws-access-key" answer) (search "tech-detect" answer)) "worst first")
      (is (search "CRITICAL CVE-2021-41773 (Apache 2.4.49 - Path Traversal) at https://app.example.com/cgi-bin/.%2e/etc/passwd" answer) "a finding is its severity, template, name and where it matched")
      (is (search "INFO tech-detect (Wappalyzer Technology Detection) at https://app.example.com [nginx] extracted: nginx/1.25.3" answer) "with the matcher and what it extracted")
      (is (search "2 extracted values not shown" answer) "a credential hunt's extractions are counted")
      (is (null (search "EXTRACT-MARKER" answer)) "never shown")
      (is (null (search "CURL-MARKER" answer)) "the curl command, which carries headers, is dropped")
      (is (null (search "REQUEST-MARKER" answer)) "and so is a raw request")))
  (with-nuclei-cli (:out *nuclei-lines* :start (nuclei-start "scope" (vector "app.example.com" "*.staging.example.com") "max_findings" 1))
    (is (search "2 more findings not listed" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"]}")) "past max_findings the rest are counted")))

;;; --- templates, the command, the manual ------------------------------------

(deftest nuclei-cell-templates-are-listed-under-a-filter ()
  (with-nuclei-cli (:out (format nil "http/cves/2021/CVE-2021-41773.yaml~%http/cves/2021/CVE-2021-42013.yaml~%"))
    (is (search "needs a filter" (nuclei-call "nuclei_templates" "{}")) "the whole tree is not listed")
    (let ((answer (nuclei-call "nuclei_templates" "{\"tags\": [\"apache\"], \"severity\": [\"critical\"]}")))
      (is (equal '("nuclei" "-tl" "-silent" "-nc" "-duc" "-ept=code,file,headless,javascript" "-tags=apache" "-s=critical") (first *nuclei-calls*)) "nuclei -tl under the filters, no target, no local-code types")
      (is (search "2 templates" answer) "counted")
      (is (search "CVE-2021-42013.yaml" answer) "and listed"))))

(deftest nuclei-cell-the-command-reports-and-updates ()
  (with-nuclei-cli (:err (format nil "[INF] Nuclei Engine Version: v3.11.1~%[INF] Nuclei Config Directory: /home/someone/.config/nuclei~%"))
    (let ((answer (nodecode-nuclei::run-command "" nil)))
      (is (search "v3.11.1" answer) "the version")
      (is (null (search "/home/" answer)) "without the folders"))
    (nodecode-nuclei::run-command "update" nil)
    (is (equal '("nuclei" "-ut" "-silent" "-nc") (first *nuclei-calls*)) "update fetches the templates")
    (is (search "takes nothing" (nodecode-nuclei::run-command "frobnicate" nil)) "a word it does not know is told what it takes")))

(deftest nuclei-cell-a-cli-that-is-not-installed-answers-words ()
  (with-nuclei-cli ()
    (multiple-value-bind (out err status)
        (nodecode-nuclei::run-cli '("nuclei-not-installed-in-this-image" "-version"))
      (declare (ignore out))
      (is (eql 127 status) "a shell's answer for a command it cannot find")
      (is (search "Install Nuclei" err) "names the install"))))

(deftest nuclei-cell-the-manual-says-scope-and-secrets ()
  (with-nuclei-cli ()
    (let ((text (cddr (assoc :nuclei nle::*help-topics*))))
      (is (search "nuclei_scan" text) "the tools are named")
      (is (search "scope" text) "the scope rule")
      (is (search "authorized" text) "and whose targets")
      (is (search "never paste a found secret" text) "and the secret rule"))))

;;; --- review hardening ---------------------------------------------------------

(deftest nuclei-cell-a-target-is-one-host-never-a-network ()
  (with-nuclei-cli ()
    (is (search "comma" (nuclei-call "nuclei_scan" "{\"targets\": [\"api.staging.example.com,10.9.9.9\"]}")) "a comma cannot smuggle a second target past the scope")
    (is (search "whole network" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com/24\"]}")) "nor host/NN a network")
    (is (search "autonomous system" (nuclei-call "nuclei_scan" "{\"targets\": [\"AS13335\"]}")) "nor an AS number its networks")
    (is (search "http:// or https://" (nuclei-call "nuclei_scan" "{\"targets\": [\"ftp://app.example.com\"]}")) "a target URL is http or https")
    (is (search "may not mix" (nuclei-call "nuclei_scan" "{\"targets\": [\"http://10.1.2.3\", \"app.example.com\"]}")) "a private target never rides with a public one, so -lna stays on")
    (is (search "comma" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"templates\": [\"http/a.yaml,http/b.yaml\"]}")) "a template path holds no comma")
    (is (search "line break" (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"], \"headers\": [\"X-A: 1\\r\\nX-B: 2\"]}")) "a header is one line")
    (is (null *nuclei-calls*) "and Nuclei never ran")
    (nuclei-call "nuclei_scan" "{\"targets\": [\"https://app.example.com\"], \"follow_redirects\": true}")
    (is (member "-fhr" (first *nuclei-calls*) :test #'equal) "redirects are followed on the same host")
    (is (not (member "-fr" (first *nuclei-calls*) :test #'equal)) "and never to another")))

(deftest nuclei-cell-the-scope-reads-a-host-the-way-a-client-does ()
  (is (null (nodecode-nuclei::url-host "https://app.example.com\\@evil.test/")) "a backslash is refused")
  (is (null (nodecode-nuclei::url-host "https://user:pw@app.example.com/")) "and so is userinfo")
  (is (equal "app.example.com" (nodecode-nuclei::url-host "app.example.com/x://y")) "a :// later in the path is no scheme")
  (is (equal "app.example.com" (nodecode-nuclei::url-host "https://app.example.com/a b")) "a space in the path is left to the tool")
  (is (null (nodecode-nuclei::url-host "https://app example.com/")) "but not in the host")
  (is (null (nodecode-nuclei::url-host "https://app.example.com:99999/")) "a port past 65535 is refused")
  (is (not (nodecode-nuclei::entry-matches-p "10.0.0.0/0" "8.8.8.8")) "a /0 block matches nothing")
  (is (not (nodecode-nuclei::entry-matches-p "10.0.0.0/8junk" "10.1.1.1")) "nor a block with junk after its mask")
  (is (nodecode-nuclei::entry-matches-p "2001:db8::/32" "2001:db8:0:0:0:0:0:7") "an IPv6 block matches an address in any spelling")
  (dolist (host '("0:0:0:0:0:0:0:1" "::ffff:127.0.0.1" "::ffff:7f00:1" "64:ff9b::a00:1" "fe80::1%eth0" "ff02::1" "::"))
    (is (nodecode-nuclei::internal-p host) (format nil "~a is internal" host))))

(deftest nuclei-cell-tags-written-as-one-string-still-quiet-a-credential-hunt ()
  (with-nuclei-cli (:out (format nil "~a~%" (substitute #\" #\' "{'template-id':'dotenv','info':{'name':'Env File','severity':'high','tags':'exposure,token'},'host':'app.example.com','matched-at':'https://app.example.com/.env','extracted-results':['EXTRACT-MARKER-3']}")))
    (let ((answer (nuclei-call "nuclei_scan" "{\"targets\": [\"app.example.com\"]}")))
      (is (search "dotenv" answer) "the finding is read")
      (is (null (search "EXTRACT-MARKER-3" answer)) "and what it extracted stays out"))))

(deftest nuclei-cell-scrub-ends-when-a-secret-is-inside-the-mark ()
  (is (equal "x [redacted] y" (nodecode-nuclei::scrub "x redacted y" '("redacted"))) "a secret that is the mark itself is replaced once")
  (is (equal "x r[redacted]ted" (nodecode-nuclei::scrub "x redacted" '("edac"))) "and one inside it does not loop"))
