;;;; cell-test.lisp --- the subfinder cell against a stubbed subfinder CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test installs subfinder or touches the network: every run goes
;;;; through NODECODE-SUBFINDER::*RUN*, a stub that records the command line
;;;; it was handed and answers the JSON lines the test chose.

(in-package #:nodecode.test)

(define-test-slice "subfinder" "SUBFINDER-CELL-" :start nodecode-subfinder:start-cell)

(define-cell-lifecycle-tests "subfinder"
  (:help :subfinder)
  (:command "subfinder")
  (:running
   (is (equal '("subfinder") (nodecode-subfinder::setting :command)) "the section's default command is subfinder on PATH")
   (is (nle::find-tool "subfinder_enum") "the enumeration tool is registered")
   (is (nle::find-tool "subfinder_sources") "and the source list"))
  (:stopped
   (is (null (nle::find-tool "subfinder_enum")) "and stop takes them back")
   (is (null (nle::find-tool "subfinder_sources"))))
  (:refused ("command" 5)
            ("timeout_seconds" 0)
            ("max_hosts" 0)
            ("rate_limit" -1)))

(defvar *subfinder-calls* nil
  "The command lines the stub was handed, newest first.")

(defmacro with-subfinder-cli ((&key (out "") (err "") (status 0) (start '(subfinder-start))) &body body)
  "BODY with the cell started by START and every subfinder run answered by
a stub that records the argv."
  `(let* ((*subfinder-calls* nil)
          (nodecode-subfinder::*run* (lambda (argv)
                                       (push argv *subfinder-calls*)
                                       (values ,out ,err ,status))))
     (with-cell-stop (,start)
       ,@body)))

(defun subfinder-call (name arguments)
  "NAME called the way the model calls it, as the text the model reads back."
  (nle::message-content (execute-wire-call "subfinder-call" name arguments)))

(defparameter *subfinder-lines*
  (format nil "~{~a~%~}"
          (mapcar (lambda (line) (substitute #\" #\' line))
                  '("{'host':'api.example.com','input':'example.com','sources':['crtsh','hackertarget']}"
                    "not json, a banner line"
                    "{'host':'API.example.com','input':'example.com','sources':['anubis']}"
                    "{'host':'www.example.com','input':'example.com','source':'crtsh'}"
                    "{'host':'mail.example.org','input':'example.org','sources':['crtsh'],'ip':'192.0.2.10'}")))
  "subfinder -json -cs lines, one duplicate host in another case, one line
in the older single-source shape, one resolved.")

(deftest subfinder-cell-enum-builds-its-command-line ()
  (with-subfinder-cli ()
    (subfinder-call "subfinder_enum" "{\"domains\": [\"Example.com\", \"https://bad\"]}")
    (is (null *subfinder-calls*) "a URL is not a domain, and nothing runs")
    (subfinder-call "subfinder_enum" "{\"domains\": [\"Example.com.\", \"example.org\"]}")
    (is (equal '("subfinder" "-d=example.com,example.org" "-json" "-cs" "-silent" "-nc" "-duc")
               (first *subfinder-calls*)) "domains are lowered into one -d, with JSON lines, sources, no banner, no colour, no update check")
    (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com\"], \"sources\": [\"crtsh\"], \"exclude_sources\": [\"github\"], \"all\": true, \"recursive\": false, \"match\": [\"*.dev.example.com\"], \"filter\": [\"www.example.com\"], \"resolve\": true, \"max_time\": 5}")
    (is (equal '("subfinder" "-d=example.com" "-json" "-cs" "-silent" "-nc" "-duc" "-s=crtsh" "-es=github" "-all"
                 "-m=*.dev.example.com" "-f=www.example.com" "-nW" "-oI" "-max-time=5")
               (first *subfinder-calls*)) "every option rides its flag as one argument; a false switch is nothing")))

(deftest subfinder-cell-the-section-shapes-every-run ()
  (with-subfinder-cli (:start (subfinder-start "command" (vector "/opt/pd/subfinder") "rate_limit" 5))
    (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com\"]}")
    (is (equal '("/opt/pd/subfinder" "-d=example.com" "-json" "-cs" "-silent" "-nc" "-duc" "-rl=5")
               (first *subfinder-calls*)) "the command and the rate limit come from the section"))
  (with-subfinder-cli (:start (subfinder-start "provider_config" "/nonexistent/provider-config.yaml"))
    (is (search "does not exist" (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com\"]}")) "a provider config that is not there is said, before anything runs")
    (is (null *subfinder-calls*))))

(deftest subfinder-cell-a-bad-call-is-refused-before-anything-runs ()
  (with-subfinder-cli ()
    (is (search "at least one domain" (subfinder-call "subfinder_enum" "{\"domains\": []}")) "no domain, no run")
    (is (search "not a domain" (subfinder-call "subfinder_enum" "{\"domains\": [\"-h\"]}")) "a flag is not a domain")
    (is (search "not a domain" (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com:8443\"]}")) "nor is a port")
    (is (search "dash" (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com\"], \"sources\": [\"-pc=/etc/passwd\"]}")) "a value that opens with a dash is refused")
    (is (search "1 to 60" (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com\"], \"max_time\": 0}")) "max_time is bounded")
    (is (null *subfinder-calls*) "and subfinder never ran")))

(deftest subfinder-cell-hosts-are-merged-and-counted ()
  (with-subfinder-cli (:out *subfinder-lines*)
    (let ((answer (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com\", \"example.org\"]}")))
      (is (search "3 unique hosts under example.com (2), example.org (1)" answer) "a host found twice counts once")
      (is (search "  api.example.com  [anubis, crtsh, hackertarget]" answer) "with every source that named it")
      (is (search "  www.example.com  [crtsh]" answer) "the older single-source line is read too")
      (is (search "  mail.example.org  192.0.2.10  [crtsh]" answer) "a resolved host carries its address")
      (is (null (search "banner" answer)) "and a line that is not JSON is dropped")))
  (with-subfinder-cli (:out *subfinder-lines* :start (subfinder-start "max_hosts" 1))
    (is (search "2 more hosts not listed" (subfinder-call "subfinder_enum" "{\"domains\": [\"example.com\"]}")) "past max_hosts the rest are counted")))

(deftest subfinder-cell-sources-and-the-command ()
  (with-subfinder-cli (:out (format nil "alienvault *~%crtsh~%"))
    (let ((answer (subfinder-call "subfinder_sources" "{}")))
      (is (equal '("subfinder" "-ls" "-silent" "-nc") (first *subfinder-calls*)) "the list comes from -ls")
      (is (search "crtsh" answer) "and is answered as it came")
      (is (search "API key" answer) "with what the * means")))
  (with-subfinder-cli (:status 127 :err "subfinder could not be run")
    (is (search "exit 127" (nodecode-subfinder::run-command "" nil)) "a missing CLI is said")
    (is (equal '("subfinder" "-version" "-nc") (first *subfinder-calls*)) "the command asks the version"))
  (with-subfinder-cli (:err (format nil "~c[34m[INF]~c[0m Current Version: v2.17.0~%[INF] Subfinder Config Directory: /home/someone/.config/subfinder~%" (code-char 27) (code-char 27)))
    (let ((answer (nodecode-subfinder::run-command "" nil)))
      (is (equal "Current Version: v2.17.0" answer) "the version alone, its colour stripped")
      (is (null (search "/home/" answer)) "and never the folders printed beside it"))
    (is (equal '("subfinder" "-version" "-nc") (first *subfinder-calls*)) "the command asks the version")
    (is (search "takes nothing" (nodecode-subfinder::run-command "update" nil)) "and takes no word")))

(deftest subfinder-cell-a-cli-that-is-not-installed-answers-words ()
  (with-subfinder-cli ()
    (multiple-value-bind (out err status)
        (nodecode-subfinder::run-cli '("subfinder-not-installed-in-this-image" "-version"))
      (declare (ignore out))
      (is (eql 127 status) "a shell's answer for a command it cannot find")
      (is (search "Install subfinder" err) "names the install"))))

(deftest subfinder-cell-the-manual-says-passive-and-authorized ()
  (with-subfinder-cli ()
    (let ((text (cddr (assoc :subfinder nle::*help-topics*))))
      (is (search "subfinder_enum" text) "the tools are named")
      (is (search "passive" text) "the manual says what the scan touches")
      (is (search "authorized" text) "and whose domains it may run on"))))

(deftest subfinder-cell-scrub-ends-when-a-secret-is-inside-the-mark ()
  (is (equal "x [redacted] y" (nodecode-subfinder::scrub "x redacted y" '("redacted"))) "a secret that is the mark itself is replaced once")
  (is (equal "x r[redacted]ted" (nodecode-subfinder::scrub "x redacted" '("edac"))) "and one inside it does not loop"))
