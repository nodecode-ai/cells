;;;; cell-test.lisp --- the semgrep cell against a stubbed Semgrep CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test installs Semgrep, downloads a ruleset or touches the network:
;;;; every run goes through NODECODE-SEMGREP::*RUN*, a stub that records the
;;;; command line and the environment it was handed, writes the SARIF copy a
;;;; test chose where the command line says, and answers the output the test
;;;; chose. What is under test is the part this cell owns: the argv it builds
;;;; out of a declared call, what it refuses before anything runs, and the
;;;; report it reads out of Semgrep's JSON -- above all that matched code
;;;; never reaches an answer.

(in-package #:nodecode.test)

(define-test-slice "semgrep" "SEMGREP-CELL-" :start nodecode-semgrep:start-cell)

(define-cell-lifecycle-tests "semgrep"
  (:help :semgrep)
  (:command "semgrep")
  (:running
   (is (equal '("semgrep") (nodecode-semgrep::setting :command)) "the section's default command is Semgrep on PATH")
   (is (equal '("p/default") (nodecode-semgrep::setting :default-config)) "and the default rules are p/default")
   (is (nle::find-tool "semgrep_scan") "the scan tool is registered")
   (is (nle::find-tool "semgrep_validate") "and the rule checker"))
  (:stopped
   (is (null (nle::find-tool "semgrep_scan")) "and stop takes them back")
   (is (null (nle::find-tool "semgrep_validate"))))
  (:refused ("command" 5)
            ("timeout_seconds" 0)
            ("max_findings" 0)
            ("jobs" -1)
            ("severity" "nonsense")))

;;; --- the stub --------------------------------------------------------------

(defvar *semgrep-calls* nil
  "(ARGV ENVIRONMENT FOLDER-EXISTED) of every run the stub was handed, newest first.")

(defun semgrep-json (text)
  "TEXT with its single quotes turned double: JSON written readably in Lisp."
  (substitute #\" #\' text))

(defun semgrep-sarif-path (argv)
  "The file ARGV's --sarif-output= names, or NIL."
  (let ((word (find-if (lambda (word) (eql 0 (search "--sarif-output=" word))) argv)))
    (and word (subseq word (length "--sarif-output=")))))

(defmacro with-semgrep-cli ((&key (out "") (err "") (status 0) (start '(semgrep-start)) sarif) &body body)
  "BODY with the cell started by START and every Semgrep run answered by a
stub: OUT, ERR and STATUS stand in for the CLI's, *SEMGREP-CALLS* records the
argv and environment, and SARIF, when given, is written where
--sarif-output= says."
  `(let* ((*semgrep-calls* nil)
          (nodecode-semgrep::*run*
            (lambda (argv environment)
              (let ((sarif-path (semgrep-sarif-path argv)))
                (push (list argv environment
                            (and sarif-path (uiop:directory-exists-p (uiop:pathname-directory-pathname sarif-path)) t))
                      *semgrep-calls*)
                (when (and sarif-path ,sarif)
                  (with-open-file (stream sarif-path :direction :output :if-exists :supersede)
                    (write-string ,sarif stream))))
              (values ,out ,err ,status))))
     (with-cell-stop (,start)
       ,@body)))

(defun semgrep-call (name arguments)
  "NAME called the way the model calls it, as the text the model reads back."
  (nle::message-content (execute-wire-call "semgrep-call" name arguments)))

(defun semgrep-argv ()
  "The newest run's argv, its --sarif-output= value written SARIF."
  (mapcar (lambda (word) (if (eql 0 (search "--sarif-output=" word)) "--sarif-output=SARIF" word))
          (first (first *semgrep-calls*))))

(defparameter +semgrep-secret+ "ghp_MARKER7f3e9a1c"
  "A planted credential: the matched code of a secrets finding.")

(defparameter *semgrep-results*
  (semgrep-json (format nil "{'version': '1.187.0', 'results': [
 {'check_id': 'python.lang.security.audit.eval-detected.eval-detected', 'path': '/tmp/proj/app.py', 'start': {'line': 10, 'col': 12}, 'end': {'line': 10, 'col': 40},
  'extra': {'message': 'Detected the use of eval()', 'severity': 'WARNING', 'lines': 'return eval(expr)', 'metadata': {'cwe': ['CWE-95: Eval Injection'], 'owasp': ['A03:2021 - Injection']}}},
 {'check_id': 'rules.hardcoded-token', 'path': '/tmp/proj/app.py', 'start': {'line': 4, 'col': 1}, 'end': {'line': 4, 'col': 40},
  'extra': {'message': 'Hard-coded token ~a assigned to GITHUB_TOKEN', 'severity': 'ERROR', 'lines': 'GITHUB_TOKEN = \\'~a\\'', 'fix': 'GITHUB_TOKEN = os.environ[\\'~a\\']',
            'metavars': {'$V': {'abstract_content': '~a'}}, 'metadata': {'cwe': 'CWE-798: Use of Hard-coded Credentials', 'owasp': ['A07:2021 - Identification and Authentication Failures', 'A07:2021 - again']}}},
 {'check_id': 'generic.secrets.unknown-rule', 'path': '/tmp/proj/.env', 'start': {'line': 2, 'col': 1}, 'end': {'line': 2, 'col': 30},
  'extra': {'message': 'Found secret ~a', 'severity': 'HIGH', 'lines': 'requires login'}},
 {'check_id': 'python.lang.best-practice.print', 'path': '/tmp/proj/a.py', 'start': {'line': 1, 'col': 1}, 'end': {'line': 1, 'col': 5},
  'extra': {'message': 'print used', 'severity': 'INFO'}}],
 'errors': [
  {'code': 3, 'level': 'warn', 'type': 'Syntax error', 'path': '/tmp/proj/broken.py', 'message': 'Syntax error at line 7: ~a was unexpected', 'spans': [{'file': '/tmp/proj/broken.py', 'start': {'line': 7, 'col': 1}}]},
  {'code': 2, 'level': 'error', 'type': ['PatternParseError', ['pattern']], 'rule_id': 'rules.broken', 'message': 'Pattern parse error in rule rules.broken:\\n Invalid pattern for Python'}],
 'paths': {'scanned': ['/tmp/proj/app.py', '/tmp/proj/a.py', '/tmp/proj/.env']}}"
                        +semgrep-secret+ +semgrep-secret+ +semgrep-secret+ +semgrep-secret+ +semgrep-secret+ +semgrep-secret+))
  "Semgrep's JSON with four findings of four severities, the planted secret
in an interpolated message, the matched lines, a fix, a metavariable and a
file error's message; one rule error.")

(defparameter *semgrep-sarif*
  (semgrep-json "{'version': '2.1.0', 'runs': [{'tool': {'driver': {'name': 'Semgrep OSS', 'rules': [
 {'id': 'rules.hardcoded-token', 'fullDescription': {'text': 'Hard-coded token $V assigned to $K'}},
 {'id': 'python.lang.security.audit.eval-detected.eval-detected', 'fullDescription': {'text': 'Detected the use of eval(). eval() can be dangerous.'}},
 {'id': 'python.lang.best-practice.print', 'fullDescription': {'text': 'print used'}}]}},
 'results': []}]}")
  "The SARIF copy: each rule's own text, the generic secrets rule's missing.")

;;; --- the command line --------------------------------------------------------

(deftest semgrep-cell-scan-builds-its-command-line ()
  (with-semgrep-cli (:out "{\"results\": [], \"errors\": [], \"paths\": {\"scanned\": []}}")
    (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp/\"]}")
    (is (equal '("semgrep" "scan" "--json" "--sarif-output=SARIF" "--metrics=off" "--disable-version-check" "--quiet" "--config=p/default" "--max-target-bytes=1000000" "--timeout=5" "--" "/tmp") (semgrep-argv)) "a bare scan carries JSON, the SARIF copy, metrics off, the section's rules and limits, then the path after --")
    (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\", \"/\"], \"config\": [\"p/owasp-top-ten\", \"r/python.lang.security.audit.eval-detected.eval-detected\", \"/tmp\"], \"include\": [\"*.py\", \"src/\"], \"exclude\": [\"tests\"], \"exclude_rules\": [\"python.lang.best-practice.print\"], \"include_ignored\": true, \"max_target_bytes\": 5000, \"rule_timeout\": 2, \"max_findings\": 3}")
    (is (equal '("semgrep" "scan" "--json" "--sarif-output=SARIF" "--metrics=off" "--disable-version-check" "--quiet" "--config=p/owasp-top-ten" "--config=r/python.lang.security.audit.eval-detected.eval-detected" "--config=/tmp" "--include=*.py" "--include=src/" "--exclude=tests" "--exclude-rule=python.lang.best-practice.print" "--no-git-ignore" "--max-target-bytes=5000" "--timeout=2" "--" "/tmp" "/") (semgrep-argv)) "every value rides its flag as one argument, repeated flags once per value")
    (is (null (search "--jobs" (format nil "~{~a ~}" (semgrep-argv)))) "jobs is left to Semgrep when neither the call nor the section sets it")))

(deftest semgrep-cell-the-section-shapes-every-run ()
  (with-semgrep-cli (:out "{}" :start (semgrep-start "command" (vector "/opt/semgrep/bin/semgrep") "default_config" (vector "p/python" "p/secrets") "jobs" 4 "rule_timeout" 0 "max_target_bytes" 0))
    (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")
    (is (equal '("/opt/semgrep/bin/semgrep" "scan" "--json" "--sarif-output=SARIF" "--metrics=off" "--disable-version-check" "--quiet" "--config=p/python" "--config=p/secrets" "--max-target-bytes=0" "--jobs=4" "--timeout=0" "--" "/tmp") (semgrep-argv)) "the command prefix, the default rules, the jobs ceiling and no-limit values come from the section, max_target_bytes 0 said to Semgrep")
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"], \"jobs\": 8}")))
      (is (search "above the semgrep section's ceiling of 4" answer) "a call may not raise the operator's jobs ceiling"))
    (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"], \"jobs\": 2, \"rule_timeout\": 30}")
    (is (member "--jobs=2" (semgrep-argv) :test #'equal) "but may lower it")
    (is (member "--timeout=30" (semgrep-argv) :test #'equal) "and a section rule_timeout of 0 sets no ceiling")))

(deftest semgrep-cell-the-run-environment-ignores-a-login ()
  (with-semgrep-cli (:out "{}")
    (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")
    (destructuring-bind (argv environment folder-existed) (first *semgrep-calls*)
      (let ((settings (find-if (lambda (entry) (eql 0 (search "SEMGREP_SETTINGS_FILE=" entry))) environment)))
        (is (member "SEMGREP_APP_TOKEN" environment :test #'equal) "an inherited login token is taken out of the run's environment")
        (is (member "SEMGREP_SEND_METRICS=off" environment :test #'equal) "metrics are off in the environment too")
        (is (member "SEMGREP_BASELINE_COMMIT" environment :test #'equal) "an inherited baseline cannot hide findings")
        (is (member "SEMGREP_RULES" environment :test #'equal) "nor inherited rules add any")
        (is settings "a settings file of the run's own replaces the operator's")
        (is (search (directory-namestring (semgrep-sarif-path argv)) settings) "in the same run folder as the SARIF copy")
        (is folder-existed "the run folder exists while Semgrep runs")
        (is (not (uiop:directory-exists-p (uiop:pathname-directory-pathname (semgrep-sarif-path argv)))) "and is gone once the tool answers"))))
  (with-semgrep-cli (:out "{}" :start (semgrep-start "use_login" t))
    (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")
    (let ((environment (second (first *semgrep-calls*))))
      (is (not (member "SEMGREP_APP_TOKEN" environment :test #'equal)) "use_login keeps the token")
      (is (notany (lambda (entry) (search "SEMGREP_SETTINGS_FILE" entry)) environment) "and the operator's settings file"))))

;;; --- what is refused before anything runs -----------------------------------------

(deftest semgrep-cell-refuses-flags-and-bad-values-before-running ()
  (with-semgrep-cli (:out "{}")
    (dolist (case '(("{\"paths\": [\"-rf\"]}" "may not start with a dash")
                    ("{\"paths\": [\"/tmp\"], \"include\": [\"--config=/etc\"]}" "include may not start with a dash")
                    ("{\"paths\": [\"/tmp\"], \"exclude\": [\"-x\"]}" "exclude may not start with a dash")
                    ("{\"paths\": [\"/tmp\"], \"exclude_rules\": [\"--dryrun\"]}" "exclude_rules may not start with a dash")
                    ("{\"paths\": [\"/tmp\"], \"config\": [\"--pro\"]}" "config may not start with a dash")
                    ("{\"paths\": [\"/tmp\"], \"include\": [\"a\\nb\"]}" "control character")
                    ("{\"paths\": [\"relative/dir\"]}" "must be an absolute path")
                    ("{\"paths\": [\"/no/such/place/at/all\"]}" "does not exist")
                    ("{\"paths\": []}" "paths is empty")
                    ("{\"paths\": [\"/tmp\"], \"config\": [\"auto\"]}" "config auto is refused")
                    ("{\"paths\": [\"/tmp\"], \"config\": [\"AUTO\"]}" "config auto is refused")
                    ("{\"paths\": [\"/tmp\"], \"config\": [\"https://example.com/rules.yaml\"]}" "URLs and auto are refused")
                    ("{\"paths\": [\"/tmp\"], \"config\": [\"p/../../etc\"]}" "is not a registry name")
                    ("{\"paths\": [\"/tmp\"], \"config\": [\"p/a b\"]}" "is not a registry name")
                    ("{\"paths\": [\"/tmp\"], \"severity\": \"extreme\"}" "severity")
                    ("{\"paths\": [\"/tmp\"], \"max_findings\": 1000}" "ceiling of 200")
                    ("{\"paths\": [\"/tmp\"], \"max_target_bytes\": 2000000}" "ceiling of 1000000")
                    ("{\"paths\": [\"/tmp\"], \"rule_timeout\": 0}" "positive integer")))
      (let ((answer (semgrep-call "semgrep_scan" (first case))))
        (is (search (second case) answer) (format nil "refused with words: ~a" (first case)))))
    (is (null *semgrep-calls*) "and nothing ran for any of them")))

(deftest semgrep-cell-missing-binary-is-words ()
  (with-semgrep-cli (:start (semgrep-start "command" (vector "/nonexistent-dir/semgrep")))
    (let* ((nodecode-semgrep::*run* 'nodecode-semgrep::run-cli)
           (answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")))
      (is (search "exit 127 (Semgrep could not be run here)" answer) "a missing CLI is a shell's 127")
      (is (search "Install Semgrep" answer) "with how to install it")
      (is (null (search "SIMPLE-ERROR" answer)) "and no raw condition"))))

;;; --- the report: matched code never shown ---------------------------------------

(deftest semgrep-cell-findings-never-carry-the-matched-code ()
  (with-semgrep-cli (:out *semgrep-results* :status 0 :sarif *semgrep-sarif*)
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")))
      (is (null (search +semgrep-secret+ answer)) "the planted secret is in no part of the answer: message, lines, fix, metavariables, error")
      (is (search "Hard-coded token $V assigned to $K" answer) "the rule's own text is shown, its metavariables unfilled")
      (is (search "rule text not returned" answer) "a rule whose text did not come back is shown without a message")
      (is (null (search "Found secret" answer)) "rather than with the filled one")
      (is (search "4 findings (1 HIGH, 1 ERROR, 1 WARNING, 1 INFO) in 3 files; 3 files scanned" answer) "the summary counts by severity")
      (is (< (search "rules.hardcoded-token" answer) (search "eval-detected.eval-detected /tmp" answer) (search "best-practice.print /tmp" answer)) "worst first")
      (is (search "ERROR rules.hardcoded-token /tmp/proj/app.py:4 Hard-coded token $V assigned to $K [CWE-798; OWASP A07:2021]" answer) "one line: severity, rule, file:line, message, classes once each")
      (is (search "Syntax error in /tmp/proj/broken.py:7" answer) "an error about a scanned file names the file and line only")
      (is (search "PatternParseError (rule rules.broken): Pattern parse error in rule rules.broken:" answer) "an error about a rule carries its message")
      (is (search "Invalid pattern for Python" answer) "on one line")
      (is (null (search "nodecode-semgrep-" answer)) "the run folder's real path is not shown")
      (is (search "--sarif-output=<run folder>/results.sarif" answer) "the SARIF copy's path is shown as the run folder"))))

(deftest semgrep-cell-a-guarantee-test-breaks-without-the-guarantee ()
  ;; The report reads the rule's own text, not extra.message: show the
  ;; interpolated message instead and the planted secret reaches the answer.
  (let ((result (gethash "results" (nlk:decode-json *semgrep-results*))))
    (is (search +semgrep-secret+ (gethash "message" (gethash "extra" (aref result 1)))) "the fixture's filled message does carry the secret, so the test above can fail")))

(deftest semgrep-cell-severity-floor-and-limit ()
  (with-semgrep-cli (:out *semgrep-results* :sarif *semgrep-sarif*)
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"], \"severity\": \"high\"}")))
      (is (search "2 findings (1 HIGH, 1 ERROR) in 2 files" answer) "ERROR and HIGH weigh the same at the high floor")
      (is (search "2 below the high floor left out" answer) "what the floor left out is counted")
      (is (null (search "eval-detected.eval-detected /tmp" answer)) "a WARNING is under it"))
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"], \"max_findings\": 1}")))
      (is (search "the first 1 shown (max_findings)" answer) "a cut list says so")
      (is (= 1 (count-if (lambda (line) (search " /tmp/proj/" line)) (uiop:split-string answer :separator '(#\Newline)) :end 5)) "one finding line before the errors")))
  (with-semgrep-cli (:out *semgrep-results* :sarif *semgrep-sarif* :start (semgrep-start "severity" "critical"))
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")))
      (is (search "no findings; 3 files scanned; 4 below the critical floor left out" answer) "the section's floor applies when the call names none"))))

(deftest semgrep-cell-non-json-output-and-timeouts-are-words ()
  (with-semgrep-cli (:out "" :err "semgrep scan: unknown option '--sarif-output'" :status 2)
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")))
      (is (search "exit 2 (fatal error)" answer) "a fatal run says so")
      (is (search "stderr: semgrep scan: unknown option" answer) "with Semgrep's own words when it wrote no JSON")))
  (with-semgrep-cli (:out (format nil "{\"results\": [{\"extra\": {\"message\": \"token ~a\"" +semgrep-secret+) :status 2)
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")))
      (is (search "not its JSON report; they are not shown" answer) "a cut JSON report is not shown raw")
      (is (null (search +semgrep-secret+ answer)) "so the matched code in its messages stays out")))
  (with-semgrep-cli (:out "" :status :timeout)
    (is (search "passed timeout_seconds (900 s)" (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")) "a run killed at its ceiling says so")))

;;; --- secrets: the scrub ---------------------------------------------------------

(defun semgrep-unredacted (text)
  "TEXT without every [redacted] marker."
  (with-output-to-string (stream)
    (loop with start = 0
          for at = (search "[redacted]" text :start2 start)
          do (write-string text stream :start start :end (or at (length text)))
          while at
          do (setf start (+ at 10)))))

(deftest semgrep-cell-scrub-resumes-past-each-replacement ()
  (dolist (secret '("redact" "red" "[redacted]"))
    (let ((out (nodecode-semgrep::scrub (format nil "a ~a b [redacted] ~a~a" secret secret secret) (list secret))))
      (is (stringp out) (format nil "scrubbing ~s ends" secret))
      (is (null (search secret (semgrep-unredacted out))) (format nil "and leaves no ~s outside a marker" secret)))))

(deftest semgrep-cell-a-login-token-never-reaches-an-answer ()
  (let ((before (uiop:getenv "SEMGREP_APP_TOKEN")))
    (unwind-protect
         (progn
           (setf (uiop:getenv "SEMGREP_APP_TOKEN") "token-red-0f9e8d")
           (with-semgrep-cli (:out "not json" :err "login failed for token-red-0f9e8d" :status 13 :start (semgrep-start "use_login" t))
             (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")))
               (is (search "exit 13 (invalid Semgrep login token)" answer) "a refused login says so")
               (is (null (search "token-red-0f9e8d" answer)) "without the token")
               (is (search "login failed for [redacted]" answer) "which is redacted where it stood")))
           (with-semgrep-cli (:out "{}")
             (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"], \"config\": [\"p/token-red-0f9e8d\"]}")))
               (is (null (search "token-red-0f9e8d" answer)) "nor through a value echoed in the command"))))
      (setf (uiop:getenv "SEMGREP_APP_TOKEN") (or before "")))))

;;; --- semgrep_validate and /semgrep --------------------------------------------------

(deftest semgrep-cell-validate-checks-local-rules ()
  (with-semgrep-cli (:out "" :status 0)
    (let ((answer (semgrep-call "semgrep_validate" "{\"config\": [\"/tmp\"]}")))
      (is (equal '("semgrep" "scan" "--validate" "--json" "--metrics=off" "--disable-version-check" "--quiet" "--config=/tmp") (first (first *semgrep-calls*))) "validate runs --validate over the rule paths and scans nothing")
      (is (search "valid: Semgrep found no problem in the rules" answer) "a clean check says so")))
  (with-semgrep-cli (:out (semgrep-json "{'results': [], 'errors': [{'level': 'error', 'type': ['PatternParseError', []], 'rule_id': 'broken', 'message': 'Pattern parse error in rule broken', 'spans': [{'file': '/tmp/r.yaml', 'start': {'line': 6}}]}]}") :status 2)
    (is (search "- error PatternParseError (rule broken): Pattern parse error in rule broken" (semgrep-call "semgrep_validate" "{\"config\": [\"/tmp\"]}")) "a problem is named with its rule"))
  (with-semgrep-cli ()
    (is (search "may not start with a dash" (semgrep-call "semgrep_validate" "{\"config\": [\"--dump-ast\"]}")) "a flag is refused")
    (is (search "must be an absolute path" (semgrep-call "semgrep_validate" "{\"config\": [\"p/default\"]}")) "validate takes local rule files only")
    (is (null *semgrep-calls*) "and nothing ran")))

(deftest semgrep-cell-command-reads-the-version ()
  (with-semgrep-cli (:out (format nil "1.187.0~%"))
    (let ((answer (nodecode-semgrep::run-command "" "s")))
      (is (search "Semgrep 1.187.0" answer) "/semgrep answers the version")
      (is (search "use_login is off" answer) "and whether a login applies")
      (is (equal '("semgrep" "--version") (first (first *semgrep-calls*))) "from semgrep --version"))
    (is (search "takes nothing" (nodecode-semgrep::run-command "scan /" "s")) "anything else is refused with words")))

;;; --- review regressions (PR #186) ---------------------------------------------

(deftest semgrep-cell-a-file-error-named-only-in-its-span-keeps-its-message-out ()
  (with-semgrep-cli (:out (semgrep-json "{'results': [], 'errors': [{'level': 'warn', 'type': 'Syntax error', 'message': 'Syntax error at line 3: tok_live_5f4e3d was unexpected', 'spans': [{'file': '/tmp/proj/app.py', 'start': {'line': 3}}]}, {'level': 'warn', 'type': 'Mystery', 'message': 'odd thing near tok_mystery_9a8b', 'spans': [{'file': '/tmp/proj/b.py', 'start': {'line': 9}}]}, {'level': 'error', 'type': ['PatternParseError', []], 'rule_id': 'broken', 'message': 'Pattern parse error in rule broken', 'spans': [{'file': '/tmp/r.yaml', 'start': {'line': 6}}]}]}") :status 2)
    (let ((answer (semgrep-call "semgrep_scan" "{\"paths\": [\"/tmp\"]}")))
      (is (null (search "tok_live_5f4e3d" answer)) "a file error named only in its span keeps its message, which quotes the code, out")
      (is (search "- warn Syntax error in /tmp/proj/app.py:3" answer) "and is named by that span's file and line")
      (is (null (search "tok_mystery_9a8b" answer)) "an error type the cell does not know, with a span's file, is a file error too")
      (is (search "Pattern parse error in rule broken" answer) "while a rule error keeps its message"))))

(deftest semgrep-cell-scrub-comes-before-the-cut ()
  (let ((before (uiop:getenv "SEMGREP_APP_TOKEN"))
        (token "tok-0123456789abcdef"))
    (unwind-protect
         (progn
           (setf (uiop:getenv "SEMGREP_APP_TOKEN") token)
           (with-cell-stop ((semgrep-start "max_output_chars" 500))
             ;; the tool's own wrapper scrubs the whole answer again, as here
             (let ((answer (nodecode-semgrep::scrub
                            (nodecode-semgrep::answer '("semgrep" "scan") 1
                                                      :body (format nil "~a~a tail" (make-string 495 :initial-element #\a) token)
                                                      :err (format nil "~a~a tail" (make-string 3995 :initial-element #\b) token)))))
               (is (null (search "tok-0" answer)) "a token the cut would split leaves no prefix in the body or the stderr")
               (is (search "cut at 500" answer) "and the body was cut"))
             (let ((line (nodecode-semgrep::scrub (nodecode-semgrep::brief (format nil "~a~a" (make-string 295 :initial-element #\c) token)))))
               (is (null (search "tok-0" line)) "a message cut short is scrubbed before the cut too"))))
      (setf (uiop:getenv "SEMGREP_APP_TOKEN") (or before "")))))

(deftest semgrep-cell-scrub-is-one-pass-and-idempotent ()
  (is (equal "x [redacted] y" (nodecode-semgrep::scrub (nodecode-semgrep::scrub "x red y" '("red")) '("red"))) "scrubbing a scrubbed text changes nothing")
  (is (equal "[redacted] and [redacted]" (nodecode-semgrep::scrub "[redacted] and redacted" '("redacted"))) "a secret inside an earlier marker leaves the marker whole")
  (is (equal "a [redacted] b [redacted]" (nodecode-semgrep::scrub "a redact b red" '("red" "redact"))) "two secrets, one inside the other, each once in one pass, the longer first"))
