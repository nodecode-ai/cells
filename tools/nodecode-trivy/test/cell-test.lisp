;;;; cell-test.lisp --- the trivy cell against a stubbed Trivy CLI.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; No test installs Trivy, downloads its database or touches the network:
;;;; every run goes through NODECODE-TRIVY::*RUN*, a stub that records the
;;;; command line it was handed and answers the output the test chose. What
;;;; is under test is the part this cell owns: the argv it builds out of a
;;;; declared call, and the report it reads out of Trivy's JSON.

(in-package #:nodecode.test)

(define-test-slice "trivy" "TRIVY-CELL-" :start nodecode-trivy:start-cell)

(define-cell-lifecycle-tests "trivy"
  (:help :trivy)
  (:command "trivy")
  (:running
   (is (equal '("trivy") (nodecode-trivy::setting :command)) "the section's default command is Trivy on PATH")
   (is (nle::find-tool "trivy_fs") "the scan tools are registered")
   (is (nle::find-tool "trivy_sbom_scan") "the SBOM scanner too")
   (is (= 6 (count-if (lambda (entry) (eql 0 (search "trivy_" (first entry)))) nle::*tools*)) "six of them"))
  (:stopped
   (is (null (nle::find-tool "trivy_fs")) "and stop takes every one back")
   (is (null (nle::find-tool "trivy_sbom"))))
  (:refused ("command" 5)
            ("timeout_seconds" -1)
            ("max_output_chars" 10)
            ("max_findings" 0)
            ("severity" "nonsense")))

;;; --- the stub --------------------------------------------------------------

(defvar *trivy-calls* nil
  "The command lines the stub was handed, newest first.")

(defun trivy-json (text)
  "TEXT with its single quotes turned double: JSON written readably in Lisp."
  (substitute #\" #\' text))

(defmacro with-trivy-cli ((&key (out "") (err "") (status 0) (start '(trivy-start)) writes) &body body)
  "BODY with the cell started by START and every Trivy run answered by a
stub: OUT, ERR and STATUS stand in for the CLI's, *TRIVY-CALLS* records the
argv, and WRITES, when given, is written to the file a --output= names."
  `(let* ((*trivy-calls* nil)
          (nodecode-trivy::*run*
            (lambda (argv)
              (push argv *trivy-calls*)
              (let ((output (find-if (lambda (word) (eql 0 (search "--output=" word))) argv)))
                (when (and output ,writes)
                  (with-open-file (stream (subseq output 9) :direction :output :if-exists :supersede)
                    (write-string ,writes stream))))
              (values ,out ,err ,status))))
     (with-cell-stop (,start)
       ,@body)))

(defun trivy-call (name arguments)
  "NAME called the way the model calls it, as the text the model reads back."
  (nle::message-content (execute-wire-call "trivy-call" name arguments)))

(defun trivy-ran (expected description)
  "Assert that the last run handed to the stub was EXPECTED."
  (is (equal expected (first *trivy-calls*)) description))

(defparameter *trivy-report*
  (trivy-json "{'SchemaVersion': 2, 'ArtifactName': '/tmp/project', 'ArtifactType': 'filesystem', 'Results': [
 {'Target': 'package-lock.json', 'Class': 'lang-pkgs', 'Type': 'npm', 'Vulnerabilities': [
   {'VulnerabilityID': 'CVE-2021-0001', 'PkgName': 'lodash', 'InstalledVersion': '4.17.20', 'FixedVersion': '4.17.21',
    'Severity': 'HIGH', 'Title': 'Prototype pollution', 'PrimaryURL': 'https://avd.aquasec.com/nvd/cve-2021-0001'},
   {'VulnerabilityID': 'CVE-2021-0002', 'PkgName': 'minimist', 'InstalledVersion': '1.2.0',
    'Severity': 'CRITICAL', 'Title': 'Prototype pollution in minimist', 'FixedVersion': null}]},
 {'Target': 'Dockerfile', 'Class': 'config', 'Type': 'dockerfile', 'Misconfigurations': [
   {'ID': 'DS002', 'AVDID': 'AVD-DS-0002', 'Title': 'Image user should not be root', 'Message': 'Specify at least 1 USER command',
    'Resolution': 'Add a USER instruction', 'Severity': 'HIGH', 'Status': 'FAIL', 'CauseMetadata': {'StartLine': 1, 'EndLine': 3}},
   {'ID': 'DS001', 'AVDID': 'AVD-DS-0001', 'Title': 'A check that passed', 'Severity': 'MEDIUM', 'Status': 'PASS'}]},
 {'Target': 'config/app.env', 'Class': 'secret', 'Secrets': [
   {'RuleID': 'generic-api-key', 'Category': 'Generic', 'Severity': 'CRITICAL', 'Title': 'Generic API Key', 'StartLine': 4, 'EndLine': 4,
    'Match': 'API_KEY=VISIBLE-MARKER-91f2', 'Code': {'Lines': [{'Number': 4, 'Content': 'API_KEY=VISIBLE-MARKER-91f2'}]}}]},
 {'Target': 'OS Packages', 'Class': 'license', 'Licenses': [
   {'Severity': 'HIGH', 'Category': 'restricted', 'PkgName': 'readline', 'Name': 'GPL-3.0-only'}]},
 {'Target': 'requirements.txt', 'Class': 'lang-pkgs', 'Type': 'pip'}]}")
  "A Trivy JSON report with one finding of every kind, a passed check and a
clean target.")

;;; --- one command line per tool --------------------------------------------

(deftest trivy-cell-each-tool-builds-its-command-line ()
  (with-trivy-cli (:out "{}")
    (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\"}")
    (trivy-ran '("trivy" "fs" "--format=json" "--quiet" "/tmp/project")
               "fs carries the JSON format, quiet logs and the absolute path; no severity flag at the unknown floor")
    (trivy-call "trivy_fs" "{\"path\": \"/tmp/project/\", \"scanners\": [\"vuln\", \"Secret\", \"misconfig\"], \"severity\": \"high\", \"ignore_unfixed\": true, \"include_dev_deps\": false, \"skip_dirs\": [\"node_modules\", \"**/testdata\"], \"skip_db_update\": true}")
    (trivy-ran '("trivy" "fs" "--format=json" "--quiet" "--scanners=vuln,secret,misconfig"
                 "--severity=HIGH,CRITICAL" "--ignore-unfixed" "--skip-dirs=node_modules,**/testdata"
                 "--skip-db-update" "--skip-java-db-update" "/tmp/project")
               "every value rides its flag as one argument, and a false switch is passed as nothing")
    (trivy-call "trivy_image" "{\"image\": \"python:3.12-slim\", \"platform\": \"linux/arm64\", \"image_src\": [\"podman\", \"remote\"]}")
    (trivy-ran '("trivy" "image" "--format=json" "--quiet" "--platform=linux/arm64"
                 "--image-src=podman,remote" "python:3.12-slim")
               "image takes the reference last")
    (trivy-call "trivy_image" "{\"input\": \"/tmp/app.tar\"}")
    (trivy-ran '("trivy" "image" "--format=json" "--quiet" "--input=/tmp/app.tar")
               "or a tarball through --input, with no reference")
    (trivy-call "trivy_repo" "{\"repo\": \"https://github.com/example/app\", \"branch\": \"dev\"}")
    (trivy-ran '("trivy" "repo" "--format=json" "--quiet" "--branch=dev" "https://github.com/example/app")
               "repo clones a URL at a branch")
    (trivy-call "trivy_repo" "{\"repo\": \"/tmp/checkout\"}")
    (trivy-ran '("trivy" "repo" "--format=json" "--quiet" "/tmp/checkout") "or reads a local checkout")
    (trivy-call "trivy_config" "{\"path\": \"/tmp/infra\", \"severity\": \"critical\"}")
    (trivy-ran '("trivy" "config" "--format=json" "--quiet" "--severity=CRITICAL" "/tmp/infra")
               "config checks IaC")
    (trivy-call "trivy_sbom_scan" "{\"path\": \"/tmp/bom.cdx.json\", \"severity\": \"medium\"}")
    (trivy-ran '("trivy" "sbom" "--format=json" "--quiet" "--severity=MEDIUM,HIGH,CRITICAL" "/tmp/bom.cdx.json")
               "sbom scans an existing SBOM")))

(deftest trivy-cell-the-section-shapes-every-run ()
  (with-trivy-cli (:start (trivy-start "command" (vector "/opt/trivy/bin/trivy") "severity" "high"
                                       "cache_dir" "/var/cache/trivy-db" "offline" t))
    (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\"}")
    (trivy-ran '("/opt/trivy/bin/trivy" "fs" "--format=json" "--quiet" "--cache-dir=/var/cache/trivy-db"
                 "--severity=HIGH,CRITICAL" "--skip-db-update" "--skip-java-db-update" "--offline-scan"
                 "/tmp/project")
               "the command, the cache, the severity floor and offline all come from the section")
    (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\", \"severity\": \"unknown\"}")
    (is (notany (lambda (word) (eql 0 (search "--severity" word))) (first *trivy-calls*)) "a call's own floor wins over the section's")))

(deftest trivy-cell-telemetry-and-the-version-check-stay-off ()
  (is (member "TRIVY_DISABLE_TELEMETRY=true" nodecode-trivy::+environment+ :test #'equal) "no usage telemetry")
  (is (member "TRIVY_SKIP_VERSION_CHECK=true" nodecode-trivy::+environment+ :test #'equal) "no version check"))

;;; --- refusals: nothing runs ------------------------------------------------

(deftest trivy-cell-a-bad-call-is-refused-before-anything-runs ()
  (with-trivy-cli ()
    (let ((answer (trivy-call "trivy_fs" "{\"path\": \"src\"}")))
      (is (search "absolute path" answer) "a relative path is refused")
      (is (search "pwd" answer) "with how to find the absolute one"))
    (is (search "dash" (trivy-call "trivy_image" "{\"image\": \"--config=/etc/x\"}")) "a target that would read as a flag is refused")
    (is (search "none of them" (trivy-call "trivy_fs" "{\"path\": \"/tmp/p\", \"scanners\": [\"rootkit\"]}")) "a scanner Trivy has not is refused")
    (is (search "dash" (trivy-call "trivy_fs" "{\"path\": \"/tmp/p\", \"skip_dirs\": [\"--exit-code=1\"]}")) "and so is a list value that opens with a dash")
    (is (search "exactly one" (trivy-call "trivy_image" "{}")) "an image call names an image or a tarball")
    (is (search "exactly one" (trivy-call "trivy_image" "{\"image\": \"a\", \"input\": \"/tmp/a.tar\"}")) "not both")
    (is (search "at most one" (trivy-call "trivy_repo" "{\"repo\": \"https://x.test/r\", \"tag\": \"v1\", \"commit\": \"abc\"}")) "a repository scan takes one ref")
    (is (null *trivy-calls*) "and Trivy never ran")))

;;; --- the report ----------------------------------------------------------

(deftest trivy-cell-the-report-is-one-line-per-finding-worst-first ()
  (with-trivy-cli (:out *trivy-report*)
    (let ((answer (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\"}")))
      (is (search "/tmp/project (filesystem): 5 findings in 5 targets - 2 vulnerabilities, 1 misconfiguration, 1 secret, 1 license finding; CRITICAL 2, HIGH 3"
                  answer) "the summary counts every kind and every severity")
      (is (search "== package-lock.json (npm)" answer) "a target with findings is a heading")
      (is (< (search "CVE-2021-0002" answer) (search "CVE-2021-0001" answer)) "the critical finding comes first")
      (is (search "HIGH CVE-2021-0001 lodash 4.17.20 -> fixed in 4.17.21 - Prototype pollution https://avd.aquasec.com/nvd/cve-2021-0001" answer) "a vulnerability names its package, its fix and its title")
      (is (search "minimist 1.2.0 (no fixed version)" answer) "and says when there is no fix")
      (is (search "HIGH misconfig AVD-DS-0002 (lines 1-3) - Image user should not be root" answer) "a misconfiguration names its check and lines")
      (is (search "Fix: Add a USER instruction" answer) "and its fix")
      (is (null (search "AVD-DS-0001" answer)) "a check that passed is not a finding")
      (is (search "CRITICAL secret generic-api-key (Generic API Key) at line 4" answer) "a secret is its rule and its line")
      (is (null (search "VISIBLE-MARKER" answer)) "and never the text it matched")
      (is (search "never shown" answer) "which the answer says")
      (is (search "HIGH license GPL-3.0-only on readline (restricted)" answer) "a license finding names the package")
      (is (null (search "requirements.txt" answer)) "a clean target is counted, not listed")
      (is (null (search "SchemaVersion" answer)) "and the raw document is not the answer"))))

(deftest trivy-cell-max-findings-bounds-the-list ()
  (with-trivy-cli (:out *trivy-report* :start (trivy-start "max_findings" 2))
    (let ((answer (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\"}")))
      (is (search "5 findings" answer) "the summary still counts every finding")
      (is (search "3 more findings not listed" answer) "the rest are counted")
      (is (null (search "DS002" answer)) "and not listed"))))

(deftest trivy-cell-output-that-is-not-json-is-answered-short ()
  (with-trivy-cli (:out "panic: something odd")
    (is (search "was not its JSON report" (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\"}")) "the answer says what it got")))

(deftest trivy-cell-an-answer-says-how-the-run-ended ()
  (with-trivy-cli (:status 1 :err "FATAL unable to initialize the scanner")
    (let ((answer (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\"}")))
      (is (search "exit 1 (the scan failed)" answer) "a failure is said")
      (is (search "stderr: FATAL unable" answer) "with what Trivy complained about")))
  (with-trivy-cli (:status :timeout)
    (is (search "killed" (trivy-call "trivy_fs" "{\"path\": \"/tmp/project\"}")) "a run past its bound was killed"))
  (with-trivy-cli (:out (make-string 4000 :initial-element #\x) :start (trivy-start "max_output_chars" 500))
    (is (search "cut at" (trivy-call "trivy_config" "{\"path\": \"/tmp/infra\"}")) "a long answer is cut and says so")))

(deftest trivy-cell-a-cli-that-is-not-installed-answers-words ()
  (with-trivy-cli ()
    (multiple-value-bind (out err status)
        (nodecode-trivy::run-cli '("trivy-not-installed-in-this-image" "--version"))
      (declare (ignore out))
      (is (eql 127 status) "a shell's answer for a command it cannot find")
      (is (search "Install Trivy" err) "names the install"))))

;;; --- the SBOM writer -------------------------------------------------------

(deftest trivy-cell-an-sbom-is-written-and-counted ()
  (let* ((folder (uiop:ensure-directory-pathname
                  (merge-pathnames (format nil "trivy-sbom-~d/" (random 1000000)) (uiop:temporary-directory))))
         (output (uiop:native-namestring (merge-pathnames "bom.json" folder))))
    (ensure-directories-exist folder)
    (unwind-protect
         (with-trivy-cli (:writes (trivy-json "{'bomFormat': 'CycloneDX', 'specVersion': '1.6', 'components': [{'name': 'a'}, {'name': 'b'}]}"))
           (let ((answer (trivy-call "trivy_sbom" (format nil "{\"target\": \"/tmp/project\", \"output\": ~s}" output))))
             (trivy-ran (list "trivy" "fs" "--format=cyclonedx" "--quiet" (format nil "--output=~a" output) "/tmp/project")
                        "the SBOM is written by Trivy itself, to the named file")
             (is (search "CycloneDX 1.6 SBOM" answer) "the answer reads the file back")
             (is (search "2 components" answer) "and counts it"))
           (let ((answer (trivy-call "trivy_sbom" (format nil "{\"target\": \"/tmp/project\", \"output\": ~s}" output))))
             (is (search "already exists" answer) "an existing file is not replaced unasked"))
           (trivy-call "trivy_sbom" (format nil "{\"target\": \"alpine:3.20\", \"kind\": \"image\", \"format\": \"spdx-json\", \"output\": ~s, \"overwrite\": true}" output))
           (trivy-ran (list "trivy" "image" "--format=spdx-json" "--quiet" (format nil "--output=~a" output) "alpine:3.20")
                      "an image inventories as SPDX when asked"))
      (uiop:delete-directory-tree folder :validate t :if-does-not-exist :ignore))))

;;; --- the operator's command and the manual --------------------------------

(deftest trivy-cell-the-command-reports-and-updates ()
  (with-trivy-cli (:out "Version: 0.77.0")
    (is (search "Version: 0.77.0" (nodecode-trivy::run-command "" nil)) "the version is answered")
    (trivy-ran '("trivy" "--version") "from trivy --version")
    (nodecode-trivy::run-command "update" nil)
    (trivy-ran '("trivy" "image" "--format=json" "--quiet" "--download-db-only") "update downloads the database alone")
    (is (search "takes nothing" (nodecode-trivy::run-command "frobnicate" nil)) "a word it does not know is told what it takes")))

(deftest trivy-cell-the-manual-names-every-tool-and-the-secret-rule ()
  (with-trivy-cli ()
    (let ((text (cddr (assoc :trivy nle::*help-topics*))))
      (dolist (tool '("trivy_fs" "trivy_image" "trivy_repo" "trivy_config" "trivy_sbom" "trivy_sbom_scan"))
        (is (search tool text) tool))
      (is (search "absolute" text) "with the path rule")
      (is (search "never" text) "and the secret rule"))))

(deftest trivy-cell-an-option-value-never-opens-with-a-dash ()
  (with-trivy-cli ()
    (is (search "dash" (trivy-call "trivy_repo" "{\"repo\": \"https://github.com/example/app\", \"branch\": \"--config=/tmp/x\"}")) "a branch that opens with a dash is refused")
    (is (search "dash" (trivy-call "trivy_image" "{\"image\": \"alpine:3.20\", \"platform\": \"-x\"}")) "and so is a platform")))
