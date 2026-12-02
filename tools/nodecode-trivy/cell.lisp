;;;; cell.lisp --- the primer, the section, the /trivy command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "trivy": {"command": ["trivy"], "timeout_seconds": 900,
;;;;             "max_output_chars": 20000, "max_findings": 200,
;;;;             "severity": "unknown", "cache_dir": "", "offline": false}
;;;; A vetoed section ("enabled": false) installs nothing. Trivy needs no
;;;; account; a private registry's credentials stay in Docker's own config.

(in-package #:nodecode-trivy)

(defparameter +primer+
  "Trivy is available through the nodecode-trivy cell: six tools that run the Trivy CLI on this
machine. Every local path they take is absolute - call (sh \"pwd\") first.
  trivy_fs         a project directory or file: vulnerable dependencies from its lockfiles and
                   hard-coded secrets; add misconfig or license to scanners for more.
  trivy_image      a container image by reference, or an image tarball as input.
  trivy_repo       a git repository by https URL (Trivy clones it) or a local checkout.
  trivy_config     IaC misconfigurations: Dockerfile, Kubernetes, Helm, Terraform,
                   CloudFormation, ARM. Offline, from Trivy's bundled checks.
  trivy_sbom       write a CycloneDX or SPDX SBOM of a directory, image or repository to a file.
  trivy_sbom_scan  known vulnerabilities in an existing CycloneDX or SPDX SBOM.
Each answers the command it ran, how it ended, then one summary line (findings by kind and
severity) and every target with its findings worst first, one line each: a vulnerability as
id, package, installed version, fixed version and title; a misconfiguration as its check id,
lines, message and fix. A secret is named by its rule and line only: the matched text is never
shown, so open the file to see it, and never paste a found secret back into the conversation.
How to work: scan what the operator named, high or critical first on a large tree (severity),
read the findings, fix what they agree to (upgrade to the fixed version, rotate a leaked
secret and remove it from history, change the flagged config), then run the same scan again
and report the before and after counts. ignore_unfixed hides what no upgrade can fix yet.
The first scan downloads Trivy's vulnerability database (some hundreds of MB) into its cache;
skip_db_update, or the section's offline, scans with the cached one. Scans run locally: no
code leaves the machine; a remote image or repository is pulled from where it lives.
The operator reads Trivy's version and database with /trivy and refreshes the database with
/trivy update."
  "What (help :trivy) answers while the cell runs.")

;;; --- the operator's command --------------------------------------------------

(defun run-command (args session-id)
  "One /trivy invocation: nothing for Trivy's version and database, or
update to download the newest vulnerability database."
  (declare (ignore session-id))
  (let ((word (string-downcase (nlk:trimmed (or args "")))))
    (cond ((member word '("" "status" "version") :test #'string=)
           (run-tool (append (setting :command) (list "--version"))
                     :note "the Trivy CLI's version and its databases"))
          ((string= word "update")
           (run-tool (command-line "image" (append (common-flags "json") (list "--download-db-only")))
                     :note "the newest vulnerability database, into Trivy's cache"))
          (t (format nil "/trivy takes nothing for its version, or update; it read ~s" (or args ""))))))

(nle:define-cell trivy
  (:section ("trivy")
    (:guide "install Trivy (https://trivy.dev/latest/getting-started/installation/) so `trivy` is on PATH, or set command to its absolute path; no account is needed")
    ("command" :list :default '("trivy")
     :doc "the argv prefix that runs Trivy: [\"trivy\"] for an install on PATH, or the binary's absolute path")
    ("timeout_seconds" :integer :default 900 :min 1
     :doc "one Trivy run's ceiling; its whole process tree is killed past it")
    ("max_output_chars" :integer :default 20000 :min 500
     :doc "how much one tool answer carries")
    ("max_findings" :integer :default 200 :min 1
     :doc "how many finding lines one answer lists; the summary line counts every one")
    ("severity" :choice :options '("unknown" "low" "medium" "high" "critical") :default "unknown"
     :doc "the floor a scan reports when its call names none; unknown reports everything")
    ("cache_dir" :string :default ""
     :doc "an absolute folder for Trivy's databases and cache instead of its default (~/.cache/trivy)")
    ("offline" :boolean :default nil
     :doc "scan with the cached databases only and make no lookups beside them; refresh with /trivy update"))
  (:help :trivy
         "trivy: scan directories, images, repositories, IaC and SBOMs for vulnerabilities, secrets and misconfigurations with Trivy - (help :trivy)"
         +primer+)
  (:tool "trivy_fs" (nlk:contract 'fs-scan) #'fs-scan)
  (:tool "trivy_image" (nlk:contract 'image-scan) #'image-scan)
  (:tool "trivy_repo" (nlk:contract 'repo-scan) #'repo-scan)
  (:tool "trivy_config" (nlk:contract 'config-scan) #'config-scan)
  (:tool "trivy_sbom" (nlk:contract 'sbom) #'sbom)
  (:tool "trivy_sbom_scan" (nlk:contract 'sbom-scan) #'sbom-scan)
  (:command "trivy" 'run-command
            :description "Trivy: its version and database, or update the database"
            :session nil))
