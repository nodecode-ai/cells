;;;; tools.lisp --- the six scan tools, and the Trivy flags each one carries.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Each tool is one declaration (NLK:DEFINE-CONTRACT) of the arguments a
;;;; model may pass, and one body that turns the record into a Trivy command
;;;; line. The declaration is the shape the provider is shown and the shape
;;;; the body reads, so the two cannot drift.

(in-package #:nodecode-trivy)

(defparameter +scanners+ '("vuln" "misconfig" "secret" "license")
  "The scanners a call may name.")

(defparameter +image-sources+ '("docker" "containerd" "podman" "remote")
  "Where trivy image may look for an image.")

;;; --- trivy_fs -------------------------------------------------------------

(nlk:define-contract fs-scan
  (:doc "Scan a local project directory or file with trivy fs: known-vulnerable dependencies read from its lockfiles, and hard-coded secrets; IaC misconfigurations and licenses when scanners names them.")
  ("path" :text :required t :doc "the absolute path of the directory or file to scan")
  ("scanners" :array :of :string
   :doc "any of vuln, secret, misconfig, license; Trivy's default for a filesystem is vuln and secret")
  ("severity" :string :options '("unknown" "low" "medium" "high" "critical") :doc "report only findings at or above this severity; the trivy section's severity when omitted")
  ("ignore_unfixed" :boolean :doc "leave out vulnerabilities that have no fixed version yet")
  ("include_dev_deps" :boolean :doc "include development dependencies (npm, yarn, pnpm, Gradle)")
  ("skip_dirs" :array :of :string :doc "directories to leave out, globs allowed, e.g. node_modules or **/testdata")
  ("skip_files" :array :of :string :doc "files to leave out, globs allowed")
  ("skip_db_update" :boolean :doc "scan with the cached vulnerability database, without downloading a newer one"))

(defun fs-scan (call)
  "trivy_fs: trivy fs over one absolute path."
  (run-tool (command-line "fs"
                          (append (common-flags "json")
                                  (joined "--scanners" (strings (fs-scan-scanners call) "scanners" +scanners+))
                                  (severity-flags (fs-scan-severity call))
                                  (switch "--ignore-unfixed" (fs-scan-ignore-unfixed call))
                                  (switch "--include-dev-deps" (fs-scan-include-dev-deps call))
                                  (joined "--skip-dirs" (strings (fs-scan-skip-dirs call) "skip_dirs"))
                                  (joined "--skip-files" (strings (fs-scan-skip-files call) "skip_files"))
                                  (database-flags (fs-scan-skip-db-update call)))
                          (absolute (fs-scan-path call)))
            :report #'scan-report))

;;; --- trivy_image ----------------------------------------------------------

(nlk:define-contract image-scan
  (:doc "Scan a container image with trivy image: vulnerable OS packages and application dependencies in its layers, and secrets baked into them. Name the image, or give input, the absolute path of an image tarball (docker save or OCI layout).")
  ("image" :string :doc "the image reference, e.g. python:3.12-slim or ghcr.io/org/app:1.4; leave out when input is given")
  ("input" :string :doc "the absolute path of an image tarball to scan instead of a named image")
  ("scanners" :array :of :string
   :doc "any of vuln, secret, misconfig, license; Trivy's default for an image is vuln and secret")
  ("severity" :string :options '("unknown" "low" "medium" "high" "critical") :doc "report only findings at or above this severity; the trivy section's severity when omitted")
  ("ignore_unfixed" :boolean :doc "leave out vulnerabilities that have no fixed version yet")
  ("platform" :string :doc "the platform of a multi-architecture image, e.g. linux/arm64")
  ("image_src" :array :of :string
   :doc "where to look for the image, in order: any of docker, containerd, podman, remote")
  ("skip_dirs" :array :of :string :doc "directories inside the image to leave out")
  ("skip_files" :array :of :string :doc "files inside the image to leave out")
  ("skip_db_update" :boolean :doc "scan with the cached vulnerability database, without downloading a newer one"))

(defun image-scan (call)
  "trivy_image: trivy image over one reference or one tarball."
  (let ((image (image-scan-image call))
        (input (image-scan-input call)))
    (when (eq (blank-p image) (blank-p input))
      (fail "trivy_image takes exactly one of image (a reference) or input (an absolute tarball path)"))
    (run-tool (command-line "image"
                            (append (common-flags "json")
                                    (joined "--scanners" (strings (image-scan-scanners call) "scanners" +scanners+))
                                    (severity-flags (image-scan-severity call))
                                    (switch "--ignore-unfixed" (image-scan-ignore-unfixed call))
                                    (option "--platform" (image-scan-platform call))
                                    (joined "--image-src" (strings (image-scan-image-src call) "image_src" +image-sources+))
                                    (joined "--skip-dirs" (strings (image-scan-skip-dirs call) "skip_dirs"))
                                    (joined "--skip-files" (strings (image-scan-skip-files call) "skip_files"))
                                    (database-flags (image-scan-skip-db-update call))
                                    (unless (blank-p input)
                                      (list (format nil "--input=~a" (absolute input :what "input")))))
                            (and (blank-p input) (positional image "image")))
              :report #'scan-report)))

;;; --- trivy_repo -----------------------------------------------------------

(nlk:define-contract repo-scan
  (:doc "Scan a git repository with trivy repo: Trivy clones a remote one itself (https URL) or reads a local checkout, then scans it as trivy fs would.")
  ("repo" :text :required t
   :doc "an https:// repository URL, or the absolute path of a local git checkout")
  ("branch" :string :doc "the branch to scan instead of the default one")
  ("tag" :string :doc "the tag to scan")
  ("commit" :string :doc "the commit to scan")
  ("scanners" :array :of :string
   :doc "any of vuln, secret, misconfig, license; Trivy's default for a repository is vuln and secret")
  ("severity" :string :options '("unknown" "low" "medium" "high" "critical") :doc "report only findings at or above this severity; the trivy section's severity when omitted")
  ("ignore_unfixed" :boolean :doc "leave out vulnerabilities that have no fixed version yet")
  ("include_dev_deps" :boolean :doc "include development dependencies (npm, yarn, pnpm, Gradle)")
  ("skip_dirs" :array :of :string :doc "directories to leave out, globs allowed")
  ("skip_files" :array :of :string :doc "files to leave out, globs allowed")
  ("skip_db_update" :boolean :doc "scan with the cached vulnerability database, without downloading a newer one"))

(defun repository (value)
  "VALUE as trivy repo takes it: an https or http URL as written, else an
absolute local path."
  (let ((text (positional value "repo")))
    (if (or (uiop:string-prefix-p "https://" text) (uiop:string-prefix-p "http://" text))
        text
        (absolute text :what "repo (a URL or a local checkout)"))))

(defun repo-scan (call)
  "trivy_repo: trivy repo over one URL or local checkout."
  (when (< 1 (count-if-not #'blank-p (list (repo-scan-branch call) (repo-scan-tag call) (repo-scan-commit call))))
    (fail "trivy_repo takes at most one of branch, tag and commit"))
  (run-tool (command-line "repo"
                          (append (common-flags "json")
                                  (option "--branch" (repo-scan-branch call))
                                  (option "--tag" (repo-scan-tag call))
                                  (option "--commit" (repo-scan-commit call))
                                  (joined "--scanners" (strings (repo-scan-scanners call) "scanners" +scanners+))
                                  (severity-flags (repo-scan-severity call))
                                  (switch "--ignore-unfixed" (repo-scan-ignore-unfixed call))
                                  (switch "--include-dev-deps" (repo-scan-include-dev-deps call))
                                  (joined "--skip-dirs" (strings (repo-scan-skip-dirs call) "skip_dirs"))
                                  (joined "--skip-files" (strings (repo-scan-skip-files call) "skip_files"))
                                  (database-flags (repo-scan-skip-db-update call)))
                          (repository (repo-scan-repo call)))
            :report #'scan-report))

;;; --- trivy_config ---------------------------------------------------------

(nlk:define-contract config-scan
  (:doc "Scan infrastructure-as-code with trivy config for misconfigurations: Dockerfiles, Kubernetes manifests, Helm charts, Terraform, CloudFormation, Azure ARM. Runs entirely offline from Trivy's bundled checks.")
  ("path" :text :required t :doc "the absolute path of the directory or file to check")
  ("severity" :string :options '("unknown" "low" "medium" "high" "critical") :doc "report only findings at or above this severity; the trivy section's severity when omitted")
  ("skip_dirs" :array :of :string :doc "directories to leave out, globs allowed")
  ("skip_files" :array :of :string :doc "files to leave out, globs allowed"))

(defun config-scan (call)
  "trivy_config: trivy config over one absolute path."
  (run-tool (command-line "config"
                          (append (common-flags "json")
                                  (severity-flags (config-scan-severity call))
                                  (joined "--skip-dirs" (strings (config-scan-skip-dirs call) "skip_dirs"))
                                  (joined "--skip-files" (strings (config-scan-skip-files call) "skip_files")))
                          (absolute (config-scan-path call)))
            :report #'scan-report))

;;; --- trivy_sbom -----------------------------------------------------------

(nlk:define-contract sbom
  (:doc "Write a software bill of materials of a directory, image or repository with Trivy, as CycloneDX or SPDX JSON, to a file; answers where it went and how many components it lists.")
  ("target" :text :required t
   :doc "what to inventory: an absolute directory path (kind fs), an image reference (kind image) or a repository URL (kind repo)")
  ("kind" :string :options '("fs" "image" "repo") :default "fs" :doc "what target is; fs unless the call says otherwise")
  ("format" :string :slot output-format :options '("cyclonedx" "spdx-json") :default "cyclonedx" :doc "the SBOM format")
  ("output" :text :required t :doc "the absolute path of the file to write")
  ("overwrite" :boolean :doc "replace output when it already exists"))

(defun sbom (call)
  "trivy_sbom: one SBOM, written to the absolute path the call names."
  (let* ((kind (or (sbom-kind call) "fs"))
         (format (or (sbom-output-format call) "cyclonedx"))
         (output (absolute (sbom-output call) :what "output"))
         (target (cond ((equal kind "fs") (absolute (sbom-target call) :what "target"))
                       ((equal kind "repo") (repository (sbom-target call)))
                       (t (positional (sbom-target call) "target")))))
    (when (and (probe-file output) (not (eq (sbom-overwrite call) t)))
      (fail "~a already exists: pass overwrite true to replace it, or name another file" output))
    (unless (uiop:directory-exists-p (uiop:pathname-directory-pathname output))
      (fail "the folder of ~a does not exist" output))
    (let ((argv (command-line kind
                              (append (common-flags format) (list (format nil "--output=~a" output)))
                              target)))
      (multiple-value-bind (out err status) (funcall *run* argv)
        (answer argv out err status
                :note (and (eql status 0) (sbom-report output format)))))))

;;; --- trivy_sbom_scan ------------------------------------------------------

(nlk:define-contract sbom-scan
  (:doc "Scan an existing SBOM (CycloneDX or SPDX, JSON) with trivy sbom for known vulnerabilities in the components it lists.")
  ("path" :text :required t :doc "the absolute path of the SBOM file")
  ("severity" :string :options '("unknown" "low" "medium" "high" "critical") :doc "report only findings at or above this severity; the trivy section's severity when omitted")
  ("ignore_unfixed" :boolean :doc "leave out vulnerabilities that have no fixed version yet")
  ("skip_db_update" :boolean :doc "scan with the cached vulnerability database, without downloading a newer one"))

(defun sbom-scan (call)
  "trivy_sbom_scan: trivy sbom over one SBOM file."
  (run-tool (command-line "sbom"
                          (append (common-flags "json")
                                  (severity-flags (sbom-scan-severity call))
                                  (switch "--ignore-unfixed" (sbom-scan-ignore-unfixed call))
                                  (database-flags (sbom-scan-skip-db-update call)))
                          (absolute (sbom-scan-path call)))
            :report #'scan-report))
