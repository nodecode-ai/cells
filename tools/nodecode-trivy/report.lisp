;;;; report.lisp --- Trivy's JSON report, read down to one line per finding.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Trivy's --format json is one document: {ArtifactName, ArtifactType,
;;;; Results: [{Target, Class, Type, Vulnerabilities, Misconfigurations,
;;;; Secrets, Licenses}]}. The raw document is large and repeats itself, so a
;;;; tool answers a summary line, then each target with its findings worst
;;;; first, one line each, up to the section's max_findings.
;;;;
;;;; A secret finding carries the matched line (Match) and the code around it
;;;; (Code). Neither is read here: a secret is answered as its rule, its title
;;;; and its line number, so a scan never copies a credential into the
;;;; conversation. Nor is the raw document ever the answer when it parses.

(in-package #:nodecode-trivy)

(defun field (object &rest keys)
  "The value at KEYS down OBJECT's decoded JSON objects, NIL for a missing
key or a JSON null."
  (dolist (key keys)
    (setf object (and (hash-table-p object) (gethash key object))))
  (if (eq object :null) nil object))

(defun text (object &rest keys)
  "The value at KEYS as a one-line string, or NIL when there is none."
  (let ((value (apply #'field object keys)))
    (cond ((and (stringp value) (plusp (length (nlk:trimmed value))))
           (nlk:one-line value))
          ((realp value) (princ-to-string value))
          (t nil))))

(defun items (object &rest keys)
  "The JSON array at KEYS as a list, empty when there is none."
  (let ((value (apply #'field object keys)))
    (if (and (vectorp value) (not (stringp value))) (coerce value 'list) '())))

(defun brief (text &optional (limit 160))
  "TEXT on one line, cut at LIMIT characters."
  (and text (nlk:clip (nlk:one-line text) limit)))

(defun words (&rest parts)
  "PARTS that are not NIL, joined by spaces."
  (format nil "~{~a~^ ~}" (remove nil parts)))

(defparameter +ranks+ '("CRITICAL" "HIGH" "MEDIUM" "LOW" "UNKNOWN")
  "Trivy's severities, worst first.")

(defun rank (severity)
  "SEVERITY's place in +RANKS+, UNKNOWN for one Trivy did not name."
  (or (position (string-upcase (or severity "")) +ranks+ :test #'string=) 4))

(defun severity-of (finding)
  "FINDING's severity, upper case, UNKNOWN when it carries none."
  (string-upcase (or (text finding "Severity") "UNKNOWN")))

(defun vulnerability-line (finding)
  "A vulnerability: severity, id, package and version, its fix, its title."
  (let ((fixed (text finding "FixedVersion")))
    (words (severity-of finding)
           (or (text finding "VulnerabilityID") "?")
           (or (text finding "PkgName") "?")
           (or (text finding "InstalledVersion") "?")
           (if fixed (format nil "-> fixed in ~a" fixed) "(no fixed version)")
           (let ((title (brief (text finding "Title")))) (and title (format nil "- ~a" title)))
           (text finding "PrimaryURL"))))

(defun misconfiguration-line (finding)
  "A misconfiguration: severity, check id, where, what and the fix."
  (let ((start (text finding "CauseMetadata" "StartLine"))
        (end (text finding "CauseMetadata" "EndLine")))
    (words (severity-of finding) "misconfig"
           (or (text finding "AVDID") (text finding "ID") "?")
           (and start (if (and end (string/= start end))
                          (format nil "(lines ~a-~a)" start end)
                          (format nil "(line ~a)" start)))
           (let ((title (brief (text finding "Title")))) (and title (format nil "- ~a" title)))
           (let ((message (brief (text finding "Message")))) (and message (format nil "- ~a" message)))
           (let ((fix (brief (text finding "Resolution")))) (and fix (format nil "Fix: ~a" fix))))))

(defun secret-line (finding)
  "A secret: severity, rule, title and line; never the matched text."
  (words (severity-of finding) "secret"
         (or (text finding "RuleID") "?")
         (let ((title (brief (text finding "Title")))) (and title (format nil "(~a)" title)))
         (let ((line (text finding "StartLine"))) (and line (format nil "at line ~a" line)))))

(defun license-line (finding)
  "A license finding: severity, license, the package that carries it."
  (words (severity-of finding) "license"
         (or (text finding "Name") "?")
         (let ((package (text finding "PkgName"))) (and package (format nil "on ~a" package)))
         (let ((category (text finding "Category"))) (and category (format nil "(~a)" category)))))

(defun failed-p (finding)
  "True unless FINDING is a misconfiguration check that passed."
  (not (member (text finding "Status") '("PASS" "EXCEPTION") :test #'equal)))

(defun scan-report (json)
  "The answer one Trivy JSON report makes: a summary line, then each target
that has findings with them worst first, up to max_findings lines. JSON that
does not parse is answered as it came, cut short."
  (let ((document (handler-case (nlk:decode-json json) (error () nil))))
    (unless (hash-table-p document)
      (return-from scan-report
        (format nil "Trivy's output was not its JSON report:~%~a" (nlk:clip json 2000))))
    (let ((limit (setting :max-findings))
          (counts (list :vulnerability 0 :misconfiguration 0 :secret 0 :license 0))
          (severities (make-hash-table :test 'equal))
          (sections '())
          (targets 0))
      (dolist (result (items document "Results"))
        (incf targets)
        (let ((findings '()))
          (flet ((add (kind finding line)
                   (incf (getf counts kind))
                   (incf (gethash (severity-of finding) severities 0))
                   (push (cons (rank (severity-of finding)) line) findings)))
            (dolist (finding (items result "Vulnerabilities"))
              (add :vulnerability finding (vulnerability-line finding)))
            (dolist (finding (items result "Misconfigurations"))
              (when (failed-p finding)
                (add :misconfiguration finding (misconfiguration-line finding))))
            (dolist (finding (items result "Secrets"))
              (add :secret finding (secret-line finding)))
            (dolist (finding (items result "Licenses"))
              (add :license finding (license-line finding))))
          (when findings
            (push (cons (words (or (text result "Target") "?")
                               (let ((type (or (text result "Type") (text result "Class"))))
                                 (and type (format nil "(~a)" type))))
                        (mapcar #'cdr (stable-sort (nreverse findings) #'< :key #'car)))
                  sections))))
      (let ((total (loop for (nil count) on counts by #'cddr sum count))
            (listed 0))
        (with-output-to-string (stream)
          (format stream "~a~@[ (~a)~]: ~d finding~:p in ~d target~:p - ~d vulnerabilit~:@p, ~d misconfiguration~:p, ~d secret~:p, ~d license finding~:p"
                  (or (text document "ArtifactName") "?") (text document "ArtifactType")
                  total targets
                  (getf counts :vulnerability) (getf counts :misconfiguration)
                  (getf counts :secret) (getf counts :license))
          (let ((by (loop for level in +ranks+
                          for count = (gethash level severities 0)
                          when (plusp count) collect (format nil "~a ~d" level count))))
            (when by (format stream "; ~{~a~^, ~}" by)))
          (terpri stream)
          (when (plusp (getf counts :secret))
            (format stream "Secrets are named by rule and line only; the matched text is never shown here - open the file to see it.~%"))
          (dolist (section (nreverse sections))
            (when (< listed limit)
              (format stream "== ~a~%" (car section))
              (dolist (line (cdr section))
                (when (< listed limit)
                  (format stream "  ~a~%" line)
                  (incf listed)))))
          (when (> total listed)
            (format stream "... ~d more finding~:p not listed (the trivy section's max_findings, ~d): narrow severity or scanners, or raise it~%"
                    (- total listed) limit)))))))

(defun sbom-report (path format)
  "What an SBOM Trivy wrote to PATH holds: its component or package count."
  (let* ((json (handler-case (uiop:read-file-string path) (error () nil)))
         (document (and json (handler-case (nlk:decode-json json) (error () nil)))))
    (cond ((null json) (format nil "no SBOM was written to ~a" path))
          ((not (hash-table-p document))
           (format nil "wrote ~a (~d bytes), which is not JSON" path (length json)))
          ((equal format "cyclonedx")
           (format nil "wrote a CycloneDX ~a SBOM to ~a: ~d component~:p"
                   (or (text document "specVersion") "?") path
                   (length (items document "components"))))
          (t
           (format nil "wrote an ~a SBOM to ~a: ~d package~:p"
                   (or (text document "spdxVersion") "SPDX") path
                   (length (items document "packages")))))))
