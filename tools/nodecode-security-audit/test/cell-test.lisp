;;;; cell-test.lisp --- security-audit reads as a knowledge cell with its
;;;; skill definition and companion audit guides beside it.
;;;;
;;;; SPDX-License-Identifier: MIT

(in-package #:nodecode.test)

(define-test-slice "security-audit" "SECURITY-AUDIT-CELL-")

(defparameter +sa-folder+ (asdf:system-source-directory "nodecode-security-audit")
  "The cell's own folder, as ASDF found it.")

(defun sa-entries ()
  "The knowledge entries read out of security-audit.lisp without evaluating it."
  (let ((path (merge-pathnames "security-audit.lisp" +sa-folder+)))
    (nodecode.kernel::file-knowledge-entries
     path +sa-folder+ "security-audit" (or (file-write-date path) 0))))

(deftest security-audit-cell-is-a-knowledge-folder ()
  (is (uiop:directory-exists-p +sa-folder+) "the cell's folder exists")
  (is (nlk:knowledge-folder-p +sa-folder+) "the folder reads as a knowledge cell")
  (let ((system (asdf:find-system "nodecode-security-audit")))
    (is (typep system 'nodecode.kernel:layer) "its system is the kernel LAYER class")
    (is (null (asdf:component-children system)) "it has no compiled components")))

(deftest security-audit-cell-registers-skill-entry ()
  (let ((entries (sa-entries)))
    (is (= 1 (length entries)) "security-audit.lisp defines one skill")
    (let ((entry (first entries)))
      (when entry
        (is (string= "security-audit" (nlk:knowledge-entry-name entry)) "named security-audit")
        (is (string= "DEFINE-SKILL" (nlk:knowledge-entry-operator entry)) "operator is DEFINE-SKILL")
        (is (> (length (or (nlk:knowledge-entry-description entry) "")) 40) "carries a descriptive sentence")
        (let ((origin (nlk:knowledge-entry-origin entry)))
          (is (string= "github.com/cloudflare/security-audit-skill" origin) "credits Cloudflare's security-audit-skill"))
        (let ((text (nlk:knowledge-help-text entry)))
          (is (search "security-audit" (string-downcase text)) "help text names the skill")
          (is (> (length text) 200) "help text carries full guidance"))))))

(deftest security-audit-cell-ships-companion-skill-files ()
  (let ((skill-md (merge-pathnames "skill/SKILL.md" +sa-folder+)))
    (is (uiop:file-exists-p skill-md) "companion skill/SKILL.md sits beside security-audit.lisp")
    (when (uiop:file-exists-p skill-md)
      (is (> (length (uiop:read-file-string skill-md)) 200) "skill/SKILL.md is non-empty"))))
