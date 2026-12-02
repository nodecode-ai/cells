;;;; cell.lisp --- the primer, the section, the /semgrep command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "semgrep": {"command": ["semgrep"], "default_config": ["p/default"],
;;;;               "severity": "low", "timeout_seconds": 900,
;;;;               "max_output_chars": 20000, "max_findings": 200,
;;;;               "max_target_bytes": 1000000, "jobs": 0, "rule_timeout": 5,
;;;;               "use_login": false}
;;;; A vetoed section ("enabled": false) installs nothing. Semgrep needs no
;;;; account for registry rules; a login is ignored unless use_login is on.

(in-package #:nodecode-semgrep)

(defparameter +primer+
  "Semgrep is available through the nodecode-semgrep cell: static analysis of local code with the
Semgrep CLI on this machine. Every path it takes is absolute - call (sh \"pwd\") first.
  semgrep_scan      scan files or folders with registry rulesets (p/default, p/owasp-top-ten,
                    p/secrets, p/python, p/javascript, p/golang...) or local rule files;
                    filter by severity, include/exclude globs and rule ids.
  semgrep_validate  check local rule files before scanning with them.
Each answers the command it ran, how it ended, a summary line (findings by severity, files),
then one line per finding, worst first: severity, rule id, file:line, the rule's own message
and its CWE / OWASP class. The matched code is never shown, and a message is the rule's text
with its $METAVARIABLES unfilled, since Semgrep fills them with the matched code (a secret, for
a secrets rule): open the file at the line to see it, and never paste a found secret back into
the conversation. config auto is refused (it needs metrics on); scans send no metrics.
How to work: scan what the operator named with p/default first (or the language's ruleset),
narrow with severity high on a large tree, read the findings, fix what they agree to, then run
the same scan again and report the before and after counts. A registry ruleset is downloaded
from semgrep.dev on each scan; the code itself never leaves the machine.
The operator reads Semgrep's version with /semgrep."
  "What (help :semgrep) answers while the cell runs.")

(defun run-command (args session-id)
  "One /semgrep invocation: the CLI's version."
  (declare (ignore session-id))
  (if (member (string-downcase (nlk:trimmed (or args ""))) '("" "version" "status") :test #'string=)
      (scrub (with-run-folder (folder) (version folder)))
      (format nil "/semgrep takes nothing, and answers Semgrep's version; it read ~s" args)))

(nle:define-cell semgrep
  (:section ("semgrep")
    (:guide "install Semgrep (https://semgrep.dev/docs/getting-started/quickstart: pipx install semgrep or brew install semgrep) so `semgrep` is on PATH, or set command to its absolute path; no account is needed")
    ("command" :list :default '("semgrep")
     :doc "the argv prefix that runs Semgrep: [\"semgrep\"] for an install on PATH, or the binary's absolute path")
    ("default_config" :list :default '("p/default")
     :doc "the rules a scan uses when its call names none: registry rulesets p/NAME, rules r/RULE-ID, or absolute paths of local rule files")
    ("severity" :choice :options '("low" "medium" "high" "critical") :default "low"
     :doc "the floor a scan reports when its call names none; low reports everything")
    ("timeout_seconds" :integer :default 900 :min 1
     :doc "one Semgrep run's ceiling; its whole process tree is killed past it")
    ("max_output_chars" :integer :default 20000 :min 500
     :doc "how much one tool answer carries")
    ("max_findings" :integer :default 200 :min 1
     :doc "how many finding lines one answer lists, and a call's ceiling; the summary line counts every one")
    ("max_target_bytes" :integer :default 1000000 :min 0
     :doc "files larger than this many bytes are skipped, and a call's ceiling; 0 sets no limit")
    ("jobs" :integer :default 0 :min 0
     :doc "how many rules or files run at once, and a call's ceiling; 0 leaves Semgrep's own (one per CPU)")
    ("rule_timeout" :integer :default 5 :min 0
     :doc "seconds one rule may spend on one file, and a call's ceiling; 0 sets no limit")
    ("use_login" :boolean :default nil
     :doc "let a `semgrep login' or SEMGREP_APP_TOKEN on this machine apply to scans (Pro rules, Pro engine); off, every run is anonymous"))
  (:help :semgrep
         "semgrep: static analysis of local code with Semgrep's registry or local rules - (help :semgrep)"
         +primer+)
  (:tool "semgrep_scan" (nlk:contract 'scan) #'scan)
  (:tool "semgrep_validate" (nlk:contract 'validate) #'validate)
  (:command "semgrep" 'run-command
            :description "Semgrep: its version"
            :session nil))
