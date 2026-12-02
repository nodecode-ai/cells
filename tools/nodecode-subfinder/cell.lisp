;;;; cell.lisp --- the primer, the section, the /subfinder command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "subfinder": {"command": ["subfinder"], "timeout_seconds": 900,
;;;;                 "max_output_chars": 20000, "max_hosts": 500,
;;;;                 "rate_limit": 0, "provider_config": ""}
;;;; A vetoed section ("enabled": false) installs nothing. API keys for the
;;;; sources that need them stay in subfinder's own provider config file;
;;;; this section only names where it is.

(in-package #:nodecode-subfinder)

(defparameter +primer+
  "subfinder is available through the nodecode-subfinder cell: passive subdomain discovery with
ProjectDiscovery's subfinder on this machine.
  subfinder_enum     the subdomains of one or more domains, from passive sources only
                     (certificate transparency, DNS datasets, search APIs).
  subfinder_sources  the sources it can ask; * marks one that needs an API key.
An answer lists each host once, under the domain it was found for, with every source that
named it. Nothing reaches the domain's own servers: the sources are third parties. resolve
checks every name in DNS and keeps only the live ones, with their address, which does send DNS
queries for each name.
How to work: enumerate only domains the operator owns or is authorized to assess, and say which
you are about to enumerate. Narrow a large answer with match or filter rather than raising
max_hosts. A host found here is a lead, not permission: probing or scanning it is a separate
step that needs the same authorization.
Most sources answer without a key; the ones marked * need one in subfinder's provider config
(~/.config/subfinder/provider-config.yaml, or the file the section's provider_config names),
which the operator fills in by hand. The operator reads subfinder's version with /subfinder."
  "What (help :subfinder) answers while the cell runs.")

(defun run-command (args session-id)
  "One /subfinder invocation: the CLI's version."
  (declare (ignore session-id))
  (if (member (string-downcase (nlk:trimmed (or args ""))) '("" "version" "status") :test #'string=)
      (multiple-value-call #'version-line (funcall *run* (append (setting :command) (list "-version" "-nc"))))
      (format nil "/subfinder takes nothing, and answers subfinder's version; it read ~s" args)))

(nle:define-cell subfinder
  (:section ("subfinder")
    (:guide "install subfinder (https://github.com/projectdiscovery/subfinder/releases) so `subfinder` is on PATH, or set command to its absolute path; most sources need no key")
    ("command" :list :default '("subfinder")
     :doc "the argv prefix that runs subfinder: [\"subfinder\"] for an install on PATH, or the binary's absolute path")
    ("timeout_seconds" :integer :default 900 :min 1
     :doc "one run's ceiling; its whole process tree is killed past it")
    ("max_output_chars" :integer :default 20000 :min 500
     :doc "how much one tool answer carries")
    ("max_hosts" :integer :default 500 :min 1
     :doc "how many host lines one answer lists; the count above them covers every one")
    ("rate_limit" :integer :default 0 :min 0
     :doc "requests per second across all sources; 0 leaves subfinder's own pacing")
    ("provider_config" :string :default ""
     :doc "an absolute path of subfinder's provider-config.yaml (the API keys) instead of its default"))
  (:help :subfinder
         "subfinder: passive subdomain discovery with subfinder - (help :subfinder)"
         +primer+)
  (:tool "subfinder_enum" (nlk:contract 'enum) #'enum)
  (:tool "subfinder_sources"
         (no-arguments "The passive sources subfinder can ask; a name marked * needs an API key in subfinder's own provider config before it answers anything.")
         #'list-sources)
  (:command "subfinder" 'run-command
            :description "subfinder: its version"
            :session nil))
