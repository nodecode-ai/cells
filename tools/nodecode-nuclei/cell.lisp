;;;; cell.lisp --- the primer, the section, the /nuclei command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "nuclei": {"command": ["nuclei"], "scope": ["*.example.com"],
;;;;              "timeout_seconds": 1800, "max_output_chars": 20000,
;;;;              "max_findings": 200, "rate_limit": 50, "concurrency": 10,
;;;;              "exclude_tags": ["dos", "intrusive"], "interactsh": false}
;;;; A vetoed section ("enabled": false) installs nothing. scope is the
;;;; operator's list of what they are authorized to test; empty, every scan
;;;; is refused.

(in-package #:nodecode-nuclei)

(defparameter +primer+
  "Nuclei is available through the nodecode-nuclei cell: ProjectDiscovery's template scanner on this
machine, run against live targets.
  nuclei_scan       run templates against targets: known CVEs, misconfigurations, exposed
                    panels and files, default logins. Narrow it with tags, template_ids,
                    templates, severity or protocol_types.
  nuclei_templates  list the installed templates a filter selects, without scanning.
A scan sends real requests to the target, so it only reaches hosts inside the nuclei section's
scope, which the operator sets to what they are authorized to test; a target outside it is
refused and you cannot widen it. Ask the operator before the first scan of a session, say
which targets and templates you are about to run, and never aim a scan at a host found by
enumeration unless it is in scope.
An answer counts the findings by severity, then lists each, worst first: severity, template id
and name, where it matched, the matcher, and the values it extracted. A template that hunts
credentials (tags such as token, secret, exposure) has its extracted values counted, never
shown: never paste a found secret into the conversation; tell the operator to rotate it.
Every run is contained: no request or response bodies in the output, no code, file,
headless or javascript templates, no out-of-band interaction server unless the section
allows it, no update check, redirects only on the same host, and no connections into a
local or private network unless the scan's targets are scoped ones (never mixed with public
targets). A target is one host: an http(s) URL, host or host:port, never a comma list, a
host/NN network or an AS number. Templates are local: a template URL is refused. The section's rate_limit and concurrency are ceilings a call may only lower;
exclude_tags (dos and intrusive by default) are always left out.
How to work: start narrow (template_ids for a CVE, or tags like tech or panel with severity),
read the findings, confirm one by hand before reporting it, then widen if asked.
The operator reads Nuclei's version with /nuclei and updates the templates with /nuclei update."
  "What (help :nuclei) answers while the cell runs.")

(defun run-command (args session-id)
  "One /nuclei invocation: the version, or update for the templates."
  (declare (ignore session-id))
  (let ((word (string-downcase (nlk:trimmed (or args "")))))
    (cond ((member word '("" "version" "status") :test #'string=)
           (multiple-value-call #'version-line (funcall *run* (append (setting :command) (list "-version" "-nc")))))
          ((string= word "update")
           (run-tool (append (setting :command) (list "-ut" "-silent" "-nc"))
                     :note "the newest released nuclei-templates, into Nuclei's templates folder"))
          (t (format nil "/nuclei takes nothing for its version, or update for the templates; it read ~s" args)))))

(nle:define-cell nuclei
  (:section ("nuclei")
    (:guide "install Nuclei (https://github.com/projectdiscovery/nuclei/releases), run /nuclei update once for the templates, and list what you are authorized to test under scope; an empty scope refuses every scan")
    ("command" :list :default '("nuclei")
     :doc "the argv prefix that runs Nuclei: [\"nuclei\"] for an install on PATH, or the binary's absolute path")
    ("scope" :list :default '()
     :doc "the hosts (app.example.com), *.domains, addresses and address blocks (192.0.2.0/24, 2001:db8::/32) scans may reach; only what you are authorized to test")
    ("timeout_seconds" :integer :default 1800 :min 1
     :doc "one Nuclei run's ceiling; its whole process tree is killed past it")
    ("max_output_chars" :integer :default 20000 :min 500
     :doc "how much one tool answer carries")
    ("max_findings" :integer :default 200 :min 1
     :doc "how many finding lines one answer lists; the count above them covers every one")
    ("rate_limit" :integer :default 50 :min 1
     :doc "requests per second, the ceiling a call may lower")
    ("concurrency" :integer :default 10 :min 1
     :doc "templates in parallel, the ceiling a call may lower")
    ("exclude_tags" :list :default '("dos" "intrusive")
     :doc "template tags every scan leaves out")
    ("interactsh" :boolean :default nil
     :doc "let out-of-band templates use Nuclei's public interaction servers (oast.*); off sends nothing to them"))
  (:help :nuclei
         "nuclei: template vulnerability scans with Nuclei, inside the operator's scope - (help :nuclei)"
         +primer+)
  (:tool "nuclei_scan" (nlk:contract 'scan) #'scan)
  (:tool "nuclei_templates" (nlk:contract 'templates-list) #'templates-list)
  (:command "nuclei" 'run-command
            :description "Nuclei: its version, or update the templates"
            :session nil))
