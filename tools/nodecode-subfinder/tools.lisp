;;;; tools.lisp --- the two tools: discover subdomains, list the sources.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; subfinder asks passive sources (certificate transparency logs, DNS
;;;; datasets, search APIs) which names exist under a domain; it sends
;;;; nothing to the domain's own hosts unless resolve asks it to check each
;;;; name through DNS. Its -json output is one object per line, {host, input,
;;;; sources[, ip]}; the same host can come back more than once, so the
;;;; answer merges them: each host once, with every source that named it.

(in-package #:nodecode-subfinder)

(defun domain (text)
  "TEXT as a domain subfinder takes: lower case, no scheme, no path, no
port, at least two labels of letters, digits, hyphens and underscores."
  (let ((name (string-right-trim "." (string-downcase (nlk:trimmed (or text ""))))))
    (unless (and (<= 3 (length name) 253)
                 (find #\. name)
                 (every (lambda (label)
                          (and (<= 1 (length label) 63)
                               (char/= #\- (char label 0))
                               (every (lambda (c) (or (alphanumericp c) (member c '(#\- #\_)))) label)))
                        (uiop:split-string name :separator ".")))
      (fail "~s is not a domain: give a bare name like example.com, no scheme, path or port" text))
    name))

;;; --- subfinder_enum -------------------------------------------------------

(nlk:define-contract enum
  (:doc "Discover the subdomains of one or more domains with subfinder, from passive sources only: certificate transparency logs, DNS datasets and search APIs. Nothing is sent to the domains' own hosts unless resolve is set.")
  ("domains" :array :of :string :required t :doc "the domains to enumerate, bare names like example.com")
  ("sources" :array :of :string :doc "use only these sources (see subfinder_sources), e.g. crtsh, hackertarget")
  ("exclude_sources" :array :of :string :doc "leave these sources out")
  ("all" :boolean :doc "use every source, the slow ones too, instead of the default set")
  ("recursive" :boolean :doc "use only the sources that can enumerate a subdomain's own subdomains")
  ("match" :array :of :string :doc "keep only hosts matching these names or patterns, e.g. api.example.com or *.dev.example.com")
  ("filter" :array :of :string :doc "drop hosts matching these names or patterns")
  ("resolve" :boolean :doc "check each name in DNS and keep only those that resolve, with their address; this sends DNS queries for every name")
  ("max_time" :integer :doc "minutes to wait for the enumeration as a whole (subfinder's default is 10)"))

(defun hosts-report (out)
  "The answer subfinder's JSON lines make: each host once, under the domain
it was found for, with every source that named it and, when resolved, its
address; at most the section's max_hosts lines."
  (let ((hosts (make-hash-table :test 'equal))
        (limit (setting :max-hosts)))
    (dolist (object (json-lines out))
      (let ((host (text object "host")))
        (when host
          (let ((entry (or (gethash (string-downcase host) hosts)
                           (setf (gethash (string-downcase host) hosts)
                                 (list :input (or (text object "input") "?") :sources '() :ip nil)))))
            (dolist (source (append (items object "sources")
                                    (let ((one (text object "source"))) (and one (list one)))))
              (when (stringp source) (pushnew source (getf entry :sources) :test #'equal)))
            (let ((ip (text object "ip")))
              (when ip (setf (getf entry :ip) ip)))
            (setf (gethash (string-downcase host) hosts) entry)))))
    (let ((by-domain (make-hash-table :test 'equal)))
      (maphash (lambda (host entry) (push (cons host entry) (gethash (getf entry :input) by-domain)))
               hosts)
      (let ((domains (sort (loop for domain being the hash-keys of by-domain collect domain) #'string<))
            (listed 0))
        (with-output-to-string (stream)
          (format stream "~d unique host~:p~@[ under ~{~a~^, ~}~]~%"
                  (hash-table-count hosts)
                  (mapcar (lambda (domain) (format nil "~a (~d)" domain (length (gethash domain by-domain)))) domains))
          (dolist (domain domains)
            (format stream "== ~a~%" domain)
            (dolist (pair (sort (gethash domain by-domain) #'string< :key #'car))
              (when (< listed limit)
                (incf listed)
                (format stream "  ~a~@[  ~a~]~@[  [~{~a~^, ~}]~]~%"
                        (car pair) (getf (cdr pair) :ip)
                        (sort (copy-list (getf (cdr pair) :sources)) #'string<)))))
          (when (> (hash-table-count hosts) listed)
            (format stream "... ~d more host~:p not listed (the subfinder section's max_hosts, ~d): narrow with match, or raise it~%"
                    (- (hash-table-count hosts) listed) limit)))))))

(defun enum (call)
  "subfinder_enum: one passive enumeration of the domains the call names."
  (let ((domains (mapcar #'domain (coerce (or (enum-domains call) '()) 'list)))
        (max-time (enum-max-time call)))
    (unless domains
      (fail "subfinder_enum needs at least one domain"))
    (when (and max-time (not (and (integerp max-time) (<= 1 max-time 60))))
      (fail "max_time is minutes, from 1 to 60; got ~s" max-time))
    (run-tool (append (setting :command)
                      (joined "-d" domains)
                      (list "-json" "-cs" "-silent" "-nc" "-duc")
                      (joined "-s" (strings (enum-sources call) "sources"))
                      (joined "-es" (strings (enum-exclude-sources call) "exclude_sources"))
                      (switch "-all" (enum-all call))
                      (switch "-recursive" (enum-recursive call))
                      (joined "-m" (strings (enum-match call) "match"))
                      (joined "-f" (strings (enum-filter call) "filter"))
                      (and (eq (enum-resolve call) t) (list "-nW" "-oI"))
                      (number-option "-max-time" max-time)
                      (number-option "-rl" (let ((rate (setting :rate-limit))) (and (plusp rate) rate)))
                      (let ((config (setting :provider-config)))
                        (unless (blank-p config)
                          (list (format nil "-pc=~a" (absolute config :what "the subfinder section's provider_config"))))))
              :report #'hosts-report)))

;;; --- subfinder_sources ----------------------------------------------------

(defun no-arguments (description)
  "The schema a tool that takes no arguments registers."
  (list :description description
        :parameters (nlk:json-object "type" "object"
                                      "properties" (nlk:json-object))))

(defun list-sources (call)
  "subfinder_sources: subfinder -ls."
  (declare (ignore call))
  (run-tool (append (setting :command) (list "-ls" "-silent" "-nc"))
            :note "* marks a source that needs an API key in subfinder's provider config"))
