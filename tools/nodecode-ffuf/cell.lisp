;;;; cell.lisp --- the primer, the section, the /ffuf command, the declaration.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; Config, a sibling top-level key:
;;;;   "ffuf": {"command": ["ffuf"], "scope": ["app.example.com"],
;;;;            "timeout_seconds": 900, "max_time": 600, "rate": 50,
;;;;            "threads": 10, "max_output_chars": 20000, "max_results": 300,
;;;;            "max_inline_words": 500}
;;;; A vetoed section ("enabled": false) installs nothing. scope is the
;;;; operator's list of what they are authorized to test; empty, every run is
;;;; refused.

(in-package #:nodecode-ffuf)

(defparameter +primer+
  "ffuf is available through the nodecode-ffuf cell: the ffuf web fuzzer on this machine, run against
live targets.
  ffuf_fuzz  put each word of a wordlist (or a short inline list) where FUZZ stands in a URL,
             body or header, and keep the responses the matchers and filters select: hidden
             paths and files (https://app.example.com/FUZZ), parameters (?FUZZ=1), virtual
             hosts (Host: FUZZ.example.com).
A run sends one request per word to the target, so it only reaches hosts inside the ffuf
section's scope, which the operator sets to what they are authorized to test; a target outside
it is refused and you cannot widen it. Ask the operator before the first run of a session, and
say which URL and wordlist you are about to use.
The section's rate, threads and max_time are ceilings a call may only lower. A header's value
(a token, a cookie) is redacted from every answer. FUZZ never stands in the URL's host:
put it in a Host header for virtual hosts. Redirects are not followed.
An answer counts the kept responses, then lists each: status, size, words, lines, the word
that produced it, the URL, and a redirect's target.
How to work: run a small list first and read the sizes; filter the not-found page by its size
(filter_size) or let auto_calibrate do it, then run the real wordlist. Wordlists are files the
operator has (SecLists is common), given by absolute path."
  "What (help :ffuf) answers while the cell runs.")

(defun run-command (args session-id)
  "One /ffuf invocation: the CLI's version."
  (declare (ignore session-id))
  (if (member (string-downcase (nlk:trimmed (or args ""))) '("" "version" "status") :test #'string=)
      (multiple-value-call #'version-line (funcall *run* (append (setting :command) (list "-V"))))
      (format nil "/ffuf takes nothing, and answers ffuf's version; it read ~s" args)))

(nle:define-cell ffuf
  (:section ("ffuf")
    (:guide "install ffuf (https://github.com/ffuf/ffuf/releases) and list what you are authorized to test under scope; an empty scope refuses every run")
    ("command" :list :default '("ffuf")
     :doc "the argv prefix that runs ffuf: [\"ffuf\"] for an install on PATH, or the binary's absolute path")
    ("scope" :list :default '()
     :doc "the hosts (app.example.com), *.domains, addresses and address blocks (192.0.2.0/24, 2001:db8::/32) a run may reach; only what you are authorized to test")
    ("timeout_seconds" :integer :default 900 :min 1
     :doc "one ffuf run's hard ceiling; its whole process tree is killed past it")
    ("max_time" :integer :default 600 :min 1
     :doc "the running time ffuf is told to stop at (-maxtime), the ceiling a call may lower")
    ("rate" :integer :default 50 :min 1
     :doc "requests per second, the ceiling a call may lower")
    ("threads" :integer :default 10 :min 1
     :doc "concurrent requests, the ceiling a call may lower")
    ("max_output_chars" :integer :default 20000 :min 500
     :doc "how much one tool answer carries")
    ("max_results" :integer :default 300 :min 1
     :doc "how many result lines one answer lists; the count above them covers every one")
    ("max_inline_words" :integer :default 500 :min 1
     :doc "how many words a call may pass inline instead of a wordlist file"))
  (:help :ffuf
         "ffuf: web fuzzing for hidden paths, parameters and virtual hosts with ffuf, inside the operator's scope - (help :ffuf)"
         +primer+)
  (:tool "ffuf_fuzz" (nlk:contract 'fuzz) #'fuzz)
  (:command "ffuf" 'run-command
            :description "ffuf: its version"
            :session nil))
