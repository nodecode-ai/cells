;;;; nodecode-agy.asd --- Google Antigravity (agy CLI) as a Nodecode model lane over ACP.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `agy' section, opens the loopback MCP server, registers the
;;;; agy lane and installs the hooks agy.lisp lists.

(defsystem "nodecode-agy"
  :description "Google Antigravity (agy CLI) as a Nodecode model lane over ACP, with Nodecode's eval and cells tools"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  ;; what /models offers this folder by before it is installed: picking it installs it; the login is the CLI's
  :properties ((:serves (:provider "agy" :name "Antigravity (agy)" :sign-in "cli")))
  :serial t
  :components ((:file "package")
               (:file "agy"))
  :in-order-to ((test-op (test-op "nodecode-agy/test"))))

(defsystem "nodecode-agy/test"
  :description "Antigravity (agy) cell tests. Registered into the shared nodecode.test registry; RUN-AGY-TESTS filters by the AGY-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-agy" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-agy-tests)))
