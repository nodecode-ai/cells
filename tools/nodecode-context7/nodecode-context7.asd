;;;; nodecode-context7.asd --- Context7's versioned library docs as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `context7' section, registers the tools cell.lisp lists and
;;;; puts the workflow on the manual as (help :context7).
;;;;
;;;; Written for Nodecode from Context7's documented REST API; no code of
;;;; Upstash's is in here.

(defsystem "nodecode-context7"
  :description "Up-to-date, version-pinned library documentation from Context7: resolve a library, then read its docs for a question"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "wire")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-context7/test"))))

(defsystem "nodecode-context7/test"
  :description "Context7 cell tests. Registered into the shared nodecode.test registry; RUN-CONTEXT7-TESTS filters by the CONTEXT7-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-context7" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-context7-tests)))
