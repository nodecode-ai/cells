;;;; nodecode-exa.asd --- Exa's web search, page contents and answers as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `exa' section, registers the tools cell.lisp lists and puts the
;;;; workflow on the manual as (help :exa).
;;;;
;;;; Written for Nodecode from Exa's documented REST API; no code of Exa's is
;;;; in here.

(defsystem "nodecode-exa"
  :description "Exa web search, page contents, similar pages and cited answers through its REST API"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "wire")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-exa/test"))))

(defsystem "nodecode-exa/test"
  :description "Exa cell tests. Registered into the shared nodecode.test registry; RUN-EXA-TESTS filters by the EXA-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-exa" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-exa-tests)))
