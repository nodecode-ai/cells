;;;; nodecode-notion.asd --- Notion's pages, data sources and blocks as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `notion' section, registers the tools cell.lisp lists and puts
;;;; the workflow on the manual as (help :notion).
;;;;
;;;; Written for Nodecode from Notion's documented REST API; no code of
;;;; Notion's is in here.

(defsystem "nodecode-notion"
  :description "Notion search, pages, databases and blocks through its REST API, read-only on request"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "wire")
               (:file "render")
               (:file "markdown")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-notion/test"))))

(defsystem "nodecode-notion/test"
  :description "Notion cell tests. Registered into the shared nodecode.test registry; RUN-NOTION-TESTS filters by the NOTION-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-notion" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-notion-tests)))
