;;;; nodecode-playwright.asd --- pages opened, read, shot and printed in a headless Playwright browser.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `playwright' section, registers the tools cell.lisp lists and
;;;; puts the workflow on the manual as (help :playwright).
;;;;
;;;; Written for Nodecode around Microsoft's Playwright library, which the
;;;; operator installs; driver.mjs is this cell's own script, and no code of
;;;; Playwright's and no browser is shipped.

(defsystem "nodecode-playwright"
  :description "Open, snapshot, extract, screenshot, print to PDF and evaluate web pages in a headless Playwright browser"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:static-file "driver.mjs")
               (:file "run")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-playwright/test"))))

(defsystem "nodecode-playwright/test"
  :description "Playwright cell tests. Registered into the shared nodecode.test registry; RUN-PLAYWRIGHT-TESTS filters by the PLAYWRIGHT-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-playwright" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-playwright-tests)))
