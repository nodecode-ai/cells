;;;; nodecode-tinypng.asd --- TinyPNG's image compression as a tool the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `tinypng' section, registers the tool cell.lisp lists and puts
;;;; the workflow on the manual as (help :tinypng).
;;;;
;;;; Written for Nodecode from Tinify's public API reference; no code of
;;;; Tinify's is in here.

(defsystem "nodecode-tinypng"
  :description "Compress, resize and convert PNG, JPEG, WebP, AVIF and JPEG XL files with the TinyPNG API; originals stay unless you say overwrite"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "wire")
               (:file "images")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-tinypng/test"))))

(defsystem "nodecode-tinypng/test"
  :description "TinyPNG cell tests. Registered into the shared nodecode.test registry; RUN-TINYPNG-TESTS filters by the TINYPNG-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-tinypng" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-tinypng-tests)))
