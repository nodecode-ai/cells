;;;; nodecode-honcho.asd --- Honcho reasoning-first peer memory as a Nodecode cell.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `honcho' section (and optionally ~/.honcho/config.json),
;;;; registers the honcho_* tools, /honcho, the :round recall hook and the
;;;; :frame capture worker.

(defsystem "nodecode-honcho"
  :description "Honcho: reasoning-first peer memory, session context, dialectic chat, and per-turn capture through Honcho Cloud or a self-hosted v3 server"
  :license "MIT"
  :version "0.1.0"
  :author "Plastic Labs (protocol), Nodecode (cell)"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "config")
               (:file "redact")
               (:file "client")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-honcho/test"))))

(defsystem "nodecode-honcho/test"
  :description "Honcho cell tests. Registered into nodecode.test; RUN-HONCHO-TESTS filters by HONCHO-CELL-."
  :license "MIT"
  :author "Plastic Labs (protocol), Nodecode (cell)"
  :depends-on ("nodecode-honcho" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-honcho-tests)))
