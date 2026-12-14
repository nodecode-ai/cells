;;;; SPDX-License-Identifier: MIT
(defsystem "nodecode-pi-codex"
  :description "Read one explicitly selected Pi login for the Codex lane"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode-openai-codex")
  :components ((:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-pi-codex/test"))))

(defsystem "nodecode-pi-codex/test"
  :depends-on ("nodecode-pi-codex")
  :components ((:file "test"))
  :perform (test-op (o c) (uiop:symbol-call :nodecode-pi-codex :run-tests)))
