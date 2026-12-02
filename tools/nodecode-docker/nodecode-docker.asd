;;;; nodecode-docker.asd --- the Docker CLI, read-only, as tools the model calls.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `docker' section, registers the tools cell.lisp lists and puts
;;;; the workflow on the manual as (help :docker).
;;;;
;;;; Written for Nodecode from the Docker CLI's documented commands; no code
;;;; of Docker's is in here.

(defsystem "nodecode-docker"
  :description "Docker, read-only: containers, logs, inspect with secrets redacted, stats, images and compose projects through the docker CLI"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "redact")
               (:file "cli")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-docker/test"))))

(defsystem "nodecode-docker/test"
  :description "Docker cell tests. Registered into the shared nodecode.test registry; RUN-DOCKER-TESTS filters by the DOCKER-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-docker" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-docker-tests)))
