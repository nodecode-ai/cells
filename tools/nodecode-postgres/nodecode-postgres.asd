;;;; nodecode-postgres.asd --- PostgreSQL through psql, read-only unless the operator opts in.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `postgres' section, registers the tools cell.lisp lists and
;;;; puts the workflow on the manual as (help :postgres).
;;;;
;;;; Written for Nodecode around the psql client; no code of PostgreSQL's is
;;;; in here and no binary is shipped.

(defsystem "nodecode-postgres"
  :description "PostgreSQL schemas, tables, indexes, EXPLAIN and queries through psql, read-only by default"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "sql")
               (:file "cli")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-postgres/test"))))

(defsystem "nodecode-postgres/test"
  :description "Postgres cell tests. Registered into the shared nodecode.test registry; RUN-POSTGRES-TESTS filters by the POSTGRES-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-postgres" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-postgres-tests)))
