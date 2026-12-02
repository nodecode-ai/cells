;;;; nodecode-supabase.asd --- a Supabase project's database, tables, migrations and logs as tools.
;;;;
;;;; SPDX-License-Identifier: MIT
;;;;
;;;; A cell, NOT part of the organism core: nothing in Nodecode names this
;;;; system. The folder loader loads it at boot when its directory sits under
;;;; ~/.nodecode/cells/; the gateway calls START-CELL after recovery, which
;;;; reads the `supabase' section, registers the tools cell.lisp lists and
;;;; puts the workflow on the manual as (help :supabase).
;;;;
;;;; Written for Nodecode from Supabase's documented Management API and
;;;; PostgREST's documented query syntax; no code of Supabase's is in here.

(defsystem "nodecode-supabase"
  :description "Supabase projects, tables, read-only SQL, PostgREST selects, migrations and logs through the Management API"
  :author "Nodecode"
  :license "MIT"
  :version "0.1.0"
  :depends-on ("nodecode")
  :serial t
  :components ((:file "package")
               (:file "wire")
               (:file "sql")
               (:file "tools")
               (:file "cell"))
  :in-order-to ((test-op (test-op "nodecode-supabase/test"))))

(defsystem "nodecode-supabase/test"
  :description "Supabase cell tests. Registered into the shared nodecode.test registry; RUN-SUPABASE-TESTS filters by the SUPABASE-CELL- name prefix."
  :license "MIT"
  :depends-on ("nodecode-supabase" "nodecode/test")
  :pathname "test/"
  :serial t
  :components ((:file "cell-test"))
  :perform (test-op (operation component)
                    (uiop:symbol-call '#:nodecode.test '#:run-supabase-tests)))
