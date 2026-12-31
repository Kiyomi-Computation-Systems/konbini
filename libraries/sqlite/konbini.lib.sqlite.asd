(defsystem "konbini.lib.sqlite"
  :description "The SQLite persistence shell of ADR 0005: the runtime
floor, configured connections, transactions, the pool, the readiness
probe, the migration registry and runner, migration fragments,
verification, online backup and the database lock. It owns no business
schema and no data."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "cffi" "ironclad/digest/sha256" "serapeum" "sqlite"
               "trivia")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "runtime")
               (:file "connection")
               (:file "transaction")
               (:file "pool")
               (:file "readiness")
               (:file "migration")
               (:file "fragment")
               (:file "lock")
               (:file "runner")
               (:file "verify")
               (:file "backup")
               (:file "restore"))
  :in-order-to ((test-op (test-op "konbini.lib.sqlite/tests"))))

(defsystem "konbini.lib.sqlite/tests"
  :description "The tests of konbini.lib.sqlite: pure tests of the version
rule and the migration registry, repository tests on real database files
in temporary directories, and process tests of the database lock."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.sqlite" "konbini.lib.test-support"
               "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "runtime-tests")
               (:file "connection-tests")
               (:file "transaction-tests")
               (:file "pool-tests")
               (:file "readiness-tests")
               (:file "migration-tests")
               (:file "lock-tests")
               (:file "runner-tests")
               (:file "alter-tests")
               (:file "fts-tests")
               (:file "fragment-tests")
               (:file "verify-tests")
               (:file "backup-tests")
               (:file "restore-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.SQLITE.TESTS")))
