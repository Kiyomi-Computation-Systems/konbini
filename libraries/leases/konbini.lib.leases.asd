(defsystem "konbini.lib.leases"
  :description "The decisions of leased work (ADR 0007, \"Leased work\"; ADR
0018): a lease and a policy as immutable values, and one pure function for each
event of a lease. It has no storage, reads no clock, starts no thread and logs
nothing."
  :license "BSD-3-Clause"
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "values")
               (:file "predicates")
               (:file "decisions"))
  :in-order-to ((test-op (test-op "konbini.lib.leases/tests"))))

(defsystem "konbini.lib.leases/tests"
  :description "The tests of konbini.lib.leases: the guard tables, the named
defects, a walk of one item for each service, and properties over both charging
modes. They open no database."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.leases" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "value-tests")
               (:file "decision-tests")
               (:file "walk-tests")
               (:file "property-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.LEASES.TESTS")))
