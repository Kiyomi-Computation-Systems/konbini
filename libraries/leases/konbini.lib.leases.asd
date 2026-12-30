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

(defsystem "konbini.lib.leases/conformance"
  :description "The conformance suite of konbini.lib.leases (ADR 0018,
\"Conformance suites\"): the groups lease-token-expiry-drain and
lease-attempts-backoff, and the adapter a service supplies for each of its work
tables. Test code. Loading it defines no test and runs nothing; a service's
/tests system runs the groups."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.leases" "konbini.lib.sqlite"
               "konbini.lib.test-support")
  :pathname "conformance/"
  :serial t
  :components ((:file "package")
               (:file "adapter")
               (:file "trial")
               (:file "lease-groups")))

(defsystem "konbini.lib.leases/tests"
  :description "The tests of konbini.lib.leases: the guard tables, the named
defects, a walk of one item for each service, and properties over both charging
modes, which open no database; and of its conformance suite, on real database
files in a temporary directory."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.leases" "konbini.lib.leases/conformance"
               "konbini.lib.sqlite" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "value-tests")
               (:file "decision-tests")
               (:file "walk-tests")
               (:file "property-tests")
               (:file "conformance-support")
               (:file "conformance-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.LEASES.TESTS")))
