(defsystem "konbini.lib.idempotency"
  :description "The idempotency records of a service (ADR 0003, \"Idempotency
and retries\"; ADR 0018): the form of a key, the digest of a request, the
record table as a migration fragment, the look for a record, its store, the
bounded cleanup and the two deletes. It opens no transaction, reads no clock,
runs no migration, and knows no route and no table of a service."
  :license "BSD-3-Clause"
  :depends-on ("ironclad/digest/sha256" "konbini.lib.http/idempotency-key"
               "konbini.lib.sqlite" "serapeum")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "request")
               (:file "response")
               (:file "fragment")
               (:file "records"))
  :in-order-to ((test-op (test-op "konbini.lib.idempotency/tests"))))

(defsystem "konbini.lib.idempotency/conformance"
  :description "The conformance suite of konbini.lib.idempotency (ADR 0018,
\"Conformance suites\"): the group idempotency-gate and the adapter a service
supplies for it. Test code. Loading it defines no test and runs nothing; a
service's /tests system runs the group."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.idempotency" "konbini.lib.sqlite"
               "konbini.lib.test-support")
  :pathname "conformance/"
  :serial t
  :components ((:file "package")
               (:file "adapter")
               (:file "trial")
               (:file "idempotency-gate")))

(defsystem "konbini.lib.idempotency/tests"
  :description "The tests of konbini.lib.idempotency: pure tests of the key,
the digest and the stored response, and tests of the records on real database
files in temporary directories; and of its conformance suite."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.idempotency" "konbini.lib.idempotency/conformance"
               "konbini.lib.sqlite"
               "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "request-tests")
               (:file "response-tests")
               (:file "fragment-tests")
               (:file "records-tests")
               (:file "conformance-support")
               (:file "conformance-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.IDEMPOTENCY.TESTS")))
