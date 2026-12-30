(defsystem "konbini.lib.deletion"
  :description "The participant side of account deletion (ADR 0012; ADR 0018,
\"konbini.lib.deletion\"): the receipt table as a migration fragment, the fence, the
purge that writes the receipt with the service's own delete, and the two listings. It
opens no transaction, runs no migration, and knows no table of a service."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.sqlite" "serapeum")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "fragment")
               (:file "participant"))
  :in-order-to ((test-op (test-op "konbini.lib.deletion/tests"))))

(defsystem "konbini.lib.deletion/tests"
  :description "The tests of konbini.lib.deletion, against a fixture participant on a
real database file."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.deletion" "konbini.lib.idempotency" "konbini.lib.sqlite"
               "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "fragment-tests")
               (:file "purge-tests")
               (:file "listing-tests")
               (:file "driver-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.DELETION.TESTS")))
