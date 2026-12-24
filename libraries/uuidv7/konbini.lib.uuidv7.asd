(defsystem "konbini.lib.uuidv7"
  :description "UUIDv7 strings (ADR 0003, \"Resource identifiers\" and
\"Request identifier\"): a pure maker that is given the time and the random
octets, and a canonical parser and predicate. It reads no clock and no
random source, and keeps no state."
  :license "BSD-3-Clause"
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "uuidv7"))
  :in-order-to ((test-op (test-op "konbini.lib.uuidv7/tests"))))

(defsystem "konbini.lib.uuidv7/tests"
  :description "The tests of konbini.lib.uuidv7."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.uuidv7" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "uuidv7-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.UUIDV7.TESTS")))
