(defsystem "konbini.lib.json"
  :description "JSON transport values for the wire (ADR 0003, \"JSON
representation conventions\" and \"JSON parser behavior\"): an explicit value
model, a strict parser on Jzon's streaming interface, a writer with ordered
members, JSON Merge Patch and equality of two values, the snake_case predicate, and RFC 3339 timestamps."
  :license "BSD-3-Clause"
  :depends-on ("com.inuoe.jzon")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "values")
               (:file "parser")
               (:file "writer")
               (:file "merge-patch")
               (:file "names")
               (:file "timestamps"))
  :in-order-to ((test-op (test-op "konbini.lib.json/tests"))))

(defsystem "konbini.lib.json/tests"
  :description "The tests of konbini.lib.json."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.json" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "values-tests")
               (:file "parser-tests")
               (:file "writer-tests")
               (:file "merge-patch-tests")
               (:file "names-tests")
               (:file "timestamps-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.JSON.TESTS")))
