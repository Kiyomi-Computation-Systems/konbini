(defsystem "konbini.lib.config"
  :description "Typed, owner-scoped configuration (ADR 0009): declarations,
the KONBINI_ environment binding, secret references and handles, the
assembly of an immutable effective configuration through an injected reader
and resolver, and its redacted report. It reads no environment and no file
itself."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "serapeum" "trivia")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "values")
               (:file "declaration")
               (:file "assembly")
               (:file "report"))
  :in-order-to ((test-op (test-op "konbini.lib.config/tests"))))

(defsystem "konbini.lib.config/tests"
  :description "The tests of konbini.lib.config. All are pure: the reader
and the resolver are injected."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.config" "konbini.lib.test-support"
               "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "values-tests")
               (:file "declaration-tests")
               (:file "assembly-tests")
               (:file "report-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.CONFIG.TESTS")))
