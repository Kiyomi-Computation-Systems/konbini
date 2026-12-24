(defsystem "konbini.lib.identity"
  :description "The request context and the policies over it (ADR 0004,
\"Decision\"): an immutable value of subject, principal kind, permissions
and request identifier, its readers, the policy combinators, and the
constructor in a package of its own."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.uuidv7")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "context")
               (:file "policy")
               (:file "constructor"))
  :in-order-to ((test-op (test-op "konbini.lib.identity/tests"))))

(defsystem "konbini.lib.identity/fixture"
  :description "A request context for tests (ADR 0004: \"Tests may use a
fixture constructor\"). It is a test facet: no build profile includes it,
and only a /tests system may depend on it."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.identity")
  :pathname "fixture/"
  :serial t
  :components ((:file "fixture")))

(defsystem "konbini.lib.identity/tests"
  :description "The tests of konbini.lib.identity."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.identity" "konbini.lib.identity/fixture"
               "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "context-tests")
               (:file "policy-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.IDENTITY.TESTS")))
