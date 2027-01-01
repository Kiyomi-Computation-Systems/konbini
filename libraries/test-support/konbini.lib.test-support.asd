(defsystem "konbini.lib.test-support"
  :description "Test support for every Konbini system: the property-test
harness, the test runner behind `make test`, and the structural checks behind
`make lint`, `make verify-sealed` and `make check-boundaries`, the model and
traceability lint among them. Test code: no application, service or other library system depends on
it outside a /tests or /conformance system."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "parachute" "serapeum" "trivia")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "property")
               (:file "runner")
               (:file "loop-lint")
               (:file "nlet-lint")
               (:file "lint-command")
               (:file "org-reader")
               (:file "model-lint")
               (:file "shared-rules")
               (:file "coverage-manifest")
               (:file "seal")
               (:file "boundary")
               (:file "boundary-probe")
               (:file "duplicate-definitions")
               (:file "model-lint-command")
               (:file "conformance")
               (:file "conformance-lint"))
  :in-order-to ((test-op (test-op "konbini.lib.test-support/tests"))))

(defsystem "konbini.lib.test-support/canary"
  :description "The secret-canary search (the verification plan, \"Secret-canary
evidence (Koseki)\") for the tests of a service and of the application. SHA-1 and MD5
are for finding a leak and for nothing else. Its tests are canary-tests.lisp of
konbini.service.koseki/tests, which has databases to search."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "ironclad/digest/md5" "ironclad/digest/sha1"
               "ironclad/digest/sha256" "konbini.lib.sqlite" "serapeum")
  :pathname "canary/"
  :serial t
  :components ((:file "package")
               (:file "encodings")
               (:file "search")))

(defsystem "konbini.lib.test-support/tests"
  :description "The tests of konbini.lib.test-support. Its test operation
also runs the deep-recursion tests of konbini.lib.test-support/tail-calls."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.test-support" "parachute" "serapeum")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "property-tests")
               (:file "planted")
               (:file "runner-tests")
               (:file "loop-lint-tests")
               (:file "nlet-lint-tests")
               (:file "seal-tests")
               (:file "boundary-tests")
               (:file "boundary-probe-tests")
               (:file "model-lint-tests")
               (:file "duplicate-definitions-tests")
               (:file "conformance-tests")
               (:file "conformance-lint-tests"))
  :in-order-to ((test-op (test-op "konbini.lib.test-support/tail-calls")))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.TEST-SUPPORT.TESTS")))

(defsystem "konbini.lib.test-support/tail-calls"
  :description "The deep-recursion tests that fail the build if the compiler
policy stops merging tail calls (AGENTS.md, \"Compiler policy\"). `make test`
runs them under the development policy and `make test-production` under
the production policy."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.test-support" "parachute" "serapeum"
               (:require "sb-cltl2"))
  :pathname "tests/tail-calls/"
  :serial t
  :components ((:file "package")
               (:file "tail-call-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.TEST-SUPPORT.TAIL-CALLS")))

(defsystem "konbini.lib.test-support/failing-fixture"
  :description "A system whose test operation always fails. It is in no
aggregate. scripts/tests/check-test-fails.sh requires `make test-system` to
fail on it, which proves that a failing test fails the command."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :components ((:file "failing-fixture"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.TEST-SUPPORT.FAILING-FIXTURE.TESTS")))
