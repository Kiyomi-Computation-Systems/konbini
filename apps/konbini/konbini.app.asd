(defsystem "konbini.app"
  :description "The Konbini application: the composition shell (ADR 0002,
\"Konbini application systems\"). In Phase 1, work package 3, it holds its
package definition only."
  :license "BSD-3-Clause"
  :pathname "src/"
  :serial t
  :components ((:file "package"))
  :in-order-to ((test-op (test-op "konbini.app/tests"))))

(defsystem "konbini.app/tests"
  :description "The tests of konbini.app."
  :license "BSD-3-Clause"
  :depends-on ("konbini.app" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "skeleton-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.APP.TESTS")))
