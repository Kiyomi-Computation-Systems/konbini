(defsystem "konbini.app"
  :description "The Konbini application: the composition shell (ADR 0002,
\"Konbini application systems\"). So far it holds the application's
configuration declarations (ADR 0009)."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.config" "serapeum" "trivia")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "configuration"))
  :in-order-to ((test-op (test-op "konbini.app/tests"))))

(defsystem "konbini.app/tests"
  :description "The tests of konbini.app."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.app" "konbini.lib.config"
               "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "skeleton-tests")
               (:file "configuration-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.APP.TESTS")))
