;;; Fixture systems for tests/runner-tests.lisp. They have no source; their
;;; test operations run the packages that tests/planted.lisp defines, so
;;; they are of use only after konbini.lib.test-support/tests is loaded.
;;;
;;; This file is under libraries/, so it is inside the source registry and
;;; `make verify-sealed` counts its three systems as project systems. No
;;; aggregate depends on them.

(defsystem "konbini.lib.unwired"
  :description "A system whose test operation runs nothing.")

(defsystem "konbini.lib.unwired/passing"
  :description "A system whose test operation runs a passing package."
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.TEST-SUPPORT.PASSING.TESTS")))

(defsystem "konbini.lib.unwired/failing"
  :description "A system whose test operation runs a failing package."
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.TEST-SUPPORT.PLANTED.TESTS")))
