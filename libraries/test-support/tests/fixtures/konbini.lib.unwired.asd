;;; Fixture systems for tests/runner-tests.lisp, which loads this file by
;;; path. It is outside the source registry's reach for a reason: ASDF finds
;;; a system by the name of its file, and no system is named for this
;;; directory. The systems have no source; their test operations run the
;;; packages that tests/planted.lisp defines.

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
