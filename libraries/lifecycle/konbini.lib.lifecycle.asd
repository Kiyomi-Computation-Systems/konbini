(defsystem "konbini.lib.lifecycle"
  :description "The lifecycle state tables of ADR 0007 as pure decisions: the
state vocabulary, the application and service transition tables, the condition
for an event in a state the tables do not list, and the exit-status rule; and
the shell protocol a service implements, with the ledger of its handles; and
worker supervision: its pure decisions and the supervisor a service owns."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "serapeum" "trivia")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "vocabulary")
               (:file "tables")
               (:file "decisions")
               (:file "protocol")
               (:file "ledger")
               (:file "supervision")
               (:file "supervisor"))
  :in-order-to ((test-op (test-op "konbini.lib.lifecycle/tests"))))

(defsystem "konbini.lib.lifecycle/tests"
  :description "The tests of konbini.lib.lifecycle: every cell of ADR 0007's
two state and event matrices, the construct-before-preflight order, and the
exit-status rule."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.lifecycle" "konbini.lib.test-support"
               "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "matrix-tests")
               (:file "order-tests")
               (:file "exit-status-tests")
               (:file "protocol-tests")
               (:file "ledger-tests")
               (:file "supervision-tests")
               (:file "supervisor-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.LIFECYCLE.TESTS")))
