(defsystem "konbini.lib.random"
  :description "The operating system's random source (ADR 0015, \"Randomness
and encoding\"): one function that reads octets from /dev/urandom. It keeps
no stream and no state between calls, so nothing of it is saved in a core."
  :license "BSD-3-Clause"
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "random"))
  :in-order-to ((test-op (test-op "konbini.lib.random/tests"))))

(defsystem "konbini.lib.random/tests"
  :description "The tests of konbini.lib.random."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.random" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "random-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.RANDOM.TESTS")))
