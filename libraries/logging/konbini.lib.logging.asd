(defsystem "konbini.lib.logging"
  :description "Structured logging (AGENTS.md, \"Logs\"): an event becomes
one line of JSON. The events, the levels, the encoder and the garbage
collection event are pure; the stream writer writes a finished line to the
stream it is given. The library reads no clock and no environment itself."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "serapeum")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "event")
               (:file "encoder")
               (:file "sink")
               (:file "writer"))
  :in-order-to ((test-op (test-op "konbini.lib.logging/tests"))))

(defsystem "konbini.lib.logging/tests"
  :description "The tests of konbini.lib.logging. The clock and the line
writer are injected; the writer tests write to streams they make."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "com.inuoe.jzon" "konbini.lib.logging"
               "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "event-tests")
               (:file "encoder-tests")
               (:file "sink-tests")
               (:file "writer-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.LIB.LOGGING.TESTS")))
