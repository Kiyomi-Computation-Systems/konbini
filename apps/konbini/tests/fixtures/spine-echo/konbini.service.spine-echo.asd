(defsystem "konbini.service.spine-echo"
  :description "The echo fixture of the spine profile (Phase 1 plan, \"The two
services\"): an optional service with no database and one route.
It is a test fixture and is never released."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.config" "konbini.lib.lifecycle")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "echo"))
  :in-order-to ((test-op (test-op "konbini.service.spine-echo/tests"))))

(defsystem "konbini.service.spine-echo/http"
  :description "The HTTP facet of konbini.service.spine-echo."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.http" "konbini.lib.openapi" "konbini.service.spine-echo")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")
               (:file "routes")
               ;; The fragment is compiled into fragment.lisp.
               (:static-file "openapi.yaml" :pathname "../../openapi.yaml")
               (:file "fragment" :depends-on ("openapi.yaml"))))

(defsystem "konbini.service.spine-echo/tests"
  :description "The tests of konbini.service.spine-echo."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.spine-echo" "konbini.service.spine-echo/http" "konbini.lib.config" "konbini.lib.http" "konbini.lib.lifecycle" "konbini.lib.test-support"
               "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "echo-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.SPINE-ECHO.TESTS")))
