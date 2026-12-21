(defsystem "konbini.service.spine-echo"
  :description "The echo fixture of the spine profile (Phase 1 plan, \"The two
services\"): an optional service with no database and one route.
It is a test fixture and is never released. In work package 3 it holds its
package definition only."
  :license "BSD-3-Clause"
  :pathname "src/"
  :serial t
  :components ((:file "package"))
  :in-order-to ((test-op (test-op "konbini.service.spine-echo/tests"))))

(defsystem "konbini.service.spine-echo/http"
  :description "The HTTP facet of konbini.service.spine-echo."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.spine-echo")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")))

(defsystem "konbini.service.spine-echo/tests"
  :description "The tests of konbini.service.spine-echo."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.spine-echo" "konbini.service.spine-echo/http" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "skeleton-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.SPINE-ECHO.TESTS")))
