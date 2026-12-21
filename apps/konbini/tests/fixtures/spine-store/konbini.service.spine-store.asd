(defsystem "konbini.service.spine-store"
  :description "The store fixture of the spine profile (Phase 1 plan, \"The two
services\"): a required service that owns one SQLite database.
It is a test fixture and is never released. In work package 3 it holds its
package definition only."
  :license "BSD-3-Clause"
  :pathname "src/"
  :serial t
  :components ((:file "package"))
  :in-order-to ((test-op (test-op "konbini.service.spine-store/tests"))))

(defsystem "konbini.service.spine-store/http"
  :description "The HTTP facet of konbini.service.spine-store."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.spine-store")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")))

(defsystem "konbini.service.spine-store/tests"
  :description "The tests of konbini.service.spine-store."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.spine-store" "konbini.service.spine-store/http" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "skeleton-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.SPINE-STORE.TESTS")))
