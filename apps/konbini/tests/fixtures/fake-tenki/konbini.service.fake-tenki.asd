(defsystem "konbini.service.fake-tenki"
  :description "A fake provider of the capability weather: an optional service with no database. A test fixture of the
full profile (Phase 2 plan, WP21), never released."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.config" "konbini.lib.lifecycle")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "service"))
  :in-order-to ((test-op (test-op "konbini.service.fake-tenki/tests"))))

(defsystem "konbini.service.fake-tenki/http"
  :description "The HTTP facet of konbini.service.fake-tenki."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.http" "konbini.lib.json" "konbini.lib.openapi" "konbini.service.fake-tenki")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")
               (:file "routes")
               ;; The fragment is compiled into fragment.lisp.
               (:static-file "openapi.yaml" :pathname "../../openapi.yaml")
               (:file "fragment" :depends-on ("openapi.yaml"))))

(defsystem "konbini.service.fake-tenki/tests"
  :description "The tests of konbini.service.fake-tenki."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.fake-tenki" "konbini.service.fake-tenki/http" "konbini.lib.config" "konbini.lib.http"
               "konbini.lib.json" "konbini.lib.lifecycle" "konbini.lib.openapi"
               "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "service-tests")
               (:file "route-tests")
               (:file "contract-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.FAKE-TENKI.TESTS")))
