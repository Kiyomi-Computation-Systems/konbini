(defsystem "konbini.service.fake-koseki"
  :description "A fake provider of the capability accounts: a required service that owns one SQLite database. A test fixture of the
full profile (Phase 2 plan, WP21), never released."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.config" "konbini.lib.lifecycle" "konbini.lib.logging"
               "konbini.lib.sqlite")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "service")
               (:file "budget")
               (:file "command"))
  :in-order-to ((test-op (test-op "konbini.service.fake-koseki/tests"))))

(defsystem "konbini.service.fake-koseki/http"
  :description "The HTTP facet of konbini.service.fake-koseki."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.http" "konbini.lib.identity" "konbini.lib.json"
               "konbini.lib.openapi" "konbini.service.fake-koseki")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")
               (:file "authentication")
               (:file "routes")
               ;; The fragment is compiled into fragment.lisp.
               (:static-file "openapi.yaml" :pathname "../../openapi.yaml")
               (:static-file "administration.yaml" :pathname "../../administration.yaml")
               (:file "fragment" :depends-on ("openapi.yaml" "administration.yaml"))))

(defsystem "konbini.service.fake-koseki/tests"
  :description "The tests of konbini.service.fake-koseki."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.fake-koseki" "konbini.service.fake-koseki/http" "konbini.lib.config" "konbini.lib.http"
               "konbini.lib.identity/fixture" "konbini.lib.json" "konbini.lib.lifecycle" "konbini.lib.logging" "konbini.lib.openapi"
               "konbini.lib.sqlite" "konbini.lib.test-support" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "service-tests")
               (:file "route-tests")
               (:file "contract-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.FAKE-KOSEKI.TESTS")))
