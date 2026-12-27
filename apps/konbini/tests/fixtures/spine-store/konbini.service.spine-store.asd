(defsystem "konbini.service.spine-store"
  :description "The store fixture of the spine profile (Phase 1 plan, \"The two
services\"): a required service that owns one SQLite database.
It is a test fixture and is never released."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.config" "konbini.lib.lifecycle" "konbini.lib.sqlite"
               "serapeum")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "store")
               (:file "worker")
               (:file "protocol"))
  :in-order-to ((test-op (test-op "konbini.service.spine-store/tests"))))

(defsystem "konbini.service.spine-store/http"
  :description "The HTTP facet of konbini.service.spine-store."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.http" "konbini.lib.openapi" "konbini.service.spine-store")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")
               (:file "routes")
               ;; The fragment is compiled into fragment.lisp.
               (:static-file "openapi.yaml" :pathname "../../openapi.yaml")
               (:file "fragment" :depends-on ("openapi.yaml"))))

(defsystem "konbini.service.spine-store/tests"
  :description "The tests of konbini.service.spine-store."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.spine-store" "konbini.service.spine-store/http" "alexandria" "konbini.lib.config" "konbini.lib.http" "konbini.lib.lifecycle" "konbini.lib.sqlite"
               "konbini.lib.test-support" "parachute" "serapeum")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "store-tests")
               (:file "failure-tests")
               (:file "isolation-tests")
               (:file "route-tests")
               (:file "worker-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.SPINE-STORE.TESTS")))
