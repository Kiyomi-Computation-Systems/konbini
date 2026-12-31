(defsystem "konbini.service.fake-akaibu"
  :description "A fake provider of the capability archives for the full profile
(Phase 2 plan, WP21): an optional service that owns one SQLite database with
one small resource, items, and is the deletion participant archives. It is a
test fixture and is never released."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.config" "konbini.lib.deletion" "konbini.lib.idempotency"
               "konbini.lib.lifecycle"
               "konbini.lib.logging" "konbini.lib.sqlite")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "service"))
  :in-order-to ((test-op (test-op "konbini.service.fake-akaibu/tests"))))

(defsystem "konbini.service.fake-akaibu/http"
  :description "The HTTP facet of konbini.service.fake-akaibu."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.http" "konbini.lib.idempotency" "konbini.lib.identity"
               "konbini.lib.json" "konbini.lib.openapi"
               "konbini.lib.random"
               "konbini.lib.uuidv7" "konbini.service.fake-akaibu")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")
               (:file "routes")
               ;; The fragment is compiled into fragment.lisp.
               (:static-file "openapi.yaml" :pathname "../../openapi.yaml")
               (:static-file "administration.yaml" :pathname "../../administration.yaml")
               (:file "fragment" :depends-on ("openapi.yaml" "administration.yaml"))))

(defsystem "konbini.service.fake-akaibu/tests"
  :description "The tests of konbini.service.fake-akaibu."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.fake-akaibu" "konbini.service.fake-akaibu/http"
               "konbini.lib.config" "konbini.lib.deletion" "konbini.lib.http"
               "konbini.lib.idempotency"
               "konbini.lib.idempotency/conformance"
               "konbini.lib.identity/fixture"
               "konbini.lib.json" "konbini.lib.lifecycle" "konbini.lib.logging"
               "konbini.lib.openapi" "konbini.lib.sqlite" "konbini.lib.test-support"
               "konbini.lib.uuidv7" "parachute")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "store-tests")
               (:file "route-tests")
               (:file "key-tests")
               (:file "deletion-tests")
               (:file "contract-tests")
               (:file "idempotency-conformance-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.FAKE-AKAIBU.TESTS")))
