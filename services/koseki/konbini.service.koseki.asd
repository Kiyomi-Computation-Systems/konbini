(defsystem "konbini.service.koseki"
  :description "Koseki: the accounts service (ADR 0012, ADR 0014). It owns one SQLite
database."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.idempotency" "konbini.lib.lifecycle" "konbini.lib.sqlite")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "registry")
               (:file "service"))
  :in-order-to ((test-op (test-op "konbini.service.koseki/tests"))))

(defsystem "konbini.service.koseki/http"
  :description "The HTTP facet of konbini.service.koseki."
  :license "BSD-3-Clause"
  :depends-on ("konbini.lib.http" "konbini.service.koseki")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")
               (:file "routes")))

(defsystem "konbini.service.koseki/tests"
  :description "The tests of konbini.service.koseki."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.koseki" "konbini.service.koseki/http" "alexandria"
               "ironclad/digest/md5" "ironclad/digest/sha1" "ironclad/digest/sha256"
               "konbini.lib.http" "konbini.lib.idempotency" "konbini.lib.lifecycle"
               "konbini.lib.logging" "konbini.lib.sqlite" "konbini.lib.test-support"
               "konbini.lib.uuidv7" "parachute" "serapeum")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "encodings")
               (:file "canary")
               (:file "fakes")
               (:file "invariants")
               (:file "model")
               (:file "histories")
               (:file "registry-tests")
               (:file "lifecycle-tests")
               (:file "route-tests")
               (:file "fake-tests")
               (:file "canary-tests")
               (:file "invariant-tests")
               (:file "model-tests")
               (:file "history-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.KOSEKI.TESTS")))
