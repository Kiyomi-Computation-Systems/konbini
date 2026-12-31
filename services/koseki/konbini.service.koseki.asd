(defsystem "konbini.service.koseki"
  :description "Koseki: the accounts service (ADR 0012, ADR 0014). It owns one SQLite
database."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "cffi" "ironclad/digest/sha256" "ironclad/mac/hmac" "konbini.lib.config"
               "konbini.lib.http/base64url"
               "konbini.lib.idempotency" "konbini.lib.lifecycle" "konbini.lib.logging"
               "konbini.lib.sqlite"
               "konbini.lib.uuidv7" "serapeum")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "registry")
               (:file "case-folding")
               (:file "password")
               (:file "phc")
               (:file "argon2")
               (:file "hashing")
               (:file "budget")
               (:file "attempt-budget")
               (:file "credentials")
               (:file "verifier-keys")
               (:file "csrf")
               (:file "configuration")
               (:file "names")
               (:file "audit-events")
               (:file "accounts")
               (:file "session-rules")
               (:file "sessions")
               (:file "attempt")
               (:file "service")
               (:file "create-admin")
               (:file "sign-in")
               (:file "account-rules")
               (:file "account-records")
               (:file "session-operations")
               (:file "password-change")
               (:file "keyed-records")
               (:file "setup-tokens")
               (:file "redemption")
               (:file "api-token-rules")
               (:file "api-tokens")
               (:file "account-state"))
  :in-order-to ((test-op (test-op "konbini.service.koseki/tests"))))

(defsystem "konbini.service.koseki/http"
  :description "The HTTP facet of konbini.service.koseki."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.lib.http" "konbini.lib.idempotency"
               "konbini.lib.identity" "konbini.lib.json"
               "konbini.lib.openapi" "konbini.lib.sqlite" "konbini.lib.uuidv7"
               "konbini.service.koseki" "serapeum")
  :pathname "src/http/"
  :serial t
  :components ((:file "package")
               (:file "cookie")
               (:file "cookie-reader")
               (:file "bearer")
               (:file "token-authentication")
               (:file "authentication")
               (:file "keyed")
               (:file "pages")
               (:file "session-body")
               (:file "sign-in-route")
               (:file "account-body")
               (:file "account-input")
               (:file "session-routes")
               (:file "password-route")
               (:file "account-routes")
               (:file "setup-token-routes")
               (:file "api-token-body")
               (:file "api-token-routes")
               (:file "subject-routes")
               (:file "routes")
               ;; The fragments are compiled into fragment.lisp.
               (:static-file "openapi.yaml" :pathname "../../openapi.yaml")
               (:static-file "administration.yaml" :pathname "../../administration.yaml")
               (:file "fragment" :depends-on ("openapi.yaml" "administration.yaml"))))

(defsystem "konbini.service.koseki/tests"
  :description "The tests of konbini.service.koseki."
  :license "BSD-3-Clause"
  :depends-on ("konbini.service.koseki" "konbini.service.koseki/http" "alexandria"
               "ironclad/digest/md5" "ironclad/digest/sha1" "ironclad/digest/sha256"
               "konbini.lib.config" "konbini.lib.http" "konbini.lib.idempotency"
               "konbini.lib.idempotency/conformance"
               "konbini.lib.identity" "konbini.lib.identity/fixture" "konbini.lib.json"
               "konbini.lib.lifecycle" "konbini.lib.logging" "konbini.lib.sqlite"
               "konbini.lib.test-support"
               "konbini.lib.uuidv7" "parachute" "serapeum" "sqlite")
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "support")
               (:file "encodings")
               (:file "canary")
               (:file "fakes")
               (:file "argon2-fake")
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
               (:file "history-tests")
               (:file "password-tests")
               (:file "phc-tests")
               (:file "argon2-tests")
               (:file "hashing-tests")
               (:file "budget-tests")
               (:file "attempt-budget-tests")
               (:file "credential-tests")
               (:file "verifier-key-tests")
               (:file "csrf-tests")
               (:file "cookie-tests")
               (:file "configuration-tests")
               (:file "start-tests")
               (:file "store-support")
               (:file "redaction-tests")
               (:file "name-tests")
               (:file "audit-event-tests")
               (:file "account-store-tests")
               (:file "create-admin-tests")
               (:file "administrator-start-tests")
               (:file "session-rule-tests")
               (:file "session-store-tests")
               (:file "cookie-reader-tests")
               (:file "authentication-tests")
               (:file "attempt-tests")
               (:file "sign-in-tests")
               (:file "session-body-tests")
               (:file "sign-in-route-tests")
               (:file "page-tests")
               (:file "session-operation-tests")
               (:file "password-change-tests")
               (:file "account-rule-tests")
               (:file "account-replacement-tests")
               (:file "account-body-tests")
               (:file "account-input-tests")
               (:file "keyed-record-tests")
               (:file "keyed-answer-tests")
               (:file "idempotency-conformance-tests")
               (:file "bearer-tests")
               (:file "setup-token-tests")
               (:file "redemption-tests")
               (:file "credential-canary-tests")
               (:file "setup-token-body-tests")
               (:file "api-token-rule-tests")
               (:file "api-token-store-tests")
               (:file "api-token-body-tests")
               (:file "token-authentication-tests")
               (:file "account-state-tests")
               (:file "subject-input-tests")
               (:file "query-plan-tests")
               (:file "store-history-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.SERVICE.KOSEKI.TESTS")))
