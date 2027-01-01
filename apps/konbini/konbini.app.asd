(defsystem "konbini.app"
  :description "The Konbini application: the composition shell (ADR 0002,
\"Konbini application systems\"). It holds the application's
configuration declarations (ADR 0009), the profile value and the activation
plan (ADR 0002), and the startup coordinator (ADR 0007)."
  :version "0.0.0"
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "chunga" "clack-handler-hunchentoot" "com.inuoe.jzon" "hunchentoot"
               "konbini.lib.config" "konbini.lib.http" "konbini.lib.identity" "konbini.lib.json"
               "konbini.lib.lifecycle" "konbini.lib.logging" "konbini.lib.openapi"
               "konbini.lib.random" "konbini.lib.sqlite"
               "konbini.lib.uuidv7"
               (:require "sb-bsd-sockets") "serapeum" "trivia")
  :pathname "src/"
  :serial t
  :components ((:file "package")
               (:file "conditions")
               (:file "events")
               (:file "transport")
               (:file "configuration")
               (:file "profile")
               ;; The base document is compiled into documents.lisp: an edit of
               ;; the YAML compiles the file again.
               (:static-file "base.yaml" :pathname "../openapi/base.yaml")
               (:file "documents" :depends-on ("base.yaml"))
               (:file "mounts")
               (:file "activation")
               (:file "generation")
               (:file "admission")
               (:file "target")
               (:file "problems")
               (:file "http")
               (:file "authentication")
               (:file "rate-limit")
               (:file "listener")
               (:file "runtime")
               (:file "coordinator")
               (:file "readiness")
               (:file "dispatch")
               (:file "command")
               (:file "environment")
               (:file "process")
               (:file "serve")
               (:file "documentation")
               (:file "manifest")
               (:file "operator")
               (:file "deletion")
               (:file "participant-port")
               (:file "reconciliation-plan")
               (:file "reconciliation")
               (:file "unknown-subjects")
               (:file "main"))
  :in-order-to ((test-op (test-op "konbini.app/tests"))))

(defsystem "konbini.app/spine"
  :description "The spine profile (Phase 1 plan, decision 1): the store and
echo fixture services composed into one test-artifact profile. It is never
released. Included: spine-store (required, default-enabled) and spine-echo
(optional, default-enabled)."
  :license "BSD-3-Clause"
  :depends-on ("konbini.app"
               "konbini.service.spine-store" "konbini.service.spine-store/http"
               "konbini.service.spine-echo" "konbini.service.spine-echo/http")
  :pathname "src/profiles/"
  :serial t
  :components ((:file "spine")))

(defsystem "konbini.app/full"
  :description "The full profile (Phase 2 plan, WP21): the four capabilities,
each bound to a provider. Included: koseki (required, default-enabled),
fake-akaibu, fake-shimbun and fake-tenki (optional, default-enabled). The fakes
stand until Phases 4 to 6, so it is not released."
  :license "BSD-3-Clause"
  :depends-on ("konbini.app"
               "konbini.service.koseki" "konbini.service.koseki/http"
               "konbini.service.fake-akaibu" "konbini.service.fake-akaibu/http"
               "konbini.service.fake-shimbun" "konbini.service.fake-shimbun/http"
               "konbini.service.fake-tenki" "konbini.service.fake-tenki/http")
  :pathname "src/profiles/"
  :serial t
  :components ((:file "full")))

(defsystem "konbini.app/tests"
  :description "The tests of konbini.app."
  :license "BSD-3-Clause"
  :depends-on ("alexandria" "konbini.app" "konbini.app/full" "konbini.app/spine"
               "konbini.lib.config"
               "konbini.lib.http" "konbini.lib.http/idempotency-key"
               "konbini.lib.identity" "konbini.lib.identity/fixture"
               "konbini.lib.json" "konbini.lib.lifecycle" "konbini.lib.openapi"
               "konbini.lib.openapi/source" "konbini.lib.random"
               "konbini.lib.test-support" "konbini.lib.test-support/canary"
               "konbini.lib.uuidv7"
               "konbini.service.koseki" "konbini.service.koseki/http" "parachute"
               (:require "sb-bsd-sockets"))
  :pathname "tests/"
  :serial t
  :components ((:file "package")
               (:file "http-client")
               (:file "name-scan-support")
               (:file "fragment-support")
               (:file "skeleton-tests")
               (:file "configuration-tests")
               (:file "profile-tests")
               (:file "activation-tests")
               (:file "generation-tests")
               (:file "coordinator-tests")
               (:file "openapi-tests")
               (:file "history-tests")
               (:file "spine-tests")
               (:file "command-tests")
               (:file "admission-tests")
               (:file "http-tests")
               (:file "listener-tests")
               (:file "dispatch-tests")
               (:file "mounts-tests")
               (:file "boundary-tests")
               (:file "request-head-tests")
               (:file "stage-tests")
               (:file "collection-tests")
               (:file "checkpoint-tests")
               (:file "problem-code-tests")
               (:file "target-tests")
               (:file "environment-tests")
               (:file "serve-tests")
               (:file "transport-tests")
               (:file "process-tests")
               (:file "documentation-tests")
               (:file "manifest-tests")
               (:file "operator-tests")
               (:file "effective-config-tests")
               (:file "contract-support")
               (:file "contract-tests")
               (:file "full-tests")
               (:file "contract-full-tests")
               (:file "provider-support")
               (:file "name-scan-tests")
               (:file "swap-tests")
               (:file "predecessor-tests")
               (:static-file "predecessor-routes.sexp"
                :pathname "fixtures/predecessor-routes.sexp")
               (:file "busy-tests")
               (:file "authenticator-tests")
               (:file "administration-tests")
               (:file "key-tests")
               (:file "readiness-tests")
               (:file "resources-tests")
               (:file "service-command-tests")
               (:file "participant-tests")
               (:file "anonymous-origin-tests")
               (:file "koseki-support")
               (:file "koseki-command-tests")
               (:file "koseki-session-tests")
               (:file "koseki-sign-in-tests")
               (:file "koseki-own-session-tests")
               (:file "koseki-password-tests")
               (:file "koseki-account-tests")
               (:file "koseki-setup-token-tests")
               (:file "koseki-api-token-tests")
               (:file "koseki-subject-creation-tests")
               (:file "koseki-state-tests")
               (:file "koseki-key-tests")
               (:file "koseki-audit-tests")
               (:file "participant-port-tests")
               (:file "koseki-deletion-tests")
               (:file "whole-deletion-tests")
               (:file "reconciliation-plan-tests")
               (:file "reconciliation-tests")
               (:file "unknown-subjects-tests")
               (:file "reconciliation-history-tests")
               (:file "ledger-owner-tests")
               (:file "accounts-document-tests")
               (:file "leak-support")
               (:file "leak-sweep-tests")
               (:file "exit-request-tests")
               (:file "exit-start-tests"))
  :perform (test-op (operation component)
             (uiop:symbol-call "KONBINI.LIB.TEST-SUPPORT" "RUN-PACKAGE-TESTS!"
                               "KONBINI.APP.TESTS")))
