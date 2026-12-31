(defpackage #:konbini.service.koseki
  (:documentation "Koseki, the accounts service (ADR 0012, ADR 0014): it owns one SQLite
database and implements the lifecycle protocol of konbini.lib.lifecycle. Loading it opens
nothing, starts nothing and reads no environment. Every mutable thing of a service is a
slot of the instance.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.config
                #:declaration-default-kind #:declaration-key #:make-declaration #:make-rule
                #:reveal-secret #:secret-handle #:secret-key-octets #:secret-key-text?
                #:secret-reference-payload)
  (:import-from #:konbini.lib.idempotency #:idempotency-fragment)
  (:import-from #:konbini.lib.lifecycle
                #:check-operation! #:drain-service! #:make-health #:operation-remaining-ms
                #:preflight-service! #:record-handle! #:service-health #:start-service!
                #:stop-service!)
  (:import-from #:konbini.lib.sqlite
                #:check-database-readiness #:close-connection! #:close-pool!
                #:close-readiness-probe! #:database-history-state #:make-migration
                #:make-pool! #:make-registry #:migration-fragment-statements
                #:open-connection! #:open-readiness-probe! #:pool-lost-count)
  (:export #:koseki #:make-koseki-service #:koseki-pool
           #:koseki-registry
           #:koseki-history-not-current #:koseki-history-not-current-state
           ;; what a started service holds beside its pool (WP20, WP21)
           #:koseki-password-hasher #:koseki-dummy-phc #:koseki-blocklist
           #:koseki-attempt-budget #:koseki-verifier-keys
           ;; conditions
           #:argon2-unavailable #:argon2-unavailable-reason
           #:argon2-failed #:argon2-failed-code
           #:password-hash-unacceptable
           #:hash-capacity-unavailable
           #:verifier-keys-invalid #:verifier-keys-invalid-reason #:verifier-keys-invalid-names
           #:wiped-secret-used #:attempt-budget-inconsistent
           ;; the refusal that names no argument, for the HTTP facet too
           #:%require-unprinted
           ;; password.lisp: the password policy, pure
           #:+password-minimum-length+ #:+password-maximum-length+
           #:password #:make-password #:password-problem #:wipe-password!
           #:blocklist #:make-blocklist #:blocklist-count
           ;; phc.lisp: the stored form of a hash, pure
           #:phc-standing
           ;; argon2.lisp: the binding of libargon2
           #:argon2 #:make-argon2 #:open-argon2! #:argon2-verify #:argon2-hash
           ;; hashing.lisp: the hash slots
           #:password-hasher #:make-password-hasher #:with-hash-slot #:call-with-hash-slot
           #:hash-password #:verify-password #:make-dummy-phc
           ;; budget.lisp: the decisions of the authentication budgets, pure
           #:attempt-keys #:budget-entry #:make-budget-entry #:entry-window-start
           #:entry-kept #:entry-held #:entry-at #:entry-count #:entry-retry-after
           #:take-unit #:settle-unit #:attempt-settlement
           ;; attempt-budget.lisp: their table and its lock
           #:attempt-budget #:make-attempt-budget #:reserve-attempt! #:settle-attempt!
           #:tracked-entry-count
           ;; credentials.lisp: the text of a session, an API token and a setup token, pure
           #:credential #:make-credential #:credential-kind #:credential-id
           #:credential-text #:parse-credential #:wipe-credential!
           ;; verifier-keys.lisp: the stored form of a credential, pure
           #:verifier-key #:make-verifier-key #:verifier-keys #:make-verifier-keys
           #:accepted-generations #:make-verifier #:verifier-matches?
           ;; csrf.lisp, pure
           #:csrf-token #:csrf-token-matches?
           ;; configuration.lisp, pure
           #:koseki-declarations #:koseki-rules #:configured-verifier-keys))
