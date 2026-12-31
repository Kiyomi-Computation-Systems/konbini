(defpackage #:konbini.service.koseki.model.tests
  (:documentation "The reference model of Koseki (the verification plan, \"Independent
executable reference model\"): a pure function from a state and a command to the next state,
the outcome and the effects, written from the state model alone. It uses nothing of Konbini,
so it cannot repeat a defect of the code it judges.")
  (:use #:common-lisp)
  (:export #:+model-version+ #:initial-state #:state-now #:state-accounts #:run-command
           #:counted-administrators #:no-active-admin?
           #:account #:account-subject #:account-login-name #:account-display-name
           #:account-permissions #:account-state #:account-revision #:account-created-at
           #:account-updated-at #:account-password #:projection))

(defpackage #:konbini.service.koseki.tests
  (:documentation "The tests of konbini.service.koseki. They reuse one database path in an
image: see CALL-WITH-DIRECTORY.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.idempotency
                #:idempotency-fragment #:make-keyed-request #:make-record-name
                #:make-stored-response #:store-response!)
  (:import-from #:konbini.lib.lifecycle
                #:drain-service! #:health-degraded? #:health-ready? #:health-reasons
                #:ledger-held-kinds #:make-handle-ledger #:make-operation-context
                #:operation-aborted #:operation-deadline-exceeded #:preflight-service!
                #:release-handles! #:service-health #:start-service! #:stop-service!)
  (:import-from #:konbini.lib.logging #:encode-event #:event-code #:make-event)
  (:import-from #:konbini.lib.sqlite
                #:acquire-database-lock! #:close-connection! #:compute-migration-digest
                #:database-constraint-violation #:database-pool-exhausted
                #:database-unavailable #:database-unavailable-reason #:execute!
                #:make-migration #:make-registry
                #:migrate-database!
                #:migration-digest #:migration-fragment-findings #:migration-history-mismatch
                #:migration-id #:open-connection! #:pool-closed? #:query-rows #:query-value
                #:loaded-sqlite-version #:registry-migrations #:registry-service
                #:with-pooled-connection #:with-read-transaction #:with-write-transaction)
  (:import-from #:konbini.lib.test-support
                #:check-property #:draw-below #:draw-choice #:draw-weighted #:gen-uuid
                #:make-random-source)
  (:import-from #:konbini.lib.uuidv7 #:make-uuidv7 #:uuidv7?)
  (:import-from #:konbini.service.koseki
                #:koseki-history-not-current #:koseki-history-not-current-state #:koseki-pool
                #:koseki-registry #:make-koseki-service
                #:koseki-password-hasher #:koseki-dummy-phc #:koseki-blocklist
                #:koseki-attempt-budget #:koseki-verifier-keys
                #:argon2-unavailable #:argon2-unavailable-reason
                #:argon2-failed #:argon2-failed-code #:password-hash-unacceptable
                #:hash-capacity-unavailable #:verifier-keys-invalid
                #:verifier-keys-invalid-reason #:verifier-keys-invalid-names
                #:+password-minimum-length+ #:+password-maximum-length+
                #:make-password #:password-problem #:make-blocklist #:blocklist-count
                #:phc-standing
                #:make-argon2 #:open-argon2! #:argon2-verify #:argon2-hash
                #:make-password-hasher #:with-hash-slot #:call-with-hash-slot #:hash-password
                #:verify-password #:make-dummy-phc
                #:attempt-keys #:make-budget-entry #:entry-window-start #:entry-kept
                #:entry-held #:entry-at #:entry-count #:entry-retry-after #:take-unit
                #:settle-unit #:attempt-settlement
                #:make-attempt-budget #:reserve-attempt! #:settle-attempt!
                #:tracked-entry-count
                #:make-credential #:credential-kind #:credential-id #:credential-text
                #:parse-credential
                #:make-verifier-key #:make-verifier-keys #:accepted-generations
                #:make-verifier #:verifier-matches?
                #:csrf-token #:csrf-token-matches?
                #:koseki-declarations #:koseki-rules #:configured-verifier-keys
                #:wipe-password! #:wipe-credential! #:wiped-secret-used)
  (:import-from #:konbini.service.koseki.http #:session-cookie #:cleared-session-cookie)
  (:import-from #:konbini.service.koseki.model.tests
                #:+model-version+ #:account-created-at #:account-display-name
                #:account-login-name #:account-password #:account-permissions
                #:account-revision #:account-state #:account-subject #:account-updated-at
                #:counted-administrators #:initial-state #:no-active-admin? #:projection
                #:run-command #:state-accounts #:state-now)
  (:import-from #:serapeum #:nlet)
  (:import-from #:parachute #:define-test #:fail #:false #:is #:true))
