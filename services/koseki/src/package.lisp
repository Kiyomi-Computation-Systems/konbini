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
  (:import-from #:konbini.lib.idempotency
                #:+idempotency-window-ms+ #:idempotency-fragment #:keyed-request #:keyed-request-name #:look-up-request
                #:recheck-request #:record-name-key #:record-name-method #:record-name-operation
                #:record-name-path #:record-name-subject #:remove-expired-records!
                #:store-response!)
  ;; the functions of the events are called by name, KONBINI.LIB.LEASES:CLAIM and so on: their names
  ;; say too little here
  (:import-from #:konbini.lib.leases
                #:lease-attempt #:lease-expires-at-ms #:lease-failure-count #:lease-generation
                #:lease-next-due-ms #:lease-policy #:lease-process-recoveries #:lease-state
                #:lease-token #:make-lease #:make-lease-policy)
  (:import-from #:konbini.lib.lifecycle
                #:check-operation! #:drain-service! #:drain-supervisor! #:handle-still-held
                #:health-ready? #:health-reasons #:make-health #:make-operation-context
                #:make-supervisor #:make-worker-declaration #:operation-remaining-ms
                #:preflight-service! #:record-handle! #:service-health #:start-service!
                #:start-supervisor! #:stop-service! #:stop-supervisor! #:supervisor-health
                #:worker-cancellation #:worker-cancelled? #:worker-heartbeat! #:worker-progress! #:worker-report!)
  (:import-from #:konbini.lib.logging #:event-code? #:make-event)
  (:import-from #:konbini.lib.sqlite
                #:check-database-readiness #:close-connection! #:close-pool!
                #:close-readiness-probe! #:database-history-state #:make-migration
                #:make-pool! #:make-registry #:migration-fragment-statements
                #:open-connection! #:truncate-log! #:open-readiness-probe! #:pool-lost-count
                #:connection #:database-busy #:database-error #:database-statement-failed
                #:database-statement-failed-code #:execute! #:query-rows #:query-value
                #:with-pooled-connection #:with-read-transaction #:with-write-transaction)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.uuidv7 #:make-uuidv7 #:uuidv7? #:+uuidv7-random-octet-count+)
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
           #:verifier-generation-in-use #:verifier-generation-in-use-uses
           #:verifier-generation-in-use-names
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
           #:koseki-declarations #:koseki-rules #:configured-verifier-keys
           ;; names.lisp, pure
           #:+login-name-maximum-length+ #:+display-name-maximum-length+
           #:normalized-login-name #:normalized-display-name
           ;; audit-events.lisp
           #:+audit-event-kinds+ #:append-audit-event!
           ;; accounts.lisp: the store of accounts and passwords, and the words of the permissions
           #:+stored-permissions+
           #:provision-account! #:active-administrator-check
           #:sign-in-candidate #:candidate-subject #:candidate-state
           #:candidate-phc #:candidate-version #:find-sign-in-candidate #:candidate-current?
           #:replace-password-hash!
           ;; session-rules.lisp, pure
           #:session-effective? #:touch-due? #:remaining-session-seconds #:judge-session
           ;; sessions.lisp: the store of sessions
           #:session #:make-session #:session-id #:session-subject #:session-permissions
           #:session-generation #:session-issued-at #:session-last-used-at
           #:issue-session! #:authenticate-session!
           ;; attempt.lisp
           #:call-with-attempt #:with-attempt
           ;; the service as its commands and its HTTP facet use it
           #:service-now #:service-identifier #:log-service-event! #:session-lifetimes
           #:new-credential #:setup-token-lifetime #:api-token-maximum
           ;; create-admin.lisp, sign-in.lisp
           #:create-admin! #:sign-in!
           ;; account-rules.lisp, pure
           #:account #:make-account #:account-subject #:account-login-name
           #:account-display-name #:account-permissions #:account-state #:account-revision
           #:account-created-at #:account-updated-at
           #:last-administrator? #:judge-replacement
           ;; account-records.lisp: reading and replacing accounts
           #:find-account #:list-accounts #:other-counted-administrators #:replace-account!
           ;; session-operations.lisp: what is done to a session once it stands
           #:list-sessions #:find-live-session #:rotate-session! #:revoke-session!
           #:revoke-sessions! #:%new-session-credential
           ;; password-change.lisp
           #:find-password-candidate #:install-password! #:change-password!
           ;; keyed-records.lisp: the transaction of an operation that takes an idempotency key
           #:look-up-keyed-request #:call-with-keyed-transaction
           ;; setup-tokens.lisp, redemption.lisp
           #:setup-token #:make-setup-token #:setup-token-id
           #:setup-token-issued-at #:setup-token-expires-at #:setup-token-generation
           #:redemption-token #:redemption-revision #:redemption-account
           #:revoke-setup-tokens! #:issue-setup-token! #:find-redemption-candidate #:redeem!
           #:redeem-setup-token!
           ;; api-token-rules.lisp, pure
           #:api-token-live? #:api-token-state #:effective-permissions
           ;; api-tokens.lisp: the store of API tokens
           #:api-token #:make-api-token #:api-token-id #:api-token-subject #:api-token-label
           #:api-token-permissions #:api-token-issued-at #:api-token-last-used-at
           #:api-token-expires-at #:api-token-generation #:api-token-revoked-at
           #:revoke-api-tokens! #:create-api-token! #:rotate-api-token! #:revoke-api-token!
           #:find-api-token #:list-api-tokens #:authenticate-api-token!
           ;; account-state.lisp
           #:judge-state-change #:set-account-state!
           ;; key-generations.lisp, pure: what is accepted, and who still needs what is not (WP31)
           #:generation-use #:make-generation-use #:generation-use-purpose
           #:generation-use-generation #:generation-use-sessions #:generation-use-api-tokens
           #:generation-use-setup-tokens
           #:lost-generations #:generation-digest #:accepted-generation-rows #:judge-generations
           ;; key-generation-records.lisp: the same against the database
           #:count-dependent-artifacts #:record-accepted-generations!
           ;; invariants.lisp: what must be true of the rows at rest
           #:*koseki-invariants* #:invariant #:make-invariant #:invariant-name
           #:invariant-severity #:invariant-findings
           #:finding #:make-finding #:finding-name #:finding-severity #:finding-count
           #:finding-subjects
           ;; audit-command.lisp: the operator command audit
           #:audit-database!
           ;; maintenance-rules.lisp, pure (WP32)
           #:+maintenance-steps+ #:+maintenance-batch-rows+ #:+maintenance-wait-ms+
           #:+maintenance-stall-seconds+ #:next-maintenance-step #:maintenance-wait-ms
           #:retention-cut-off
           ;; maintenance.lisp, maintenance-worker.lisp
           #:run-maintenance-batch!
           ;; deletion-rules.lisp, pure (WP34 to WP37)
           #:+deletion-trigger-texts+ #:+deletion-state-texts+ #:+participant-status-texts+
           #:deletion-participant #:make-deletion-participant #:deletion-participant-id
           #:deletion-participant-status #:deletion-participant-failures
           #:deletion-participant-settled-at
           #:deletion-operation #:make-deletion-operation #:deletion-operation-id
           #:deletion-operation-subject #:deletion-operation-trigger #:deletion-operation-state
           #:deletion-operation-attempts #:deletion-operation-finalization-failures
           #:deletion-operation-process-recoveries #:deletion-operation-next-due
           #:deletion-operation-reason #:deletion-operation-lease-token
           #:deletion-operation-lease-expires-at #:deletion-operation-lease-generation
           #:deletion-operation-created-at #:deletion-operation-completed-at
           #:deletion-operation-participants
           #:deletion-policy #:judge-deletion-request #:snapshot-at-claim #:charge-target
           #:finalization-permitted? #:judge-purge-answer
           ;; deletion-records.lisp, deletion-admission.lisp
           #:find-deletion-operation #:find-subject-deletion #:list-deletion-operations
           #:find-tombstone
           #:admit-deletion! #:request-deletion! #:delete-own-account! #:resume-deletion!
           ;; deletion-leases.lisp, deletion-finalization.lisp
           #:deletion-due? #:claim-deletion! #:acknowledge-participant! #:record-not-in-build! #:fail-deletion!
           #:release-deletion! #:recover-deletions! #:finalize-deletion!
           ;; reconciliation.lisp: the port of five, and what a start asks after the pass (WP38)
           #:list-tombstones #:list-pending-deletions #:readmit-account-deletion!
           #:record-tombstone! #:unknown-subjects #:warn-without-administrator!
           ;; deletion-step.lisp, pure, and deletion-worker.lisp
           #:next-deletion-step #:deletion-wait-over? #:koseki-stall-thresholds-seconds #:make-koseki-supervisor
           ;; the participants of the build and the policy, as the service was given them
           #:service-deletion-participants #:service-deletion-policy
           ;; the value of a tombstone (account-rules.lisp)
           #:deleted-account #:make-deleted-account #:deleted-account-subject
           #:deleted-account-deleted-at
           ;; audit-records.lisp: reading the audit events
           #:audit-event #:make-audit-event #:audit-event-id #:audit-event-kind
           #:audit-event-outcome #:audit-event-subject #:audit-event-resource
           #:audit-event-actor #:audit-event-request-id #:audit-event-created-at
           #:list-audit-events))
