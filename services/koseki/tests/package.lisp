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

(defpackage #:konbini.service.koseki.deletion-model.tests
  (:documentation "The reference model of the deletion-work machine (the verification plan; the state
model, DEL-01 to DEL-10): pure, written from the model's text and never from the product's. It uses
nothing of Konbini.")
  (:use #:common-lisp)
  (:export #:initial-work #:run-work-command))

(defpackage #:konbini.service.koseki.tests
  (:documentation "The tests of konbini.service.koseki. They reuse one database path in an
image: see CALL-WITH-DIRECTORY.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.idempotency
                #:+idempotency-window-ms+ #:idempotency-fragment #:make-keyed-request
                #:make-record-name #:make-stored-response #:remove-expired-records!
                #:store-response! #:stored-response-body #:stored-response-headers
                #:stored-response-status)
  (:import-from #:konbini.lib.identity.fixture #:fixture-request-context)
  (:import-from #:konbini.lib.lifecycle
                #:drain-service! #:health-degraded? #:health-ready? #:health-reasons
                #:ledger-held-kinds #:make-handle-ledger #:make-operation-context
                #:operation-aborted #:operation-deadline-exceeded #:operation-remaining-ms
                #:preflight-service!
                #:release-handles! #:service-health #:start-service! #:stop-service!)
  (:import-from #:konbini.lib.logging #:encode-event #:event-code #:event-fields #:event-level
                #:make-event)
  (:import-from #:konbini.lib.json #:json-object-from-alist #:json-object-get #:parse-json
                #:write-json)
  (:import-from #:konbini.lib.sqlite
                #:acquire-database-lock! #:close-connection! #:compute-migration-digest
                #:connection-misuse #:database-busy #:database-constraint-violation
                #:database-pool-exhausted #:database-statement-failed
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
  (:import-from #:konbini.lib.test-support.canary
                #:octets #:utf-8 #:hex-text #:base64-text #:base64url-text #:sha-256 #:sha-1 #:md5 #:word-32
                #:*encodings*
                #:canary #:make-canary #:canary-name #:canary-octets #:canary-refused
                #:canary-refused-reason #:make-canary-search #:canary-search-forms
                #:refuse-content #:content-unsearchable #:content-unsearchable-place
                #:search-content #:search-answer #:search-condition #:search-database)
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
                #:wipe-password! #:wipe-credential! #:wiped-secret-used
                #:+login-name-maximum-length+ #:+display-name-maximum-length+
                #:normalized-login-name #:normalized-display-name
                #:+audit-event-kinds+ #:append-audit-event!
                #:provision-account! #:active-administrator-check
                #:sign-in-candidate #:make-sign-in-candidate #:candidate-subject
                #:candidate-state #:candidate-phc #:candidate-version #:find-sign-in-candidate
                #:candidate-current? #:replace-password-hash!
                #:session-effective? #:touch-due? #:remaining-session-seconds #:judge-session
                #:session #:make-session #:session-id #:session-subject #:session-permissions
                #:session-generation #:session-issued-at #:session-last-used-at
                #:issue-session! #:authenticate-session!
                #:call-with-attempt #:with-attempt
                #:service-now #:service-identifier #:log-service-event! #:session-lifetimes
                #:create-admin! #:sign-in!
                ;; the accessors of ACCOUNT are not imported: the model's have their names
                #:make-account #:last-administrator? #:judge-replacement
                #:find-account #:list-accounts #:other-counted-administrators #:replace-account!
                #:list-sessions #:find-live-session #:rotate-session! #:revoke-session!
                #:revoke-sessions! #:%new-session-credential
                #:find-password-candidate #:install-password! #:change-password!
                ;; WP28 to WP30
                #:new-credential
                #:look-up-keyed-request #:call-with-keyed-transaction
                #:setup-token #:make-setup-token #:setup-token-id #:setup-token-subject
                #:setup-token-issued-at #:setup-token-expires-at #:setup-token-generation
                #:redemption-token #:redemption-revision #:redemption-account
                #:revoke-setup-tokens! #:issue-setup-token! #:find-redemption-candidate #:redeem!
                #:redeem-setup-token!
                #:api-token-live? #:api-token-state #:effective-permissions
                #:api-token #:make-api-token #:api-token-id #:api-token-subject #:api-token-label
                #:api-token-permissions #:api-token-issued-at #:api-token-last-used-at
                #:api-token-expires-at #:api-token-generation #:api-token-revoked-at
                #:revoke-api-tokens! #:create-api-token! #:rotate-api-token! #:revoke-api-token!
                #:find-api-token #:list-api-tokens #:authenticate-api-token!
                #:judge-state-change #:set-account-state!
                ;; WP27, WP31 and WP32
                #:verifier-generation-in-use #:verifier-generation-in-use-uses
                #:verifier-generation-in-use-names
                #:generation-use #:make-generation-use #:generation-use-purpose
                #:generation-use-generation #:generation-use-sessions #:generation-use-api-tokens
                #:generation-use-setup-tokens
                #:lost-generations #:generation-digest #:accepted-generation-rows
                #:judge-generations #:count-dependent-artifacts #:record-accepted-generations!
                #:*koseki-invariants* #:invariant #:make-invariant #:invariant-name
                #:invariant-severity #:invariant-query #:invariant-findings
                #:finding #:make-finding #:finding-name #:finding-severity #:finding-count
                #:finding-subjects
                #:audit-database!
                #:+maintenance-steps+ #:+maintenance-batch-rows+ #:+maintenance-wait-ms+
                #:+maintenance-stall-seconds+ #:next-maintenance-step #:maintenance-wait-ms
                #:retention-cut-off #:run-maintenance-batch!
                #:audit-event #:make-audit-event #:audit-event-id #:audit-event-kind
                #:audit-event-outcome #:audit-event-subject #:audit-event-resource
                #:audit-event-actor #:audit-event-request-id #:audit-event-created-at
                #:list-audit-events
                ;; WP34 to WP37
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
                #:find-deletion-operation #:find-subject-deletion #:list-deletion-operations
                #:find-tombstone
                #:admit-deletion! #:request-deletion! #:delete-own-account! #:resume-deletion!
                #:deletion-due? #:claim-deletion! #:acknowledge-participant! #:record-not-in-build! #:fail-deletion!
                #:release-deletion! #:recover-deletions! #:finalize-deletion!
                ;; WP38
                #:list-tombstones #:list-pending-deletions #:readmit-account-deletion!
                #:record-tombstone! #:unknown-subjects #:warn-without-administrator!
                #:next-deletion-step #:deletion-wait-over? #:koseki-stall-thresholds-seconds #:make-koseki-supervisor
                #:service-deletion-participants #:service-deletion-policy
                #:deleted-account #:make-deleted-account #:deleted-account-subject
                #:deleted-account-deleted-at)
  (:import-from #:konbini.service.koseki.http
                #:session-cookie #:cleared-session-cookie #:koseki-manifest
                #:koseki-authenticator #:presented-session-text #:admit-sign-in! #:sign-in-validator
                #:sign-in-stages
                #:session-body
                #:koseki-administration-manifest
                #:list-page-scope #:read-list-page #:list-page-after #:list-page-answer
                #:path-identifier-issue #:presented-session?
                #:account-body #:account-entity-tag #:account-changes-validator
                #:password-change-validator #:admit-password-change!
                #:presented-bearer-text #:token-answer
                #:koseki-gate #:stored-answer #:not-replayable-response #:replayed-answer
                #:record-answer
                #:setup-token-metadata #:issued-setup-token-body #:admit-redemption!
                #:redemption-validator
                #:api-token-metadata #:api-token-body #:api-token-creation-validator
                #:subject-creation-validator #:subject-state-validator
                #:audit-event-body
                #:deletion-operation-body #:deletion-accepted-body #:own-deletion-validator
                #:delete-own-account-stages #:request-deletion-stages
                #:list-deletion-operations-stages #:deletion-operation-stages
                #:resume-deletion-stages)
  (:import-from #:konbini.service.koseki.model.tests
                #:+model-version+ #:account-created-at #:account-display-name
                #:account-login-name #:account-password #:account-permissions
                #:account-revision #:account-state #:account-subject #:account-updated-at
                #:counted-administrators #:initial-state #:no-active-admin? #:projection
                #:run-command #:state-accounts #:state-now)
  (:import-from #:serapeum #:nlet)
  (:import-from #:parachute #:define-test #:fail #:false #:is #:true))
