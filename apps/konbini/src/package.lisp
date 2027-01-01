(defpackage #:konbini.app
  (:documentation "The Konbini application: the composition shell (ADR 0002).
It holds the application's configuration (ADR 0009), the profile value and
the activation plan (ADR 0002), the startup coordinator, the admission gate,
the listener, the health routes and the `serve` command (ADR 0007, ADR
0015). The Phase 1 plan's work package 11 adds the operator commands.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:mappend)
  (:import-from #:konbini.lib.identity
                #:context-subject-id #:context-principal-kind #:context-request-id
                #:request-context?)
  (:import-from #:konbini.lib.json #:write-json #:json-value?)
  (:import-from #:serapeum #:nlet #:partition)
  (:import-from #:trivia #:ematch)
  (:import-from #:konbini.lib.config
                #:assemble-configuration #:make-declaration #:make-rule
                #:secret-key-text? #:secret-key-octets)
  ;; The route table, its lookup and the request stages are the library's:
  ;; the application has no table or lookup of its own beside them.
  (:import-from #:konbini.lib.http
                #:find-route #:route-table-routes #:route-capability #:route-operation #:route-mount
                #:operation-handler-factory #:operation-id #:operation-stages?
                #:operation-stages-fault #:operation-stages-private-value?
                #:operation-allows?
                #:make-operation-stages #:make-cursor-key
                #:make-application-stages #:make-request-head #:run-request-stages
                #:stage-protocol-violated
                #:make-refusal #:refusal-code #:refusal-allow #:refusal-retry-after
                #:refusal-issues #:refusal-members
                #:refusal-problem #:refusal-member-fault #:refusal? #:operation-kind #:operation-authentication
                #:+problem-type-prefix+ #:+problem-media-type+ #:read-problem-catalog
                #:find-catalog-entry #:entry-status #:entry-owner #:catalog-invalid #:make-problem
                #:problem #:problem-status
                #:problem-json #:unexpected-condition-problem
                #:validate-mounts #:mount-map-entries #:read-route-manifest
                #:compose-route-table
                #:http-surface-error
                #:if-none-match?)
  (:import-from #:konbini.lib.openapi
                #:embedded-document #:check-base #:check-fragment #:fragment-capability
                #:compose #:compose-problems #:canonical-json #:canonical-digest #:make-route-triple
                #:table-triples #:document-triples #:compare-routes
                #:document-invalid #:document-invalid-reason #:document-invalid-pointer
                #:composition-failed #:composition-failed-reason
                #:composition-failed-capability #:composition-failed-pointer
                #:composition-failed-detail
                #:comparison-failed #:comparison-failed-reason #:comparison-failed-triple
                #:canonical-unwritable #:canonical-unwritable-reason
                #:triple-method #:triple-operation-id
                #:publication-findings #:finding-reason #:finding-pointer #:finding-detail)
  (:import-from #:konbini.lib.json #:parse-json #:json-malformed #:json-malformed-reason
                #:json-object?)
  (:export
   #:configured-service
   #:make-configured-service
   #:configured-service-name
   #:configured-service-required?
   #:configured-service-default-enabled?
   #:configured-service-database?
   #:service-enabled-key
   #:application-declarations
   #:database-declarations
   #:application-rules
   #:database-rules
   #:activation
   #:activation-compiled-in
   #:activation-enabled
   #:service-enabled?
   #:activation-context
   #:assemble-application-configuration
   ;; Conditions
   #:profile-invalid #:profile-invalid-reason #:profile-invalid-service
   #:profile-invalid-participant
   #:activation-invalid #:activation-invalid-reason #:activation-invalid-name
   #:application-not-stopped #:application-not-stopped-state
   #:worker-report-invalid #:worker-report-invalid-reason
   #:worker-report-invalid-service #:worker-report-invalid-event
   #:multiple-authenticators #:multiple-authenticators-services
   #:service-spec-invalid #:service-spec-invalid-reason #:service-spec-invalid-service
   #:private-value-misplaced #:private-value-misplaced-service
   #:private-value-misplaced-operation
   #:event-code-reserved #:event-code-reserved-service #:event-code-reserved-code
   ;; The profile value
   #:service-spec #:make-service-spec #:service-spec-id #:service-spec-name
   #:service-spec-required? #:service-spec-default-enabled?
   #:service-spec-constructor #:service-spec-capabilities #:service-spec-authenticator
   #:capability-spec #:make-capability-spec #:capability-spec-id
   #:capability-spec-default-mount #:capability-spec-manifest #:capability-spec-name
   #:capability-spec-fragment #:capability-spec-administration
   #:administration-group #:administration-group? #:make-administration-group
   #:administration-group-manifest #:administration-group-fragment
   ;; The operator commands of a service (ADR 0014, "First administrator")
   #:service-spec-commands
   #:operator-command #:make-operator-command #:operator-command-id #:operator-command-name
   #:operator-command-options #:operator-command-description #:operator-command-writes?
   #:operator-command-function
   #:command-option #:make-command-option #:command-option-id #:command-option-name
   #:command-option-placeholder #:command-option-required? #:command-option-secret?
   ;; The OpenAPI documents (ADR 0008)
   #:application-base-document #:check-profile-documents
   #:compose-profile-document #:profile-enablements #:profile-publication-faults
   #:publication-fault #:publication-fault? #:publication-fault-enabled
   #:publication-fault-reason #:publication-fault-pointer #:publication-fault-detail
   #:profile-documents-invalid #:profile-documents-invalid-reason
   #:profile-documents-invalid-service #:profile-documents-invalid-capability
   #:profile-documents-invalid-detail
   #:capability-mount-key #:capability-declarations
   #:administration-mount-key #:administration-declarations
   #:service-spec-database? #:service-spec-depends-on
   #:service-spec-declarations #:service-spec-rules
   #:service-spec-stall-thresholds-seconds
   ;; The deletion participants (ADR 0002, "Deletion participants"; ADR 0012)
   #:service-spec-deletion-participant #:service-spec-deletion-purge
   #:service-spec-deletion-receipts #:service-spec-deletion-subjects
   #:profile-participants #:call-with-deletion-opening
   #:participant-identifiers #:make-participant-port
   ;; The reconciliation of deletions (ADR 0012, "Tombstone authority and reconciliation")
   #:+reconciliation-operations+ #:service-spec-reconciliation
   #:service-spec-after-reconciliation #:profile-reconciler
   #:participant-not-running #:participant-not-running-service #:participant-not-running-state
   #:profile #:make-profile #:profile-id #:profile-services #:profile-service
   #:profile-configured-services #:assemble-profile-configuration
   ;; The activation plan
   #:activation-plan #:make-activation-plan #:activation-plan-profile
   #:activation-plan-enabled #:activation-plan-disabled
   #:configuration-settings #:plan-enabled? #:plan-lock-names #:plan-authenticating-service
   ;; The process generation and the log level
   #:make-process-generation #:configured-log-level
   ;; The runtime
   #:final-report #:final-report-complete? #:final-report-failures
   #:final-report-aborts #:final-report-unreleased
   #:service-runtime #:service-runtime-name #:service-runtime-state
   #:service-runtime-rows #:service-runtime-reason #:service-runtime-service
   #:application-runtime #:application-runtime? #:make-application
   #:monotonic-ms
   #:application-state #:application-rows #:application-process-generation
   #:application-plan #:application-services #:application-final-report
   #:application-exit-status
   ;; The coordinator
   #:request-stop! #:start-application! #:stop-application!
   #:report-worker-event! #:wait-for-stop-request!
   ;; The admission gate
   #:admission-gate #:admission-gate? #:make-admission-gate
   #:open-admission-gate! #:close-admission-gate! #:admission-gate-open?
   #:admission-in-flight #:admit-request! #:release-request!
   #:call-with-admission #:wait-for-admitted-requests!
   #:admission-not-held
   ;; Requests, responses and routes
   #:classify-request #:live-response #:readiness-response #:openapi-response
   #:response? #:handler-response #:problem-response
   #:application-problems #:handle-arrival!
   #:parse-request-target #:request-query-string #:declared-length #:client-request-id?
   ;; The transport rules (ADR 0014)
   #:trusted-addresses #:parse-trusted-addresses #:trusted-address?
   #:transport-decision
   ;; The rate limit (ADR 0003, "Request limits")
   #:rate-decision #:rate-limiter #:make-rate-limiter #:take-rate-slot!
   #:rate-limiter-size
   ;; Mounts (ADR 0003)
   #:composition #:composition-table #:composition-mounts #:composition-capabilities
   #:mounted-capabilities #:contributing-capabilities #:check-capability-providers #:mount-bindings
   #:validate-capability-mounts
   #:refusal-owner #:refusal-mount-key #:make-capability-url-builder
   #:composition? #:capability-spec?
   #:capability-provider-invalid #:capability-provider-invalid-reason
   #:capability-provider-invalid-capability
   ;; The listener
   #:listener #:listener? #:start-listener! #:stop-listener! #:listener-alive?
   #:listener-timeouts #:make-listen-function
   #:listener-start-failed #:listener-start-failed-reason
   ;; Readiness and the request handler
   #:application-readiness #:application-health-report
   #:handle-request! #:application-in-flight
   ;; The process edge and `serve`
   #:environment-pairs #:konbini-variables #:make-environment-reader
   #:make-secret-resolver
   #:signal-box #:signal-box? #:make-signal-box #:note-signal! #:signals-noted
   #:install-signal-handlers!
   #:signal-relay #:signal-relay? #:start-signal-relay! #:stop-signal-relay!
   #:run-application! #:serve!
   #:report-thread-failure!
   ;; The process edge (ADR 0015)
   #:make-utf-8-output-stream #:use-utf-8-streams!
   #:fresh-random-state #:reseed-random-state!
   #:running-heap-mb #:heap-mismatch?
   #:gc-box #:gc-box? #:make-gc-box #:note-collection! #:take-collections!
   #:gc-total-ms #:install-gc-hook! #:log-collections! #:process-observations
   #:failure-box #:failure-box? #:make-failure-box #:note-failure!
   #:failures-noted #:arm-failure-box! #:disarm-failure-box!
   #:failure-action #:failure-frames #:failure-thread-name #:failure-line #:make-failure-hook
   #:install-failure-hook!
   ;; The README's variable list (ADR 0015, "Documentation")
   #:variable-rows #:variable-table #:readme-variable-block
   #:replace-readme-variable-block
   ;; The command line and the toplevel of the executable
   #:build-facts #:build-facts? #:make-build-facts
   #:build-facts-version #:build-facts-profile #:build-facts-profile-factory
   #:build-facts-revision #:revision?
   #:command-outcome #:make-toplevel
   ;; The operator commands (ADR 0005)
   #:backup-manifest #:backup-manifest? #:make-backup-manifest
   #:backup-manifest-service #:backup-manifest-fingerprint
   #:backup-manifest-revision #:backup-manifest-sqlite-version
   #:backup-manifest-history #:backup-manifest-completed-at
   #:backup-manifest-verified? #:make-command-interrupter
   #:manifest-text #:parse-manifest #:manifest-path #:rfc-3339-utc
   #:command-interrupted #:command-interrupted-signal-number
   #:install-command-signal-handlers! #:run-operator-command! #:run-effective-config!))
