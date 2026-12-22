(defpackage #:konbini.app
  (:documentation "The Konbini application: the composition shell (ADR 0002).
So far it holds the application's configuration: the declarations the
application owns, the database keys of each service, the cross-key rules,
and the assembly of the effective configuration (ADR 0009). The Phase 1
plan's later work packages add the startup coordinator, the listener and
the commands.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:mappend)
  (:import-from #:serapeum #:nlet)
  (:import-from #:trivia #:ematch)
  (:import-from #:konbini.lib.config
                #:assemble-configuration #:make-declaration #:make-rule)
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
   #:activation-invalid #:activation-invalid-reason #:activation-invalid-name
   #:application-not-stopped #:application-not-stopped-state
   #:worker-report-invalid #:worker-report-invalid-reason
   #:worker-report-invalid-service #:worker-report-invalid-event
   ;; The profile value
   #:service-spec #:make-service-spec #:service-spec-id #:service-spec-name
   #:service-spec-required? #:service-spec-default-enabled?
   #:service-spec-constructor #:service-spec-route-provider
   #:service-spec-database? #:service-spec-depends-on
   #:service-spec-declarations #:service-spec-rules
   #:service-spec-stall-thresholds-seconds
   #:profile #:make-profile #:profile-id #:profile-services #:profile-service
   #:profile-configured-services #:assemble-profile-configuration
   ;; The activation plan
   #:activation-plan #:make-activation-plan #:activation-plan-profile
   #:activation-plan-enabled #:activation-plan-disabled
   #:configuration-settings #:plan-enabled? #:plan-lock-names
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
   #:report-worker-event!
   ;; The command line and the toplevel of the executable
   #:build-facts #:build-facts? #:make-build-facts
   #:build-facts-version #:build-facts-profile
   #:command-outcome #:make-toplevel))
