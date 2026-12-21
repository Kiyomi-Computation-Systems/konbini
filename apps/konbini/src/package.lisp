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
   #:assemble-application-configuration))
