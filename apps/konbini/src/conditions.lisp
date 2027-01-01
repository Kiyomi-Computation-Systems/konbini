;;;; The conditions of the composition shell.

(in-package #:konbini.app)

(define-condition profile-invalid (error)
  ((reason :initarg :reason :reader profile-invalid-reason
           :documentation "One of :DUPLICATE-SERVICE, :UNKNOWN-DEPENDENCY,
:SELF-DEPENDENCY, :DEPENDENCY-CYCLE, :REQUIRED-NOT-DEFAULT-ENABLED,
:REQUIRED-DEPENDS-ON-OPTIONAL, :DUPLICATE-CAPABILITY, :RESERVED-CAPABILITY,
:DUPLICATE-COMMAND, :RESERVED-COMMAND, :DUPLICATE-PARTICIPANT,
:DUPLICATE-RECONCILIATION, :STARTED-BEFORE-RECONCILIATION.")
   (service :initarg :service :initform nil :reader profile-invalid-service
            :documentation "The id of the first service in profile order that
the reason is about.")
   (participant :initarg :participant :initform nil :reader profile-invalid-participant
                :documentation "The identifier of a :DUPLICATE-PARTICIPANT, else NIL."))
  (:report (lambda (condition stream)
             (format stream "The profile is invalid: ~(~A~) at ~(~A~)~@[ (~A)~]."
                     (profile-invalid-reason condition)
                     (profile-invalid-service condition)
                     (profile-invalid-participant condition))))
  (:documentation "MAKE-PROFILE refused its services. It is a defect of the
build, found when the profile value is made."))

(define-condition application-not-built (error)
  ((name :initarg :name :reader application-not-built-name))
  (:report (lambda (condition stream)
             (format stream "~(~A~) is not built yet." (application-not-built-name condition))))
  (:documentation "A stub was called. NAME is the symbol of its function."))

(define-condition activation-invalid (error)
  ((reason :initarg :reason :reader activation-invalid-reason
           :documentation "One of :UNKNOWN-SERVICE (a setting names a service
the profile does not compile in), :REQUIRED-DISABLED (a setting disables a
required service), :DEPENDENCY-DISABLED (an enabled service depends on a
disabled one).")
   (name :initarg :name :reader activation-invalid-name
         :documentation "The name of the service the reason is about; for
:DEPENDENCY-DISABLED the enabled service, not its dependency."))
  (:report (lambda (condition stream)
             (format stream "The activation is invalid: ~(~A~) at ~A."
                     (activation-invalid-reason condition)
                     (activation-invalid-name condition))))
  (:documentation "The settings do not give an activation plan (ADR 0002,
\"Activation rules\" 3 and 4, and ADR 0007, startup step 2)."))

(define-condition application-not-stopped (error)
  ((state :initarg :state :reader application-not-stopped-state))
  (:report (lambda (condition stream)
             (format stream "The application is ~(~A~), not stopped."
                     (application-not-stopped-state condition))))
  (:documentation "The final report or the exit status was asked of an
application that has not reached :STOPPED."))

(define-condition worker-report-invalid (error)
  ((reason :initarg :reason :reader worker-report-invalid-reason
           :documentation "One of :UNKNOWN-SERVICE (the application has no
constructed service of that name) and :UNKNOWN-EVENT (the event is neither
:WORKER-FAILURE nor :WORKER-TERMINAL).")
   (service :initarg :service :reader worker-report-invalid-service
            :documentation "The service name the report named.")
   (event :initarg :event :reader worker-report-invalid-event
          :documentation "The event the report named."))
  (:report (lambda (condition stream)
             (format stream "A worker report is invalid: ~(~A~) (service ~A, event ~S)."
                     (worker-report-invalid-reason condition)
                     (worker-report-invalid-service condition)
                     (worker-report-invalid-event condition))))
  (:documentation "REPORT-WORKER-EVENT! was given a service the application
has not constructed, or an event it does not know. It is a defect of the
service that reported."))

(define-condition capability-provider-invalid (konbini.lib.http:http-surface-error)
  ((reason :initarg :reason :reader capability-provider-invalid-reason
           :documentation "One of :NOT-PROVIDED (a mount for a capability that no
enabled service provides) and :MULTIPLE-PROVIDERS (two providers of one
capability).")
   (capability :initarg :capability :reader capability-provider-invalid-capability
               :documentation "The capability, a keyword."))
  (:report (lambda (condition stream)
             (format stream "The capability ~(~A~) is refused (~(~A~))."
                     (capability-provider-invalid-capability condition)
                     (capability-provider-invalid-reason condition))))
  (:documentation "Rule 9 of ADR 0003, \"Mount validation\": a capability is
enabled and is supplied by exactly one provider. It is the application's rule,
and a KONBINI.LIB.HTTP:HTTP-SURFACE-ERROR like the rules of the library. The
report names the capability and the reason, never a mount."))

(define-condition participant-not-running (error)
  ((service :initarg :service :reader participant-not-running-service
            :documentation "The name of the service.")
   (state :initarg :state :reader participant-not-running-state
          :documentation "Its lifecycle state, or NIL when it was not constructed."))
  (:report (lambda (condition stream)
             (format stream "The participant ~A was called while it is ~:[not constructed~;~
~:*~(~A~), not running~]."
                     (participant-not-running-service condition)
                     (participant-not-running-state condition))))
  (:documentation "CALL-WITH-DELETION-OPENING was called for an enabled participant whose
service is not :RUNNING. It is a defect of the caller, not a retryable failure (ADR 0007,
\"Drain and leased work\")."))

(define-condition admission-not-held (error)
  ()
  (:report "A request was released that the admission gate does not count.")
  (:documentation "RELEASE-REQUEST! was called on a gate that counts no
request. It is a defect of the caller."))

(define-condition profile-documents-invalid (error)
  ((reason :initarg :reason :reader profile-documents-invalid-reason
           :documentation "One of :BASE-UNREADABLE (the base is no JSON
object), :BASE-INVALID (CHECK-BASE refuses it), :FRAGMENT-UNREADABLE (a
capability's fragment function signals, or answers no JSON object),
:FRAGMENT-INVALID (CHECK-FRAGMENT refuses it) and :CAPABILITY-MISMATCH (the
fragment declares another capability than the one it was given for).")
   (service :initarg :service :initform nil :reader profile-documents-invalid-service
            :documentation "The name of the service at fault, or NIL for the base.")
   (capability :initarg :capability :initform nil
               :reader profile-documents-invalid-capability
               :documentation "The name of the capability at fault, or NIL for
the base.")
   (detail :initarg :detail :reader profile-documents-invalid-detail
           :documentation "One line: a fault and its JSON Pointer, or the
capability the fragment declares. It holds no value of a document."))
  (:report (lambda (condition stream)
             (format stream "The OpenAPI documents are invalid: ~(~A~)~@[ at capability ~A~]: ~A"
                     (profile-documents-invalid-reason condition)
                     (profile-documents-invalid-capability condition)
                     (profile-documents-invalid-detail condition))))
  (:documentation "A base document or a fragment of a profile is refused
(ADR 0008). The build and the start both signal it."))

(define-condition multiple-authenticators (error)
  ((services :initarg :services :reader multiple-authenticators-services
             :documentation "The names of the services, in the plan's order."))
  (:report (lambda (condition stream)
             (format stream "More than one enabled service authenticates: ~{~A~^, ~}."
                     (multiple-authenticators-services condition))))
  (:documentation "Two enabled services or more each say that they authenticate
for the application (:AUTHENTICATOR of MAKE-SERVICE-SPEC). ADR 0004 has one."))

(define-condition service-spec-invalid (error)
  ((reason :initarg :reason :reader service-spec-invalid-reason
           :documentation "One of :OPTIONAL-AUTHENTICATOR (the service authenticates
and is not required), :COMMANDS-WITHOUT-DATABASE (the service has operator
commands and no database, or no migration registry), :PARTICIPANT-WITHOUT-PURGE,
:PARTICIPANT-WITHOUT-RECEIPTS and :PARTICIPANT-WITHOUT-SUBJECTS (the service has a
deletion participant identifier and not that operation) and
:PARTICIPANT-WITHOUT-DATABASE (it has one and no database, or no migration
registry), :OPTIONAL-RECONCILIATION (the service has the reconciliation port and is not
required), :RECONCILIATION-WITHOUT-DATABASE (it has the port and no database, or no
migration registry) and :AFTER-RECONCILIATION-WITHOUT-PORT (it is to be called after a
reconciliation that the service has not).")
   (service :initarg :service :reader service-spec-invalid-service
            :documentation "The id of the service."))
  (:report (lambda (condition stream)
             (format stream "The service specification is invalid: ~(~A~) at ~(~A~)."
                     (service-spec-invalid-reason condition)
                     (service-spec-invalid-service condition))))
  (:documentation "MAKE-SERVICE-SPEC refused values that are each of the right type and
do not go together. It is a defect of the build, found when the profile is made."))

(define-condition private-value-misplaced (error)
  ((service :initarg :service :reader private-value-misplaced-service
            :documentation "The name of the service of the operation.")
   (operation :initarg :operation :reader private-value-misplaced-operation
              :documentation "The operation's identifier."))
  (:report (lambda (condition stream)
             (format stream "operation ~A: its stages ask for the private value of the ~
                             authenticator, and the service ~A does not authenticate"
                     (private-value-misplaced-operation condition)
                     (private-value-misplaced-service condition))))
  (:documentation "The stages of an operation have :PRIVATE-VALUE? and its service is not
the one that authenticates, which alone may have that value (MD-LIF-85)."))

(define-condition event-code-reserved (error)
  ((service :initarg :service :reader event-code-reserved-service)
   (code :initarg :code :reader event-code-reserved-code))
  (:report (lambda (condition stream)
             (format stream "The service ~A may not log the application's own event ~A."
                     (event-code-reserved-service condition)
                     (event-code-reserved-code condition))))
  (:documentation "A service gave its log function an event whose code is one of
the application's own. It is a defect of the service; nothing was logged."))

(define-condition authentication-failed (error)
  ((service :initarg :service :reader authentication-failed-service
            :documentation "The name of the service that authenticates.")
   (reason :initarg :reason :reader authentication-failed-reason
           :documentation "One of :NOT-RUNNING (the service has not started or
no longer runs), :UNAVAILABLE (its database cannot be asked now) and :FAILED (any
other error, or an answer outside the protocol).")
   (cause :initarg :cause :initform nil :reader authentication-failed-cause
          :documentation "The condition its authenticator signalled, or NIL."))
  (:report (lambda (condition stream)
             (format stream "The service ~A could not authenticate a request (~(~A~))."
                     (authentication-failed-service condition)
                     (authentication-failed-reason condition))))
  (:documentation "The authenticator of a service gave no answer to a request.
Internal: %ANSWER-ADMITTED! turns it into a response and an event that names the
service that failed, not the one that owns the route."))
