;;;; The conditions of the composition shell.

(in-package #:konbini.app)

(define-condition profile-invalid (error)
  ((reason :initarg :reason :reader profile-invalid-reason
           :documentation "One of :DUPLICATE-SERVICE, :UNKNOWN-DEPENDENCY,
:SELF-DEPENDENCY, :DEPENDENCY-CYCLE, :REQUIRED-NOT-DEFAULT-ENABLED,
:REQUIRED-DEPENDS-ON-OPTIONAL, :DUPLICATE-CAPABILITY.")
   (service :initarg :service :initform nil :reader profile-invalid-service
            :documentation "The id of the first service in profile order that
the reason is about."))
  (:report (lambda (condition stream)
             (format stream "The profile is invalid: ~(~A~) at ~(~A~)."
                     (profile-invalid-reason condition)
                     (profile-invalid-service condition))))
  (:documentation "MAKE-PROFILE refused its services. It is a defect of the
build, found when the profile value is made."))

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
