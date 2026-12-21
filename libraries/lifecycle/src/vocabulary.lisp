(in-package #:konbini.lib.lifecycle)

;;; The names of ADR 0007's states and events. A state is the record's own
;;; keyword. An event is a keyword for one column of the record's state and
;;; event matrix, in the matrix's column order.

(alexandria:define-constant +lifecycle-states+
    '(:new :constructed :preflighting :starting :running :draining :stopping
      :failed :stopped)
  :test #'equal
  :documentation "The states of an application and of a service, in the order
of the record's state table.")

(deftype lifecycle-state ()
  `(member ,@+lifecycle-states+))

(alexandria:define-constant +application-events+
    '(:serve-starts                 ; "serve starts"
      :construction-completes       ; "Construction completes"
      :preflight-completes          ; "Preflight completes"
      :startup-completes            ; "Startup completes"
      :failure                      ; "Failure"
      :startup-deadline-passes      ; "Startup deadline passes"
      :cleanup-begins               ; "Cleanup begins"
      :signal-or-stop               ; "Signal or stop"
      :requests-drained             ; "Admitted requests finish, or the
                                    ;  request-drain budget passes"
      :resources-released           ; "Every resource is released"
      :shutdown-deadline-passes     ; "Shutdown deadline passes"
      :worker-terminal-condition)   ; "Worker terminal condition"
  :test #'equal
  :documentation "The events of the application table, one for each column of
its matrix.")

(deftype application-event ()
  `(member ,@+application-events+))

(alexandria:define-constant +service-events+
    '(:make-service                 ; "make-service"
      :preflight-service            ; "preflight-service"
      :preflight-passes             ; "Preflight passes"
      :start-service                ; "start-service"
      :start-completes              ; "Start completes"
      :step-error                   ; "Failure: step error"
      :release-error                ; "Failure: release error"
      :worker-failure               ; "Failure: worker"
      :initial-report-failure       ; "Failure: initial report"
      :readiness-check-failure      ; "Failure: readiness check"
      :deadline-or-shutdown-request ; "Deadline passes, or the shutdown
                                    ;  request is observed"
      :drain-service                ; "drain-service"
      :stop-service                 ; "stop-service"
      :resources-released           ; "Every owned resource is released"
      :stop-deadline-passes)        ; "Stop deadline passes"
  :test #'equal
  :documentation "The events of the service table, one for each column of its
matrix. The record's Failure event is split by its kind, as the matrix splits
it.")

(deftype service-event ()
  `(member ,@+service-events+))

(alexandria:define-constant +release-contexts+
    '(:bootstrap-close :failure-release :abort-release)
  :test #'equal
  :documentation "Where a release error arose before the service reached
:RUNNING. :BOOTSTRAP-CLOSE is the closing of the preflight's bootstrap
resource. :FAILURE-RELEASE is the release that SVC-06 makes.
:ABORT-RELEASE is the release that SVC-07 makes.")

(deftype release-context ()
  `(member ,@+release-contexts+))

(define-condition invalid-lifecycle-transition (error)
  ((machine :initarg :machine :reader invalid-lifecycle-transition-machine
            :documentation ":APPLICATION or :SERVICE.")
   (state :initarg :state :reader invalid-lifecycle-transition-state)
   (event :initarg :event :reader invalid-lifecycle-transition-event))
  (:documentation "An event arrived in a state that the machine's table does
not list for it, or lists only under a guard that the inputs did not meet.
It is a programming error; the state does not change.")
  (:report (lambda (condition stream)
             (format stream "The ~(~A~) lifecycle table has no row for ~S in ~
                             state ~S with the guard inputs given."
                     (invalid-lifecycle-transition-machine condition)
                     (invalid-lifecycle-transition-event condition)
                     (invalid-lifecycle-transition-state condition)))))
