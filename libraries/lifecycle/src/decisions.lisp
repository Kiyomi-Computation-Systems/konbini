(in-package #:konbini.lib.lifecycle)

;;; The pure decisions over the tables.

(define-condition unknown-lifecycle-row (error)
  ((id :initarg :id :reader unknown-lifecycle-row-id))
  (:documentation "EXIT-STATUS was given an ID that is not an application row.
It is a caller error.")
  (:report (lambda (condition stream)
             (format stream "~S is not an application lifecycle row ID."
                     (unknown-lifecycle-row-id condition)))))

(define-condition ambiguous-lifecycle-table (error)
  ((rows :initarg :rows :reader ambiguous-lifecycle-table-rows))
  (:documentation "Two rows of a table fit one state, event and set of guard
inputs. It is a defect of the table, never of the caller.")
  (:report (lambda (condition stream)
             (format stream "More than one lifecycle row applies: ~{~A~^, ~}."
                     (ambiguous-lifecycle-table-rows condition)))))

(defun %guards-met? (requires inputs)
  "True when every guard in the row's REQUIRES plist holds for the plist
INPUTS."
  (nlet walk ((rest requires))
    (if (endp rest)
        t
        (let ((key (first rest))
              (wanted (second rest)))
          (and (ecase key
                 (:preflight-passed? (if wanted
                                         (getf inputs key)
                                         t))
                 (:release-context (member (getf inputs key) wanted)))
               (walk (cddr rest)))))))

(defun %matching-rows (rows state event inputs)
  "The entries of ROWS whose event, sources and guards fit STATE, EVENT and
the plist INPUTS."
  (remove-if-not
   (lambda (row)
     (ematch row
       ((list* _ row-event sources _ plist)
        (and (member event (ensure-list row-event))
             (member state sources)
             (%guards-met? (getf plist :requires) inputs)))))
   rows))

(defun %lookup (machine rows state event inputs)
  "The one matching row of ROWS as (values target id). Signal
INVALID-LIFECYCLE-TRANSITION when none matches. Two matches is a defect in
the table: signal AMBIGUOUS-LIFECYCLE-TABLE rather than choose."
  (let ((matches (%matching-rows rows state event inputs)))
    (ematch matches
      ((list)
       (error 'invalid-lifecycle-transition
              :machine machine :state state :event event))
      ((list (list* id _ _ target _))
       (values (if (eq target :unchanged) state target) id))
      ((list* _ _ _)
       (error 'ambiguous-lifecycle-table :rows (mapcar #'first matches))))))

(defun %ambiguous-pairs ()
  "Every (machine state event guards) for which more than one table row
matches. GUARDS is the plist of inputs tried. An empty result means the
tables are unambiguous."
  (let ((guard-sets
          (alexandria:mappend (lambda (passed?)
                     (mapcar (lambda (context)
                               (list :preflight-passed? passed?
                                     :release-context context))
                             (cons nil +release-contexts+)))
                   '(nil t))))
    (alexandria:mappend
     (lambda (spec)
       (destructuring-bind (machine rows events guards) spec
         (alexandria:mappend
          (lambda (state)
            (alexandria:mappend
             (lambda (event)
               (alexandria:mappend
                (lambda (inputs)
                  (when (rest (%matching-rows rows state event inputs))
                    (list (list machine state event inputs))))
                guards))
             events))
          +lifecycle-states+)))
     (list (list :application +application-rows+ +application-events+
                 (list nil))
           (list :service +service-rows+ +service-events+ guard-sets)))))

(defun application-transition (state event)
  "The application table's answer for EVENT in STATE: the target state and
the ID of the row that applies, a string such as \"APP-09\". The target is
STATE itself where the row leaves the state unchanged. Signal
INVALID-LIFECYCLE-TRANSITION when the table lists no row for the pair."
  (check-type state lifecycle-state)
  (check-type event application-event)
  (%lookup :application +application-rows+ state event nil))

(defun service-transition (state event &key preflight-passed? release-context)
  "The service table's answer for EVENT in STATE: the target state and the ID
of the row that applies, a string such as \"SVC-11\". The target is STATE
itself where the row leaves the state unchanged. Signal
INVALID-LIFECYCLE-TRANSITION when the table lists no row for the pair.

PREFLIGHT-PASSED? says whether \"preflight passed\" is recorded (SVC-03). It
decides :START-SERVICE in :PREFLIGHTING and is ignored elsewhere.

RELEASE-CONTEXT says where a :RELEASE-ERROR arose in :PREFLIGHTING or
:STARTING, and is required there: :BOOTSTRAP-CLOSE (in :PREFLIGHTING only) and
:FAILURE-RELEASE belong to SVC-06, :ABORT-RELEASE to SVC-07. It is ignored for
every other pair."
  (check-type state lifecycle-state)
  (check-type event service-event)
  (check-type release-context (or null release-context))
  (%lookup :service +service-rows+ state event
           (list :preflight-passed? preflight-passed?
                 :release-context release-context)))

(defun exit-status (applied-rows &key release-error-during-abort?)
  "The exit status of `serve`, 0 or 1, for a run in which the application rows
APPLIED-ROWS (a list of IDs such as \"APP-08\") were applied.
RELEASE-ERROR-DURING-ABORT? says that a release reported an error while a
start was being aborted (SVC-07), which is a failure although the abort is
not.

APPLIED-ROWS is the history of a finished run. The answer for a history that
never reached :STOPPED says nothing: the record's zero needs a complete final
report. Signal UNKNOWN-LIFECYCLE-ROW for an ID that is no application row."
  (check-type applied-rows list)
  (let ((failure?
          (some #'identity
                (mapcar
                 (lambda (id)
                  (check-type id string)
                  (let ((row (find id +application-rows+
                                   :key #'first :test #'string=)))
                    (ematch row
                      (nil (error 'unknown-lifecycle-row :id id))
                      ((list* _ _ _ _ plist) (getf plist :failure?)))))
                 applied-rows))))
    (if (or failure? release-error-during-abort?) 1 0)))
