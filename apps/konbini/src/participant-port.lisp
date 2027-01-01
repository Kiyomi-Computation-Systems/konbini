;;;; The participant port that a service's worker calls (ADR 0001; ADR 0002, "Deletion
;;;; participants"; ADR 0012, "Participants"): the application alone knows which service is behind an
;;;; identifier. Shell code.

(in-package #:konbini.app)

(defun participant-identifiers (profile)
  "The identifiers of PROFILE-PARTICIPANTS of PROFILE, enabled or not, as a fresh list, ascending:
:DELETION-PARTICIPANTS of a constructor. It does not change while the process lives."
  (check-type profile profile)
  (sort (mapcar #'service-spec-deletion-participant (profile-participants profile)) #'string<))

(defun %purge-answer (opened &optional answer detail)
  "The values of the port for those of an opening that called the purge of a participant, or could not.
An answer that is no purge's is an ERROR, and so a fault of the participant."
  (ecase opened
    (:opened (ecase answer
               ((:purged :already-purged) (values answer detail))))
    (:absent :acknowledged-no-data)
    (:unavailable (values :unavailable answer))))

(defun %purge-participant! (application spec subject operation)
  "Purge SUBJECT for OPERATION from the database of the participant of SPEC: what MAKE-PARTICIPANT-PORT
says, but for a participant that the profile has not. The purge's values are read after its transaction
has returned, so after its commit."
  (handler-case
      (multiple-value-call #'%purge-answer
        (call-with-deletion-opening application spec
                                    (lambda (connection)
                                      (funcall (service-spec-deletion-purge spec) connection
                                               :subject subject :operation operation))))
    (participant-not-running () :not-running)
    (konbini.lib.sqlite:database-error (condition)
      (values :unavailable (first (%database-reason condition))))
    (error (condition)
      (%emit! application :error "deletion_participant_failed"
              "participant" (service-spec-deletion-participant spec)
              "operation_id" operation
              "condition" (symbol-name (type-of condition)))
      (values :unavailable "participant_error"))))

(defun make-participant-port (application)
  "The function that APPLICATION gives each constructor as :PURGE-PARTICIPANT. It is called as

  (funcall port PARTICIPANT :subject SUBJECT :operation OPERATION)

from a worker's thread, in no transaction, and purges SUBJECT from the database of the participant for
the deletion operation OPERATION, through CALL-WITH-DELETION-OPENING and the :DELETION-PURGE of its
specification. It signals no ERROR. Its values are one of

  :PURGED RECEIPT          the purge has committed; RECEIPT is (SUBJECT . OPERATION)
  :ALREADY-PURGED RECEIPT  a receipt was there; its operation may be an earlier one
  :ACKNOWLEDGED-NO-DATA    there is no database file, and none was made
  :UNAVAILABLE REASON      the database cannot be used, or the purge failed and nothing is written.
                           REASON is a word that KONBINI.LIB.LOGGING:EVENT-CODE? takes: that of the
                           opening, or for a DATABASE-ERROR of the purge the first of %DATABASE-REASON
  :NOT-IN-BUILD            the profile has no such participant
  :NOT-RUNNING             the participant is enabled and its service is not :RUNNING: nothing was called

Any other ERROR of the purge is :UNAVAILABLE \"participant_error\", and one event of the application,
\"deletion_participant_failed\" at :ERROR, with the fields participant, operation_id and condition, which is
the type of the condition and never its report. It holds no subject."
  (check-type application application-runtime)
  (lambda (participant &key subject operation)
    (let ((spec (find participant (profile-participants (application-runtime-profile application))
                      :key #'service-spec-deletion-participant :test #'string=)))
      (if spec
          (%purge-participant! application spec subject operation)
          :not-in-build))))

(defun closed-participant-port (participant &key subject operation)
  "The :PURGE-PARTICIPANT of a service that is constructed for an operator command, which has no worker:
it calls nobody and answers :NOT-RUNNING."
  (declare (ignore participant subject operation))
  :not-running)
