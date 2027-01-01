;;;; The participant port that a service's worker calls (ADR 0001; ADR 0002, "Deletion
;;;; participants"; ADR 0012, "Participants"): the application alone knows which service is behind an
;;;; identifier. Shell code.

(in-package #:konbini.app)

(defun participant-identifiers (profile)
  "The identifiers of PROFILE-PARTICIPANTS of PROFILE, enabled or not, as a fresh list, ascending:
:DELETION-PARTICIPANTS of a constructor. It does not change while the process lives."
  (check-type profile profile)
  (sort (mapcar #'service-spec-deletion-participant (profile-participants profile)) #'string<))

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
\"deletion_participant_failed\" at :ERROR, with the fields participant, operation and condition, which is
the type of the condition and never its report. It holds no subject.

UNTIL WP35 BUILDS IT the function answers :NOT-RUNNING: nothing is called."
  (check-type application application-runtime)
  (lambda (participant &key subject operation)
    (declare (ignore participant subject operation))
    :not-running))

(defun closed-participant-port (participant &key subject operation)
  "The :PURGE-PARTICIPANT of a service that is constructed for an operator command, which has no worker:
it calls nobody and answers :NOT-RUNNING."
  (declare (ignore participant subject operation))
  :not-running)
