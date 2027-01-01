(in-package #:konbini.service.koseki)

;;;; Asking for a deletion and resuming one (KAC-07, KAC-09, KAC-10, KAC-11, DEL-01, DEL-06; ADR 0012,
;;;; "Admission"; ADR 0014). Shell. A store function takes a connection in its caller's write
;;;; transaction: any other is a TYPE-ERROR. It reads no clock and makes no identifier.

(defun admit-deletion! (connection &key account operation trigger participants kind actor event-id
                                     request-id now)
  "The effects that KAC-07, KAC-09 and KAC-11 share, with no guard: the caller has judged. ACCOUNT is the
ACCOUNT, active or disabled, OPERATION a new UUIDv7, TRIGGER a key of +DELETION-TRIGGER-TEXTS+,
PARTICIPANTS the running build's identifiers, KIND the kind of the event.

- The account becomes deletion-pending at its next revision, updated at NOW.
- Its permission rows are deleted (the owner's answer 10A).
- REVOKE-SESSIONS!, REVOKE-API-TOKENS! and REVOKE-SETUP-TOKENS! of the subject.
- One row of deletion_operations: OPERATION, pending, due at NOW, created at NOW, every count 0.
- One row of deletion_participants for each of PARTICIPANTS, unacknowledged, without a failure.
- One event KIND at NOW: the account as subject, OPERATION as resource, ACTOR or NIL, REQUEST-ID or NIL.

The login name and the row of the password stay until the finalization. All or nothing: a DATABASE-ERROR
passes through and the caller's transaction ends without a trace. No value."
  (declare (ignore connection account operation trigger participants kind actor event-id request-id
                   now))
  (%not-built 'admit-deletion!))

(defun request-deletion! (connection &key subject participants actor operation event-id request-id now)
  "KAC-07 and KAC-10: the administrator ACTOR asks for the deletion of the account SUBJECT. Two values,
the outcome of JUDGE-DELETION-REQUEST on what is read here and an identifier:

- :ACCEPTED and OPERATION, a new UUIDv7 of the caller's: ADMIT-DELETION! with the trigger :ADMINISTRATOR
  and the event :DELETION-REQUESTED;
- :EXISTING-OPERATION and the stored identifier. Nothing is written, no event either;
- :NOT-FOUND or :LAST-ADMIN and NIL. Nothing is written.

The last administrator is judged with %COUNTED-ADMINISTRATOR? and OTHER-COUNTED-ADMINISTRATORS in this
transaction."
  (declare (ignore connection subject participants actor operation event-id request-id now))
  (%not-built 'request-deletion!))

(defun delete-own-account! (service ticket &key subject session-id current request-id)
  "KAC-09: delete the account SUBJECT, as its session SESSION-ID asks with CURRENT, a PASSWORD. TICKET is
the admission's unit of the authentication budget, settled here on every way out. As CHANGE-PASSWORD!,
inside WITH-ATTEMPT:

1. FIND-PASSWORD-CANDIDATE on a pooled connection, given back at once. No account, no password or not
   active: settle :FAILED, :UNAUTHORIZED, and nothing is hashed.
2. In one hash slot one VERIFY-PASSWORD, in no transaction. No match: settle :FAILED, :REJECTED.
3. One write transaction, at one reading of SERVICE-NOW: FIND-LIVE-SESSION and the account active, else
   settle :FAILED, :UNAUTHORIZED; CANDIDATE-CURRENT?, else :FAILED, :REJECTED; the last administrator:
   settle :REFUNDED, :LAST-ADMIN (the owner's answer 13A); else ADMIT-DELETION! with the trigger :OWNER,
   the participants of the running build and the event :DELETION-REQUESTED, whose actor is SUBJECT.
4. After the commit settle :REFUNDED: (values :ACCEPTED OPERATION-ID).

The first value is :ACCEPTED, :UNAUTHORIZED, :REJECTED or :LAST-ADMIN. :UNAUTHORIZED and :REJECTED log
\"deletion_request_failed\" at :WARN with request_id alone. CURRENT is wiped however this ends, also when
an argument is of another type. HASH-CAPACITY-UNAVAILABLE and a DATABASE-ERROR pass through, the ticket
refunded. No condition holds CURRENT."
  (declare (ignore service ticket subject session-id request-id))
  ;; the caller has wiped nothing yet: this stub keeps that part of the contract
  (when (typep current 'password)
    (wipe-password! current))
  (%not-built 'delete-own-account!))

(defun resume-deletion! (connection &key operation actor event-id request-id now)
  "DEL-06: ACTOR, an administrator, resumes the deletion operation OPERATION, a UUIDv7. Two values:

- :NOT-FOUND and NIL;
- :NOT-BLOCKED and OPERATION: it is in any other state, and nothing is written, no event either;
- :RESUMED and OPERATION: it is pending, due at NOW, without a reason, and the failure count of every
  participant and of the finalization is 0. The attempts, the acknowledgements, every not_in_build and
  the process recoveries stay. One event :DELETION-RESUMED: the account's subject, OPERATION as resource
  and ACTOR (the owner's answer 17A)."
  (declare (ignore connection operation actor event-id request-id now))
  (%not-built 'resume-deletion!))
