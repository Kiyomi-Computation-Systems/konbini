(in-package #:konbini.service.koseki)

;;;; Koseki's reconciliation port (WP38; ADR 0012, "Tombstone authority and reconciliation"; KAC-11,
;;;; KAC-12, REC-01 to REC-05): five operations that the application calls while no participant runs, at
;;;; a start and in an operator command that writes subject data. Shell.
;;;;
;;;; Each is called as the function of an operator command is, (f SERVICE CONNECTION ...). SERVICE is
;;;; constructed, and started or not: only its clock, its random source and its participants are used, never
;;;; its pool. CONNECTION is the application's own, on Koseki's database, with no transaction open. An
;;;; argument of another type is a TYPE-ERROR that does not hold it. A DATABASE-ERROR passes through with
;;;; nothing written: the application calls it a failed pass. No function logs: the audit event of a change is
;;;; in its transaction, and what the pass found is the application's to say. None names a participant.

(defun %require-port-call (service connection)
  "Refuse a SERVICE or a CONNECTION of another type."
  (%require-unprinted service 'koseki)
  (%require-unprinted connection 'connection)
  (values))

(defun list-tombstones (service connection)
  "Operation 1: every tombstone as (SUBJECT . OPERATION), ascending by subject. One statement; it reads
only."
  (%require-port-call service connection)
  (%not-built 'list-tombstones))

(defun list-pending-deletions (service connection)
  "Operation 2: every deletion that is not completed, pending, leased, retry or blocked, as
\(SUBJECT OPERATION PARTICIPANT...), ascending by subject. The PARTICIPANTs are those whose acknowledgement
is recorded, ascending; a not_in_build is none. One statement; it reads only."
  (%require-port-call service connection)
  (let ((rows (query-rows connection
                          "SELECT o.subject, o.id, p.participant FROM deletion_operations o LEFT JOIN deletion_participants p ON p.operation = o.id AND p.status = 'acknowledged' WHERE o.state <> 'completed' ORDER BY o.subject, p.participant")))
    ;; RUNS makes one empty run of no rows
    (and rows
         (mapcar (lambda (run)
                   (destructuring-bind (subject operation participant) (first run)
                     (declare (ignore participant))
                     (list* subject operation (remove nil (mapcar #'third run)))))
                 (serapeum:runs rows :key #'first :test #'equal)))))

(defun readmit-account-deletion! (service connection &key subject)
  "Operation 3, KAC-11: a receipt proves that SUBJECT, a UUIDv7, was deleted, and Koseki, restored from an
older backup, does not know it. In one write transaction of its own, at one reading of SERVICE-NOW, one of

- :READMITTED: the account was active or disabled. ADMIT-DELETION! with a new operation, the trigger
  :RECONCILIATION, SERVICE-DELETION-PARTICIPANTS, each unacknowledged, and the event :DELETION-READMITTED
  without an actor and without a request. The last administrator is NOT guarded: \"the deletion already
  happened\" (ADR 0012). The times are the clock's as it is (MD-LIF-128);
- :ALREADY-DELETING: it is deletion-pending. Nothing is written, no event either;
- :NO-ACCOUNT: there is no account. Nothing is written: RECORD-TOMBSTONE! is what follows."
  (%require-port-call service connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%not-built 'readmit-account-deletion!))

(defun record-tombstone! (service connection &key subject operation)
  "Operation 4, KAC-12: Koseki has no account for SUBJECT, a UUIDv7, and is to hold it as deleted. OPERATION
is that of the receipt, a UUIDv7, or NIL for a new one of SERVICE (purge-unknown-subjects). An OPERATION that
is neither is refused before anything is written. In one write transaction of its own, at one reading of
SERVICE-NOW, two values, one of these and the identifier of the operation that the tombstone names, or NIL:

- :RECORDED: the operation, completed, with the trigger :RECONCILIATION, created and completed now, every
  count 0 and no participant; the tombstone, deleted now; and one event :TOMBSTONE-RECORDED, SUBJECT as
  subject, the operation as resource, without an actor and without a request;
- :ALREADY-RECORDED and the stored operation, whatever OPERATION is. Nothing is written, no event either;
- :HAS-ACCOUNT and NIL: there is an account, in any state. Nothing is written.

An OPERATION that another subject's deletion has is a DATABASE-ERROR of the table, and nothing is written."
  (%require-port-call service connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-unprinted operation '(or null (satisfies uuidv7?)))
  (%not-built 'record-tombstone!))

(defun unknown-subjects (service connection subjects)
  "Operation 5: those of SUBJECTS, a list of UUIDv7s of any length, for which there is no account in any
state and no tombstone, each once, ascending. It alone decides \"unknown\" (ADR 0012). One read transaction,
so one snapshot; it writes nothing. It makes no statement whose text grows with SUBJECTS."
  (%require-port-call service connection)
  (%require-unprinted subjects 'list)
  (dolist (subject subjects)
    (%require-unprinted subject '(satisfies uuidv7?)))
  (%not-built 'unknown-subjects))
