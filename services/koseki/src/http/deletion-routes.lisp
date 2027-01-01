(in-package #:konbini.service.koseki.http)

;;;; The deletions of the administration (ADR 0014, "Administration API"; KAC-07, KAC-10, DEL-06).
;;;; Handler factories, as in account-routes.lisp. The manifest has refused a token the first of them,
;;;; with 403, before anything here.

(defun request-deletion-stages (service context)
  "POST /subjects/{subject_id}/deletion, for a session, with no body and with an Idempotency-Key. :VALIDATE
refuses a PATH-IDENTIFIER-ISSUE of \"subject_id\" with validation_error. The gate is KOSEKI-GATE of
\"accounts.requestDeletion\".

The handler calls REQUEST-DELETION! with a new operation identifier, the participants of the running build
\(SERVICE-DELETION-PARTICIPANTS) and the administrator as actor, inside CALL-WITH-KEYED-TRANSACTION at one
reading of SERVICE-NOW:

- :ACCEPTED and :EXISTING-OPERATION alike: 202 with DELETION-ACCEPTED-BODY and Location, the path of
  \"/deletion-operations/ID\" that the application's URL builder gives. What is stored for the key is
  STORED-ANSWER of it, about the subject, which the record's path names; about nobody when the subject has
  no account row, which is a deleted one. An administrator who deletes their own account has ended their
  session: that 202 has Set-Cookie CLEARED-SESSION-COOKIE besides, and the stored answer has none;
- :NOT-FOUND: not_found;
- :LAST-ADMIN: last_admin;
- what the second look found: RECORD-ANSWER.

A retry with the key gets the first 202 whatever the operation has become; after the finalization, which
removes the record, it runs as KAC-10 and gets the same 202."
  (declare (ignore context))
  (make-operation-stages
   :validate (%path-identifier-validator "subject_id")
   :idempotency-gate (koseki-gate service "accounts.requestDeletion")
   :handler (lambda (context request subject keyed)
              (declare (ignore context request subject keyed))
              (%not-built 'request-deletion-stages))))

(defun list-deletion-operations-stages (service context)
  "GET /deletion-operations, for a session or a token of an administrator. :VALIDATE reads the filter with
%READ-FILTER and then READ-LIST-PAGE with its issue, in the LIST-PAGE-SCOPE of the administrator,
\"accounts.listDeletionOperations\" and the filter that was given: a cursor of another filter is
invalid_cursor.

- state: a text of +DELETION-STATE-TEXTS+; else the query issue unknown_state. Given twice:
  repeated_parameter.

The handler asks LIST-DELETION-OPERATIONS for one more than the limit and answers LIST-PAGE-ANSWER of
DELETION-OPERATION-BODY."
  (declare (ignore service context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore context request input))
              (%not-built 'list-deletion-operations-stages))))

(defun deletion-operation-stages (service context)
  "GET /deletion-operations/{operation_id}, for a session or a token of an administrator. :VALIDATE refuses a
PATH-IDENTIFIER-ISSUE of \"operation_id\" with validation_error. 200 with DELETION-OPERATION-BODY of
FIND-DELETION-OPERATION and no ETag, or not_found. A completed one is read as any other."
  (declare (ignore service context))
  (make-operation-stages
   :validate (%path-identifier-validator "operation_id")
   :handler (lambda (context request operation)
              (declare (ignore context request operation))
              (%not-built 'deletion-operation-stages))))

(defun resume-deletion-stages (service context)
  "POST /deletion-operations/{operation_id}/resumption, for a session or a token of an administrator, with
no body and with an Idempotency-Key. :VALIDATE refuses a PATH-IDENTIFIER-ISSUE of \"operation_id\" with
validation_error. The gate is KOSEKI-GATE of \"accounts.resumeDeletion\".

The handler calls RESUME-DELETION! with the administrator as actor, inside CALL-WITH-KEYED-TRANSACTION at one
reading of SERVICE-NOW:

- :RESUMED: 202 with DELETION-ACCEPTED-BODY and the Location of the operation. What is stored for the key is
  STORED-ANSWER of it, about the account of the operation, which is there: a blocked one is not completed;
- :NOT-FOUND: not_found;
- :NOT-BLOCKED: conflict;
- what the second look found: RECORD-ANSWER. A retry gets the first 202 whatever became of the operation
  (ADR 0014 AC 41)."
  (declare (ignore context))
  (make-operation-stages
   :validate (%path-identifier-validator "operation_id")
   :idempotency-gate (koseki-gate service "accounts.resumeDeletion")
   :handler (lambda (context request operation keyed)
              (declare (ignore context request operation keyed))
              (%not-built 'resume-deletion-stages))))
