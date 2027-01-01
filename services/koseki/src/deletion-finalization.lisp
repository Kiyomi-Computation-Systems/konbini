(in-package #:konbini.service.koseki)

;;;; The end of a deletion (KAC-08, DEL-08, PWD-06, PST-05, SES-09, TOK-09, IDM-02; ADR 0012,
;;;; "Finalization"). Shell.

(defun finalize-deletion! (connection policy &key operation build token event-id now)
  "Remove the account of OPERATION, in the caller's write transaction. One of

- :STALE-LEASE: TOKEN is not that of the lease, or the lease has expired. Nothing is written;
- :NOT-PERMITTED: FINALIZATION-PERMITTED? does not hold of the participants read here and BUILD. Nothing
  is written;
- :COMPLETED. The foreign keys are enforced and nothing cascades, so the order is fixed, S the subject:

  1. for each row of idempotency_record_subjects about S, DELETE-RECORD! of the record it names, which may
     be another's, then those rows;
  2. DELETE-SUBJECT-RECORDS! of S, then the rows of idempotency_record_subjects whose caller is S;
  3. api_token_permissions of S's tokens, api_tokens, password_setup_tokens, sessions,
     password_credentials and account_permissions;
  4. accounts: from here on the login name is free;
  5. the tombstone (S, OPERATION, NOW); the operation is completed at NOW, its lease and its reason gone and
     its process recoveries 0; and one event :DELETION-FINALIZED with EVENT-ID: S as subject, OPERATION as
     resource, no actor and no request.

audit_events stays: it holds identifiers only, and its own retention removes it. A later migration that
adds a table which names a subject adds it here: a test reads the schema and fails until it does.

A DATABASE-ERROR passes through with nothing written: the caller charges it. No statement goes to another
service's database."
  (declare (ignore connection policy operation build token event-id now))
  (%not-built 'finalize-deletion!))
