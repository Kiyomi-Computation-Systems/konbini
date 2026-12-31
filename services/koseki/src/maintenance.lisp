(in-package #:konbini.service.koseki)

;;;; The batches of a maintenance run (ADR 0014, "Maintenance work"; AUD-02, SES-07, SES-10, TOK-07,
;;;; TOK-10, PST-05, IDM-01). Shell; as accounts.lisp, it takes a connection that its caller opened,
;;;; reads no clock and makes no identifier.

(defun %changed! (connection statement &rest parameters)
  "Run STATEMENT, a DELETE or an UPDATE, with PARAMETERS; how many rows it changed."
  (apply #'execute! connection statement parameters)
  (values (query-value connection "SELECT changes()")))

(defun %remove-api-tokens! (connection cut-off limit)
  "TOK-07: the grants of the tokens first, since each names its token. Both statements select the same
tokens, in the order of their identifiers: nothing else writes between them."
  (flet ((remove! (statement)
           (%changed! connection
                      (concatenate 'string statement
                                   " IN (SELECT id FROM api_tokens WHERE revoked_at_ms < ? OR expires_at_ms < ? ORDER BY id LIMIT ?)")
                      cut-off cut-off limit)))
    (remove! "DELETE FROM api_token_permissions WHERE token")
    (remove! "DELETE FROM api_tokens WHERE id")))

(defun %remove-idempotency-records! (connection now limit)
  "IDM-01, and the rows of this service's own table that spoke of what is gone. A row and its record
have one time of storage, so a row whose name has a newer record by now is the old record's."
  (let ((count (remove-expired-records! connection now limit)))
    ;; no limit: a row that stayed would name no record. There is one for a record at most
    (execute! connection
              "DELETE FROM idempotency_record_subjects WHERE rowid IN (SELECT named.rowid FROM idempotency_record_subjects AS named WHERE named.stored_at_ms <= ? AND NOT EXISTS (SELECT 1 FROM idempotency_records AS held WHERE held.subject = named.subject AND held.method = named.method AND held.path = named.path AND held.operation = named.operation AND held.idempotency_key = named.idempotency_key AND held.stored_at_ms = named.stored_at_ms))"
              (- now +idempotency-window-ms+))
    count))

(defun run-maintenance-batch! (connection step &key now retention-days absolute-ms idle-ms limit)
  "One batch of STEP, one of +MAINTENANCE-STEPS+, in the caller's write transaction: at most LIMIT
rows, the guard judged in the statement that writes. The count of the step's own rows. It appends no
audit event, for any step. The cut-off is RETENTION-CUT-OFF of NOW and RETENTION-DAYS.

| Step | What it does | Guard |
| :AUDIT-EVENTS | delete, oldest first | occurred_at_ms before the cut-off |
| :EXPIRED-SESSIONS | set revoked_at_ms to NOW | not revoked, and not effective at NOW: the comparisons of SESSION-EFFECTIVE? at ABSOLUTE-MS and IDLE-MS, negated |
| :EXPIRED-API-TOKENS | set revoked_at_ms to NOW | not revoked, expires_at_ms at or before NOW |
| :SETUP-TOKENS | delete | the earliest of consumed, revoked and expires is before the cut-off |
| :SESSIONS | delete | revoked_at_ms before the cut-off; never the time of issue |
| :API-TOKENS | delete the grant's rows, then the tokens, by one ordered selection | the earliest of revoked and expires is before the cut-off |
| :IDEMPOTENCY-RECORDS | REMOVE-EXPIRED-RECORDS!, then the rows of idempotency_record_subjects as old whose record is gone | +IDEMPOTENCY-WINDOW-MS+ old or older |

The last step does both in this one transaction: every row of idempotency_record_subjects names a
record at every commit."
  (%require-write-transaction connection)
  (%require-unprinted step `(member ,@+maintenance-steps+))
  (%require-unprinted limit '(integer 1))
  (%require-times now absolute-ms idle-ms)
  (let ((cut-off (retention-cut-off now retention-days)))
    (ecase step
      (:audit-events
       (%changed! connection
                  "DELETE FROM audit_events WHERE rowid IN (SELECT rowid FROM audit_events WHERE occurred_at_ms < ? ORDER BY occurred_at_ms, id LIMIT ?)"
                  cut-off limit))
      (:expired-sessions
       (%changed! connection
                  "UPDATE sessions SET revoked_at_ms = ? WHERE id IN (SELECT id FROM sessions WHERE revoked_at_ms IS NULL AND (issued_at_ms + ? <= ? OR last_used_at_ms + ? <= ?) LIMIT ?)"
                  now absolute-ms now idle-ms now limit))
      (:expired-api-tokens
       (%changed! connection
                  "UPDATE api_tokens SET revoked_at_ms = ? WHERE id IN (SELECT id FROM api_tokens WHERE revoked_at_ms IS NULL AND expires_at_ms <= ? LIMIT ?)"
                  now now limit))
      ;; "the earliest of" the times is before the cut-off when any is; one that is NULL is not
      (:setup-tokens
       (%changed! connection
                  "DELETE FROM password_setup_tokens WHERE id IN (SELECT id FROM password_setup_tokens WHERE consumed_at_ms < ? OR revoked_at_ms < ? OR expires_at_ms < ? LIMIT ?)"
                  cut-off cut-off cut-off limit))
      (:sessions
       (%changed! connection
                  "DELETE FROM sessions WHERE id IN (SELECT id FROM sessions WHERE revoked_at_ms < ? LIMIT ?)"
                  cut-off limit))
      (:api-tokens (%remove-api-tokens! connection cut-off limit))
      (:idempotency-records (%remove-idempotency-records! connection now limit)))))
