(in-package #:konbini.service.koseki)

;;;; Appending an audit event (AUD-01; ADR 0012, "Audit and disclosure"). Shell.

(alexandria:define-constant +audit-event-kinds+
    '((:account-provisioned . "account_provisioned")
      (:session-issued . "session_issued")
      (:password-rehashed . "password_rehashed")
      (:verifier-key-changed . "verifier_key_changed")
      (:session-rotated . "session_rotated")
      (:session-revoked . "session_revoked")
      (:password-changed . "password_changed")
      (:account-changed . "account_changed")
      (:setup-token-issued . "setup_token_issued")
      (:api-token-issued . "api_token_issued")
      (:api-token-rotated . "api_token_rotated")
      (:api-token-revoked . "api_token_revoked")
      (:account-disabled . "account_disabled")
      (:account-enabled . "account_enabled")
      ;; the owner's answer 7C, all five at once
      (:deletion-requested . "deletion_requested")
      (:deletion-readmitted . "deletion_readmitted")
      (:deletion-resumed . "deletion_resumed")
      (:deletion-finalized . "deletion_finalized")
      (:tombstone-recorded . "tombstone_recorded"))
  :test #'equal
  :documentation "Each kind of event and the text stored for it, which GET /audit-events will
answer (WP32): snake_case, as every enumerated value of the wire. A stored text never changes. A
package that adds a transition with an event adds its kind here.")

(defun append-audit-event! (connection &key id kind subject resource actor request-id now)
  "Insert one row of audit_events on CONNECTION, which is in the write transaction of the
transition the event records. No value.

- ID and NOW: a new UUIDv7 and Unix milliseconds, both of the caller's one reading of the clock.
- KIND: a key of +AUDIT-EVENT-KINDS+. OUTCOME is always \"succeeded\": an event is appended only
  when its transition commits, and a failed authentication has none (decision 22).
- SUBJECT: the subject of the account the event is about, or NIL. RESOURCE: the UUIDv7 of the
  session, token or operation, or NIL. Not both NIL, but for :VERIFIER-KEY-CHANGED, which is about
  no account (the owner, 2026-12-31).
- ACTOR: the subject of the principal that acted, NIL when no account did (create-admin, a
  worker, the redemption of a setup token). A sign-in that succeeds is its account's own act.
- REQUEST-ID: the request's identifier, NIL for a command or a worker.

Every identifier must be a canonical UUIDv7, so no login name, label or secret can be stored: any
other argument is a TYPE-ERROR that does not hold it (%REQUIRE-UNPRINTED), before anything is
written. A CONNECTION in no write transaction is one too (CONNECTION-IN-WRITE-TRANSACTION?): an
event in a transaction of its own is the defect the package watches fail."
  (%require-write-transaction connection)
  (%require-unprinted id '(satisfies uuidv7?))
  (%require-unprinted kind `(member ,@(mapcar #'car +audit-event-kinds+)))
  (dolist (identifier (list subject resource actor request-id))
    (%require-unprinted identifier '(or null (satisfies uuidv7?))))
  ;; the one kind that may be about nobody; the table's own CHECK exempts it too
  (unless (eq :verifier-key-changed kind)
    (%require-unprinted (or subject resource) '(not null)))
  (%require-unprinted now '(integer 0))
  (execute! connection
            "INSERT INTO audit_events (id, kind, outcome, subject, resource, actor, request_id, occurred_at_ms) VALUES (?, ?, 'succeeded', ?, ?, ?, ?, ?)"
            id (cdr (assoc kind +audit-event-kinds+)) subject resource actor request-id now)
  (values))
