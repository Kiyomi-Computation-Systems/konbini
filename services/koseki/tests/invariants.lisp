(in-package #:konbini.service.koseki.tests)

;;;; The read-only invariant verifier (the verification plan, "Read-only durable invariant
;;;; verifier"). It holds a Koseki database to what must be true of the rows at rest, whatever
;;;; wrote them, and asks nothing of the schema's own constraints.

(defstruct (invariant (:constructor make-invariant
                          (name query &optional (severity :violation) judge))
                      (:copier nil))
  "One check. QUERY is one SELECT whose first column, SUBJECT, is the subject, or the identifier
of an audit event or of an API token, or NULL. Without JUDGE it
has a row for each violation. With JUDGE, a function of a row, it is ordered by subject and
the violations are the rows of which JUDGE is true. SEVERITY is :VIOLATION or :WARNING."
  (name "" :read-only t :type string)
  (query "" :read-only t :type string)
  (severity :violation :read-only t :type (member :violation :warning))
  (judge nil :read-only t :type (or null function)))

(defun unacceptable-password-row? (row)
  "True for a row (SUBJECT PHC) whose PHC is not a hash of an accepted profile. PHC-STANDING
takes a string only."
  (destructuring-bind (subject phc) row
    (declare (ignore subject))
    (not (and (stringp phc) (member (phc-standing phc) '(:current :obsolete))))))

(defun name-not-normalized? (normalize)
  "A function of a row (SUBJECT NAME): true when NAME is a string and not what NORMALIZE answers for
it. A NAME that is no string is another check's."
  (lambda (row)
    (destructuring-bind (subject name) row
      (declare (ignore subject))
      (and (stringp name) (not (equal name (funcall normalize name)))))))

(defun event-with-content? (row)
  "True for a row (NULL . IDENTIFIERS) of an audit event when one of the IDENTIFIERS that is there
is no UUIDv7: a login name, a label or a secret may stand in its place."
  (notevery #'uuidv7? (remove nil (rest row))))

(defparameter *koseki-invariants*
  (list
   ;; the plan: "the login-name claim is unique among accounts that hold one"
   (make-invariant "login-name-unique"
                   "SELECT subject FROM accounts WHERE login_name IN (SELECT login_name FROM accounts GROUP BY login_name HAVING count(*) > 1)")
   ;; the state model, "Machine overview": the subject is the account's identity
   (make-invariant "one-account-per-subject"
                   "SELECT subject FROM accounts WHERE subject IN (SELECT subject FROM accounts GROUP BY subject HAVING count(*) > 1)")
   (make-invariant "account-has-subject" "SELECT subject FROM accounts WHERE subject IS NULL")
   ;; the plan: only a deleted account holds no login claim, and it has no row here
   (make-invariant "account-has-login-name"
                   "SELECT subject FROM accounts WHERE login_name IS NULL")
   ;; "Machine overview" again; a deleted account has no row here (the Phase 3 plan, decision 21)
   (make-invariant "account-state-known"
                   "SELECT subject FROM accounts WHERE state IS NULL OR state NOT IN ('active', 'disabled', 'deletion-pending')")
   ;; KAC-01 "at revision 1", KAC-03 "advance revision once"
   (make-invariant "account-revision-positive"
                   "SELECT subject FROM accounts WHERE typeof(revision) <> 'integer' OR revision < 1")
   ;; ADR 0014: "every account has a display name; it is never null"
   (make-invariant "account-has-display-name"
                   "SELECT subject FROM accounts WHERE display_name IS NULL")
   ;; the shared rules on names: what is stored, claimed and compared is the normalized form
   (make-invariant "account-login-name-normalized"
                   "SELECT subject, login_name FROM accounts ORDER BY subject"
                   :violation (name-not-normalized? #'normalized-login-name))
   (make-invariant "account-display-name-normalized"
                   "SELECT subject, display_name FROM accounts ORDER BY subject"
                   :violation (name-not-normalized? #'normalized-display-name))
   ;; ADR 0004's vocabulary, written out: a permission that no code knows is granted to nobody
   (make-invariant "account-permission-known"
                   "SELECT subject FROM account_permissions WHERE permission IS NOT 'admin'")
   ;; KAC-03: "advance revision once, and append one audit event", KAC-05 and KAC-06 the same. So an
   ;; account at revision N had N - 1 such events at most; retention may have removed some
   (make-invariant "account-revision-covers-its-events"
                   "SELECT subject FROM accounts AS held WHERE typeof(revision) = 'integer' AND revision >= 1 AND (SELECT count(*) FROM audit_events AS event WHERE event.subject = held.subject AND kind IN ('account_changed', 'account_disabled', 'account_enabled')) > revision - 1")
   ;; the plan: "a deleted account is a tombstone only: no login claim, profile, permission,
   ;; password, ... or idempotency record remains"
   (make-invariant "permission-has-account"
                   "SELECT subject FROM account_permissions AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   (make-invariant "password-has-account"
                   "SELECT subject FROM password_credentials AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   (make-invariant "idempotency-record-has-account"
                   "SELECT subject FROM idempotency_records AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   ;; the state model, "Machine overview": the password's identity is the subject
   (make-invariant "one-password-per-account"
                   "SELECT subject FROM password_credentials WHERE subject IN (SELECT subject FROM password_credentials GROUP BY subject HAVING count(*) > 1)")
   ;; PWD-01: "advance credential version"
   (make-invariant "password-version-positive"
                   "SELECT subject FROM password_credentials WHERE typeof(version) <> 'integer' OR version < 1")
   ;; PWD-03, PWD-04 and PWD-07: each "advance credential version" and appends one event. The first
   ;; version has one of its own only when a redemption gave it (PWD-01 under PST-02), which cannot be
   ;; when create-admin made the account, the one provision without an actor
   (make-invariant "password-version-covers-its-events"
                   "SELECT subject FROM password_credentials AS held WHERE typeof(version) = 'integer' AND version >= 1 AND (SELECT count(*) FROM audit_events AS event WHERE event.subject = held.subject AND kind IN ('password_changed', 'password_rehashed')) > version - 1 + (EXISTS (SELECT 1 FROM audit_events AS event WHERE event.subject = held.subject AND kind = 'password_changed' AND actor IS NULL) AND NOT EXISTS (SELECT 1 FROM audit_events AS event WHERE event.subject = held.subject AND kind = 'account_provisioned' AND actor IS NULL))")
   ;; ADR 0004: a password is stored as an Argon2id PHC string, of an accepted profile
   (make-invariant "password-phc-acceptable"
                   "SELECT subject, phc FROM password_credentials ORDER BY subject"
                   :violation #'unacceptable-password-row?)
   ;; "Machine overview": a session's identity is a UUID of its own; invariant 4, "never reused"
   (make-invariant "session-has-id" "SELECT subject FROM sessions WHERE id IS NULL")
   (make-invariant "one-session-per-id"
                   "SELECT subject FROM sessions WHERE id IN (SELECT id FROM sessions GROUP BY id HAVING count(*) > 1)")
   ;; SES-09: finalization removes "every session row of the subject, in any state"
   (make-invariant "session-has-account"
                   "SELECT subject FROM sessions AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   ;; the plan: "no disabled, deletion-pending, or deleted account has an active session";
   ;; invariant 2, and SES-05 in KAC-05. A session without an account is the check above
   (make-invariant "active-session-has-active-account"
                   "SELECT subject FROM sessions AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject) AND NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject AND accounts.state = 'active')")
   ;; the password machine's matrix, state absent: "only a sign-in issues a session, and a
   ;; sign-in needs a password", which only finalization removes (PWD-06)
   (make-invariant "session-account-has-password"
                   "SELECT subject FROM sessions AS held WHERE EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject) AND NOT EXISTS (SELECT 1 FROM password_credentials WHERE password_credentials.subject = held.subject)")
   ;; SES-03: "create one new current-generation session, revoke the old session", with the issue
   ;; time copied; invariant 6. The sessions of one sign-in are those with its subject and issue
   ;; time, so of N sign-ins in one millisecond N sessions are active at most. Once retention has
   ;; removed the events of the sign-in nothing can be said of its sessions
   (make-invariant "sign-in-has-one-active-session"
                   "SELECT subject FROM (SELECT subject, count(*) AS active, (SELECT count(*) FROM audit_events AS event WHERE kind = 'session_issued' AND event.subject = held.subject AND event.occurred_at_ms = held.issued_at_ms) AS issued FROM sessions AS held WHERE revoked_at_ms IS NULL GROUP BY subject, issued_at_ms) WHERE issued > 0 AND active > issued")
   ;; PWD-07 with SES-05: every session there was has ended. The order is that in which the events
   ;; were appended, since a clock may be set back
   (make-invariant "no-active-session-from-before-a-password-change"
                   "SELECT subject FROM sessions AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events AS made JOIN audit_events AS changed ON changed.subject = held.subject AND changed.kind = 'password_changed' AND changed.rowid > made.rowid WHERE made.resource = held.id AND made.kind IN ('session_issued', 'session_rotated'))")
   ;; KAC-05 with SES-05, and KAC-06: "do not un-revoke a session, API token, or setup token". By the
   ;; order of the events too, so it holds of an account that was enabled again (invariant 3)
   (make-invariant "no-active-session-from-before-a-disablement"
                   "SELECT subject FROM sessions AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events AS made JOIN audit_events AS disabled ON disabled.subject = held.subject AND disabled.kind = 'account_disabled' AND disabled.rowid > made.rowid WHERE made.resource = held.id AND made.kind IN ('session_issued', 'session_rotated'))")
   ;; SES-04: "mark it revoked once and append a safe audit event"; invariant 4
   (make-invariant "session-with-revocation-event-is-revoked"
                   "SELECT subject FROM sessions AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events WHERE resource = held.id AND kind = 'session_revoked')")
   ;; SES-01: "with current key generation, verifier"; the verifier is one HMAC-SHA-256
   (make-invariant "session-verifier-is-32-octets"
                   "SELECT subject FROM sessions WHERE typeof(verifier) <> 'blob' OR length(verifier) <> 32")
   ;; the plan: "every verifier row names a key generation"
   (make-invariant "session-names-its-key-generation"
                   "SELECT subject FROM sessions WHERE typeof(generation) <> 'text' OR generation = ''")
   ;; "A session row stores its issue time and its last-used time"; SES-10: "revocation time". No
   ;; order between them is checked: a clock set back may break it
   (make-invariant "session-times-are-times"
                   "SELECT subject FROM sessions WHERE typeof(issued_at_ms) <> 'integer' OR typeof(last_used_at_ms) <> 'integer' OR typeof(revoked_at_ms) NOT IN ('integer', 'null')")
   ;; PST-01: "with its verifier, key generation, issue time, and expiry"; PST-05: finalization removes
   ;; "every setup token of the subject in any state"
   (make-invariant "setup-token-has-id" "SELECT subject FROM password_setup_tokens WHERE id IS NULL")
   (make-invariant "one-setup-token-per-id"
                   "SELECT subject FROM password_setup_tokens WHERE id IN (SELECT id FROM password_setup_tokens GROUP BY id HAVING count(*) > 1)")
   (make-invariant "setup-token-has-account"
                   "SELECT subject FROM password_setup_tokens AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   (make-invariant "setup-token-verifier-is-32-octets"
                   "SELECT subject FROM password_setup_tokens WHERE typeof(verifier) <> 'blob' OR length(verifier) <> 32")
   (make-invariant "setup-token-names-its-key-generation"
                   "SELECT subject FROM password_setup_tokens WHERE typeof(generation) <> 'text' OR generation = ''")
   (make-invariant "setup-token-times-are-times"
                   "SELECT subject FROM password_setup_tokens WHERE typeof(issued_at_ms) <> 'integer' OR typeof(expires_at_ms) <> 'integer' OR typeof(consumed_at_ms) NOT IN ('integer', 'null') OR typeof(revoked_at_ms) NOT IN ('integer', 'null')")
   ;; a time that is none is the check above
   (make-invariant "setup-token-expires-after-its-issue"
                   "SELECT subject FROM password_setup_tokens WHERE typeof(expires_at_ms) = 'integer' AND typeof(issued_at_ms) = 'integer' AND expires_at_ms <= issued_at_ms")
   ;; "The persisted state is active, consumed, or revoked"
   (make-invariant "setup-token-has-one-end"
                   "SELECT subject FROM password_setup_tokens WHERE consumed_at_ms IS NOT NULL AND revoked_at_ms IS NOT NULL")
   ;; PST-01 applies PST-04 "to the subject's outstanding tokens"
   (make-invariant "one-active-setup-token-per-account"
                   "SELECT subject FROM password_setup_tokens WHERE consumed_at_ms IS NULL AND revoked_at_ms IS NULL GROUP BY subject HAVING count(*) > 1")
   ;; PST-04 in KAC-05, and invariant 2
   (make-invariant "active-setup-token-has-active-account"
                   "SELECT subject FROM password_setup_tokens AS held WHERE consumed_at_ms IS NULL AND revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject) AND NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject AND accounts.state = 'active')")
   (make-invariant "no-active-setup-token-from-before-a-disablement"
                   "SELECT subject FROM password_setup_tokens AS held WHERE consumed_at_ms IS NULL AND revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events AS made JOIN audit_events AS disabled ON disabled.subject = held.subject AND disabled.kind = 'account_disabled' AND disabled.rowid > made.rowid WHERE made.resource = held.id AND made.kind = 'setup_token_issued')")
   ;; PST-02: "mark the token consumed and apply PWD-01 ... or PWD-04 ..., in one transaction", each
   ;; with its event. Retention removes the oldest events first, so while one as old as the
   ;; consumption stands, that of the consumption does too
   (make-invariant "consumed-setup-token-has-its-event"
                   "SELECT subject FROM password_setup_tokens AS held WHERE typeof(consumed_at_ms) = 'integer' AND EXISTS (SELECT 1 FROM audit_events WHERE occurred_at_ms <= held.consumed_at_ms) AND NOT EXISTS (SELECT 1 FROM audit_events AS event WHERE event.resource = held.id AND event.subject = held.subject AND kind = 'password_changed')")
   (make-invariant "setup-token-with-redemption-event-is-consumed"
                   "SELECT subject FROM password_setup_tokens AS held WHERE consumed_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events WHERE resource = held.id AND kind = 'password_changed')")
   ;; "Terminal states: consumed": it is redeemed once
   (make-invariant "one-redemption-per-setup-token"
                   "SELECT subject FROM password_setup_tokens AS held WHERE (SELECT count(*) FROM audit_events WHERE resource = held.id AND kind = 'password_changed') > 1")
   ;; PWD-01 and PWD-04 store a password, which only finalization removes (PWD-06)
   (make-invariant "consumed-setup-token-left-a-password"
                   "SELECT subject FROM password_setup_tokens AS held WHERE consumed_at_ms IS NOT NULL AND EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject) AND NOT EXISTS (SELECT 1 FROM password_credentials WHERE password_credentials.subject = held.subject)")
   ;; TOK-01: "one UUIDv7 token with fixed grant, current key generation, verifier, and safe metadata";
   ;; TOK-09: finalization removes "every API-token row of the subject, in any state"
   (make-invariant "api-token-has-id" "SELECT subject FROM api_tokens WHERE id IS NULL")
   (make-invariant "one-api-token-per-id"
                   "SELECT subject FROM api_tokens WHERE id IN (SELECT id FROM api_tokens GROUP BY id HAVING count(*) > 1)")
   (make-invariant "api-token-has-account"
                   "SELECT subject FROM api_tokens AS held WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject)")
   (make-invariant "api-token-verifier-is-32-octets"
                   "SELECT subject FROM api_tokens WHERE typeof(verifier) <> 'blob' OR length(verifier) <> 32")
   (make-invariant "api-token-names-its-key-generation"
                   "SELECT subject FROM api_tokens WHERE typeof(generation) <> 'text' OR generation = ''")
   (make-invariant "api-token-times-are-times"
                   "SELECT subject FROM api_tokens WHERE typeof(issued_at_ms) <> 'integer' OR typeof(last_used_at_ms) NOT IN ('integer', 'null') OR typeof(expires_at_ms) NOT IN ('integer', 'null') OR typeof(revoked_at_ms) NOT IN ('integer', 'null')")
   ;; a time that is none is the check above
   (make-invariant "api-token-expires-after-its-issue"
                   "SELECT subject FROM api_tokens WHERE typeof(expires_at_ms) = 'integer' AND typeof(issued_at_ms) = 'integer' AND expires_at_ms <= issued_at_ms")
   ;; the owner's answer 3A: "an API token's label follows the display name's rule", and is optional
   (make-invariant "api-token-label-normalized"
                   "SELECT subject, label FROM api_tokens ORDER BY subject"
                   :violation (name-not-normalized? #'normalized-display-name))
   ;; TOK-05 in KAC-05, and invariant 2
   (make-invariant "active-api-token-has-active-account"
                   "SELECT subject FROM api_tokens AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject) AND NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject AND accounts.state = 'active')")
   (make-invariant "no-active-api-token-from-before-a-disablement"
                   "SELECT subject FROM api_tokens AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events AS made JOIN audit_events AS disabled ON disabled.subject = held.subject AND disabled.kind = 'account_disabled' AND disabled.rowid > made.rowid WHERE made.resource = held.id AND made.kind IN ('api_token_issued', 'api_token_rotated'))")
   ;; TOK-04: "mark it revoked once and append a safe audit event"; invariant 27
   (make-invariant "api-token-with-revocation-event-is-revoked"
                   "SELECT subject FROM api_tokens AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events WHERE resource = held.id AND kind = 'api_token_revoked')")
   ;; TOK-01 needs a session, and a session a password, which only finalization removes (PWD-06)
   (make-invariant "api-token-account-has-password"
                   "SELECT subject FROM api_tokens AS held WHERE EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = held.subject) AND NOT EXISTS (SELECT 1 FROM password_credentials WHERE password_credentials.subject = held.subject)")
   ;; the fixed grant, by the identifier of its token. That it is within the membership is no
   ;; invariant: a permission taken from the account stays in the grant (TOK-03)
   (make-invariant "api-token-permission-has-token"
                   "SELECT token AS subject FROM api_token_permissions AS held WHERE NOT EXISTS (SELECT 1 FROM api_tokens WHERE api_tokens.id = held.token)")
   (make-invariant "api-token-permission-known"
                   "SELECT token AS subject FROM api_token_permissions WHERE permission IS NOT 'admin'")
   (make-invariant "api-token-permission-held-once"
                   "SELECT token AS subject FROM api_token_permissions GROUP BY token, permission HAVING count(*) > 1")
   ;; the Phase 3 plan, decision 26: which of the keyed records names which subject; "the record is
   ;; about" an account that is there. The two rows are stored and removed together
   (make-invariant "record-subject-names-a-record"
                   "SELECT about_subject AS subject FROM idempotency_record_subjects AS named WHERE NOT EXISTS (SELECT 1 FROM idempotency_records AS held WHERE held.subject = named.subject AND held.method = named.method AND held.path = named.path AND held.operation = named.operation AND held.idempotency_key = named.idempotency_key AND held.stored_at_ms = named.stored_at_ms)")
   (make-invariant "record-subject-has-account"
                   "SELECT about_subject AS subject FROM idempotency_record_subjects AS named WHERE NOT EXISTS (SELECT 1 FROM accounts WHERE accounts.subject = named.about_subject)")
   (make-invariant "one-subject-per-record"
                   "SELECT min(about_subject) AS subject FROM idempotency_record_subjects GROUP BY subject, method, path, operation, idempotency_key HAVING count(*) > 1")
   ;; PST-06 and TOK-08: "return no raw secret", and "the stored response holds no raw secret". The
   ;; texts with which a credential of each kind begins, written out
   (make-invariant "stored-response-holds-no-credential"
                   "SELECT subject FROM idempotency_records WHERE EXISTS (SELECT 1 FROM (SELECT 'konbini_session_' AS start UNION ALL SELECT 'konbini_api_' UNION ALL SELECT 'konbini_setup_') WHERE instr(CAST(coalesce(body, '') AS BLOB), CAST(start AS BLOB)) > 0 OR instr(coalesce(headers, ''), start) > 0)")
   ;; "Machine overview": an event's identity is a UUID of its own. These checks name the event,
   ;; whose subject may be absent
   (make-invariant "event-has-id" "SELECT NULL AS subject FROM audit_events WHERE id IS NULL")
   (make-invariant "one-event-per-id"
                   "SELECT id AS subject FROM audit_events WHERE id IN (SELECT id FROM audit_events GROUP BY id HAVING count(*) > 1)")
   ;; AUD-01: "an opaque subject or resource ID, stable kind, safe outcome, request ID, and
   ;; timestamp". No account need exist: an event outlives the one it is about. A change of a
   ;; verifier key is about nobody, and is the only kind that may be (the owner, 2026-12-31)
   (make-invariant "event-is-about-something"
                   "SELECT id AS subject FROM audit_events AS event WHERE event.subject IS NULL AND event.resource IS NULL AND kind IS NOT 'verifier_key_changed'")
   ;; the words the owner decided on 2026-12-31, written out, so that a kind whose stored text is
   ;; changed is found. A package that adds another word adds it here
   (make-invariant "event-kind-known"
                   "SELECT id AS subject FROM audit_events WHERE kind IS NULL OR kind NOT IN ('account_provisioned', 'session_issued', 'password_rehashed', 'session_rotated', 'session_revoked', 'password_changed', 'account_changed', 'account_disabled', 'account_enabled', 'setup_token_issued', 'api_token_issued', 'api_token_rotated', 'api_token_revoked', 'verifier_key_changed', 'deletion_requested', 'deletion_readmitted', 'deletion_resumed', 'deletion_finalized', 'tombstone_recorded')")
   (make-invariant "event-outcome-known"
                   "SELECT id AS subject FROM audit_events WHERE outcome IS NOT 'succeeded'")
   (make-invariant "event-has-time"
                   "SELECT id AS subject FROM audit_events WHERE typeof(occurred_at_ms) <> 'integer'")
   ;; who acts in SES-01, SES-03, PWD-03, TOK-01 and TOK-03 is the account's own person, and SES-04,
   ;; TOK-04, KAC-03, KAC-05, KAC-06 and PST-01 always have a principal
   (make-invariant "event-has-its-actor"
                   "SELECT id AS subject FROM audit_events AS event WHERE (kind IN ('session_issued', 'session_rotated', 'password_rehashed', 'api_token_issued', 'api_token_rotated') AND actor IS NOT event.subject) OR (kind IN ('session_revoked', 'api_token_revoked', 'account_changed', 'account_disabled', 'account_enabled', 'setup_token_issued') AND actor IS NULL)")
   ;; a password is changed by its owner (PWD-07), of no resource, or by a redemption (PST-02), in which
   ;; nobody has authenticated: ADR 0012, "absent when no account acted". Then the resource is the setup
   ;; token, whose row may be gone by now, but which is nothing else and nobody else's
   (make-invariant "password-change-has-its-actor-or-its-setup-token"
                   "SELECT id AS subject FROM audit_events AS event WHERE kind = 'password_changed' AND NOT ((event.subject IS NOT NULL AND actor IS event.subject AND resource IS NULL) OR (event.subject IS NOT NULL AND actor IS NULL AND resource IS NOT NULL AND NOT EXISTS (SELECT 1 FROM sessions WHERE sessions.id = event.resource) AND NOT EXISTS (SELECT 1 FROM api_tokens WHERE api_tokens.id = event.resource) AND NOT EXISTS (SELECT 1 FROM password_setup_tokens AS held WHERE held.id = event.resource AND held.subject IS NOT event.subject)))")
   (make-invariant "session-event-names-session-and-account"
                   "SELECT id AS subject FROM audit_events AS event WHERE kind IN ('session_issued', 'session_rotated', 'session_revoked') AND (resource IS NULL OR event.subject IS NULL)")
   (make-invariant "token-event-names-token-and-account"
                   "SELECT id AS subject FROM audit_events AS event WHERE kind IN ('setup_token_issued', 'api_token_issued', 'api_token_rotated', 'api_token_revoked') AND (resource IS NULL OR event.subject IS NULL)")
   ;; AUD-01: "an event never holds a login name". It names no event: the identifier may be what
   ;; holds one
   (make-invariant "event-identifiers-opaque"
                   "SELECT NULL AS subject, id, event.subject, resource, actor, request_id FROM audit_events AS event ORDER BY occurred_at_ms"
                   :violation #'event-with-content?)
   ;; a condition the plan reports and does not fail: accounts, and no active administrator
   ;; with a password. "At least one account" will count the tombstones too (WP36)
   (make-invariant "no-active-admin"
                   "SELECT NULL AS subject WHERE EXISTS (SELECT 1 FROM accounts) AND NOT EXISTS (SELECT 1 FROM accounts JOIN account_permissions USING (subject) JOIN password_credentials USING (subject) WHERE state = 'active' AND permission = 'admin')"
                   :warning))
  "The checks, in the order of the report. A package that adds a table adds its checks here
and to the planted violations of invariant-tests.lisp.")

(defstruct (finding (:constructor make-finding (name severity count subjects)) (:copier nil))
  "What one check found: how many rows, and the first few subjects, opaque identifiers."
  (name "" :read-only t)
  (severity :violation :read-only t)
  (count 0 :read-only t)
  (subjects '() :read-only t))

(defun invariant-violations (connection invariant)
  "Two values: how many rows violate INVARIANT, and the subjects of the first five that have
one, in order."
  (let ((query (invariant-query invariant))
        (judge (invariant-judge invariant)))
    (if judge
        (let* ((rows (remove-if-not judge (query-rows connection query)))
               (subjects (remove nil (mapcar #'first rows))))
          (values (length rows) (subseq subjects 0 (min 5 (length subjects)))))
        (values (query-value connection (format nil "SELECT count(*) FROM (~A)" query))
                (remove nil (mapcar #'first
                                    (query-rows connection
                                                (format nil "SELECT subject FROM (~A) ORDER BY subject LIMIT 5" query))))))))

(defun invariant-finding (connection invariant)
  "A list of the FINDING of INVARIANT, or the empty list."
  (multiple-value-bind (count subjects) (invariant-violations connection invariant)
    (when (plusp count)
      (list (make-finding (invariant-name invariant) (invariant-severity invariant) count
                          subjects)))))

(define-condition koseki-tables-missing (error)
  ((tables :initarg :tables :reader koseki-tables-missing-tables))
  (:report (lambda (condition stream)
             (format stream "The database has no table ~{~A~^, ~}."
                     (koseki-tables-missing-tables condition))))
  (:documentation "The database is not one of Koseki, or not at its current history."))

(defun check-koseki-tables (connection)
  "Signal KOSEKI-TABLES-MISSING unless the tables that the checks read are there."
  (let* ((present (mapcar #'first (query-rows connection "SELECT name FROM sqlite_schema WHERE type = 'table'")))
         (missing (set-difference '("account_permissions" "accounts" "api_token_permissions"
                                    "api_tokens" "audit_events" "idempotency_record_subjects"
                                    "idempotency_records" "password_credentials"
                                    "password_setup_tokens" "sessions")
                                  present :test #'string=)))
    (when missing
      (error 'koseki-tables-missing :tables (sort (copy-list missing) #'string<)))))

(defun verify-invariants (path)
  "The findings of *KOSEKI-INVARIANTS* in the database at PATH, which must be at the current
migration history. It reads one snapshot, writes and repairs nothing, and may run beside a
service. A file that is absent or no database is DATABASE-UNAVAILABLE, and a database without
the tables KOSEKI-TABLES-MISSING."
  (with-connection (connection path :verifier)
    (with-read-transaction (connection)
      (check-koseki-tables connection)
      (alexandria:mappend (lambda (invariant) (invariant-finding connection invariant))
                          *koseki-invariants*))))

(defun invariant-report! (path stream)
  "The report of INVARIANT-COMMAND and its status, 0 or 1."
  (let* ((findings (verify-invariants path))
         (violations (count :violation findings :key #'finding-severity)))
    (dolist (finding findings)
      (format stream "~(~A~) ~A: ~D~@[ (~{~A~^, ~})~]~%" (finding-severity finding)
              (finding-name finding) (finding-count finding) (finding-subjects finding)))
    (format stream "~D checks, ~D violations, ~D warnings~%" (length *koseki-invariants*)
            violations (- (length findings) violations))
    (if (zerop violations) 0 1)))

(defun invariant-command (path stream)
  "Write the report on the database at PATH to STREAM and return the exit status of the
command: 1 when an invariant is violated, 0 when none is, a warning included, and 2 when the
file or the tables are not there to be verified. The report has counts and subjects, and no
login name or other content."
  (flet ((not-verified (reason)
           (format stream "not verified: ~A~%" reason)
           2))
    (handler-case (invariant-report! path stream)
      (database-unavailable (condition)
        (not-verified (string-downcase (database-unavailable-reason condition))))
      (koseki-tables-missing (condition)
        (not-verified (format nil "no table ~{~A~^, ~}"
                              (koseki-tables-missing-tables condition)))))))
