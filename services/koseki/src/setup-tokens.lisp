(in-package #:konbini.service.koseki)

;;;; The store of password setup tokens (ADR 0014, "Password setup tokens"; PST-01 to PST-04).
;;;; Shell; as sessions.lisp, it reads no clock and makes no identifier. A token is effective when
;;;; it is neither consumed nor revoked and NOW is before its expiry.

(defstruct (setup-token (:copier nil))
  "A setup token as an administrator may see it: no verifier and no secret. GENERATION is the label
of its verifier key. Times are Unix milliseconds. It prints its type and its identifier only."
  (id "" :type string :read-only t)
  (subject "" :type string :read-only t)
  (issued-at 0 :type integer :read-only t)
  (expires-at 0 :type integer :read-only t)
  (generation "" :type string :read-only t))

(defmethod print-object ((token setup-token) stream)
  (print-unreadable-object (token stream)
    (format stream "SETUP-TOKEN ~A" (setup-token-id token))))

(defmethod describe-object ((token setup-token) stream)
  "As PRINT-OBJECT."
  (format stream "~&~S~%" token))

(defstruct (redemption-candidate (:conc-name redemption-) (:copier nil)
                                 (:constructor %make-redemption-candidate
                                     (token revision account)))
  "What a redemption read before it hashed. It has its own type, around the candidate of a sign-in
and not in its place: CANDIDATE-CURRENT? does not compare the account's revision, which PST-02 wants
(\"the versions still current\"), and is false for an account without a password, which PWD-01
enrolls. So neither it nor INSTALL-PASSWORD! changes, and REDEEM! asks what they do not. TOKEN, the
identifier of the setup token; REVISION, that of the account; and ACCOUNT, the SIGN-IN-CANDIDATE of
the account, whose PHC and VERSION are both NIL when it has no password yet. It prints its type
only."
  (token "" :type string :read-only t)
  (revision 1 :type (integer 1) :read-only t)
  (account nil :type sign-in-candidate :read-only t))

(defmethod print-object ((candidate redemption-candidate) stream)
  (print-unreadable-object (candidate stream) (write-string "REDEMPTION-CANDIDATE" stream)))

(defmethod describe-object ((candidate redemption-candidate) stream)
  "As PRINT-OBJECT."
  (format stream "~&~S~%" candidate))

(defun revoke-setup-tokens! (connection subject now)
  "PST-04, inside the caller's write transaction: revoke at NOW every setup token of SUBJECT that is
neither consumed nor revoked, the expired ones too, and return how many. One that has ended keeps
its time. It appends no event: the transition that calls it has one (the issue of a newer token, the
disabling, and later the deletion). A CONNECTION in no write transaction is a TYPE-ERROR."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-times now)
  (let ((count (query-value connection
                            "SELECT count(*) FROM password_setup_tokens WHERE subject = ? AND consumed_at_ms IS NULL AND revoked_at_ms IS NULL"
                            subject)))
    (execute! connection
              "UPDATE password_setup_tokens SET revoked_at_ms = ? WHERE subject = ? AND consumed_at_ms IS NULL AND revoked_at_ms IS NULL"
              now subject)
    count))

(defun %require-setup-credential (credential)
  "A TYPE-ERROR that does not hold CREDENTIAL unless it is a :SETUP-TOKEN credential."
  (%require-unprinted (credential-kind credential) '(eql :setup-token)))

(defun issue-setup-token! (connection credential &key keys subject actor event-id request-id now
                                                   ttl-ms)
  "PST-01, inside the caller's write transaction: store the row of CREDENTIAL, a new :SETUP-TOKEN
credential, for the account SUBJECT. The first that holds of:

  :NOT-FOUND       no account SUBJECT
  :STATE-CONFLICT  it is not active
  a SETUP-TOKEN    REVOKE-SETUP-TOKENS! of the subject at NOW, then the new row: MAKE-VERIFIER's two
                   values of KEYS, issued at NOW, expiring at NOW plus TTL-MS; and one
                   :SETUP-TOKEN-ISSUED, subject SUBJECT, resource the new token, actor ACTOR

The first two write nothing, no event either. The revoked tokens have no event of their own. The
password, the sessions and the API tokens of the account are not touched. The credential's text is
the caller's to give out, after the commit, and the credential its to wipe. A CONNECTION in no write
transaction, a CREDENTIAL of another kind and an argument of another type are a TYPE-ERROR that
holds none of them. (WP36: a tombstone is :STATE-CONFLICT.)"
  (%require-write-transaction connection)
  (%require-setup-credential credential)
  (%require-unprinted keys 'verifier-keys)
  ;; here too: APPEND-AUDIT-EVENT! sees them only when a token is issued
  (dolist (identifier (list subject actor event-id))
    (%require-unprinted identifier '(satisfies uuidv7?)))
  (%require-unprinted request-id '(or null (satisfies uuidv7?)))
  (%require-unprinted now '(integer 0))
  (%require-unprinted ttl-ms '(integer 1))
  (let ((state (query-value connection "SELECT state FROM accounts WHERE subject = ?" subject)))
    (cond ((null state) :not-found)
          ((string/= "active" state) :state-conflict)
          (t
           (revoke-setup-tokens! connection subject now)
           (append-audit-event! connection :id event-id :kind :setup-token-issued :subject subject
                                           :resource (credential-id credential) :actor actor
                                           :request-id request-id :now now)
           (%insert-setup-token! connection credential keys subject now (+ now ttl-ms))))))

(defun %insert-setup-token! (connection credential keys subject issued-at expires-at)
  "Store the row of CREDENTIAL, a new :SETUP-TOKEN credential, for SUBJECT, with MAKE-VERIFIER's two
values of KEYS. The SETUP-TOKEN."
  (multiple-value-bind (verifier generation) (make-verifier keys credential)
    (execute! connection
              "INSERT INTO password_setup_tokens (id, subject, verifier, generation, issued_at_ms, expires_at_ms) VALUES (?, ?, ?, ?, ?, ?)"
              (credential-id credential) subject verifier generation issued-at expires-at)
    (make-setup-token :id (credential-id credential) :subject subject :issued-at issued-at
                      :expires-at expires-at :generation generation)))

(defun find-redemption-candidate (connection credential keys now)
  "The REDEMPTION-CANDIDATE of CREDENTIAL, a :SETUP-TOKEN credential that a client sent, or NIL,
with no word of why, when no token has its identifier, the verifier is another's, its key generation
is not accepted, the token is consumed, revoked or expired (its expiry at or before NOW), or the
account is not active.

One statement reads the token, the account and its password; no lock is kept and nothing is written.
VERIFIER-MATCHES? of KEYS is asked exactly once, also when there is no row, with NIL for both, so
that the time does not tell the two apart. An argument of another type is a TYPE-ERROR that does not
hold it."
  (%require-unprinted connection 'connection)
  (%require-setup-credential credential)
  (%require-unprinted keys 'verifier-keys)
  (%require-times now)
  ;; no DESTRUCTURING-BIND: its condition would hold the hash
  (multiple-value-bind (subject verifier generation expires-at consumed-at revoked-at revision
                        state phc version)
      (values-list
       (first (query-rows connection
                          "SELECT t.subject, t.verifier, t.generation, t.expires_at_ms, t.consumed_at_ms, t.revoked_at_ms, a.revision, a.state, p.phc, p.version FROM password_setup_tokens t JOIN accounts a ON a.subject = t.subject LEFT JOIN password_credentials p ON p.subject = t.subject WHERE t.id = ?"
                          (credential-id credential))))
    ;; the verifier first and without a row too: the time does not tell one failure from another
    (when (and (verifier-matches? keys credential generation verifier)
               (null consumed-at)
               (null revoked-at)
               (< now expires-at)
               (string= "active" state))
      (%make-redemption-candidate (credential-id credential) revision
                                  (%candidate-of-row (list subject state phc version))))))

(defun %redemption-current? (connection candidate now)
  "True when nothing that CANDIDATE, a REDEMPTION-CANDIDATE, was read from has moved: the token is
effective at NOW, its account active at the same revision, and the password the same or still
absent."
  (let* ((account (redemption-account candidate))
         (subject (candidate-subject account)))
    (and (nth-value 1 (query-value connection
                                   "SELECT 1 FROM password_setup_tokens t JOIN accounts a ON a.subject = t.subject WHERE t.id = ? AND t.subject = ? AND t.consumed_at_ms IS NULL AND t.revoked_at_ms IS NULL AND ? < t.expires_at_ms AND a.state = 'active' AND a.revision = ?"
                                   (redemption-token candidate) subject now
                                   (redemption-revision candidate)))
         (if (candidate-phc account)
             (candidate-current? connection account)
             (not (nth-value 1 (query-value connection
                                            "SELECT 1 FROM password_credentials WHERE subject = ?"
                                            subject)))))))

(defun redeem! (connection candidate phc &key event-id request-id now)
  "PST-02 with PWD-01 or PWD-04, inside the caller's write transaction. PHC is a hash of the current
profile, made outside of it for CANDIDATE, a REDEMPTION-CANDIDATE. Everything is read again here, by
REDEEM! itself, the revision and the absence of a password included; CANDIDATE-CURRENT? of
REDEMPTION-ACCOUNT is asked only when that has a PHC, and INSTALL-PASSWORD! is called only then:

  :STALE     the token has ended or has expired at NOW, the account is not active or not at the
             candidate's revision, or its password is not the one that was read (one was enrolled
             where there was none, or the version moved): nothing is written, and a token that was
             good stays good (PST-03)
  :REDEEMED  the token is consumed at NOW; with no password, one is stored at version 1 (PWD-01),
             else INSTALL-PASSWORD! (PWD-04), which ends every session of the account (SES-05); and
             one :PASSWORD-CHANGED, for a first password too, subject the account, resource the
             setup token, actor NIL

The actor is NIL by ADR 0012, \"Audit and disclosure\": the event records \"the opaque subject ID of
the acting principal\", which is \"absent when no account acted\", as in \"an attempt that
authenticated nobody\". Whoever holds a setup token is not authenticated (ADR 0014, \"Public API\")
and need not be the account's owner; the resource says which token it was.

API tokens are not touched, nor the account's revision or its updated_at_ms. A CONNECTION in no
write transaction and a PHC of another standing are a TYPE-ERROR that does not hold them."
  (%require-write-transaction connection)
  (%require-unprinted candidate 'redemption-candidate)
  (%require-unprinted phc '(satisfies %current-phc?))
  ;; here too: APPEND-AUDIT-EVENT! sees them only when the token is redeemed
  (%require-unprinted event-id '(satisfies uuidv7?))
  (%require-unprinted request-id '(or null (satisfies uuidv7?)))
  (%require-unprinted now '(integer 0))
  (cond ((%redemption-current? connection candidate now)
         (let* ((account (redemption-account candidate))
                (subject (candidate-subject account)))
           (execute! connection "UPDATE password_setup_tokens SET consumed_at_ms = ? WHERE id = ?"
                     now (redemption-token candidate))
           (if (candidate-phc account)
               (install-password! connection account phc now)
               (execute! connection
                         "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                         subject phc))
           (append-audit-event! connection :id event-id :kind :password-changed :subject subject
                                           :resource (redemption-token candidate) :actor nil
                                           :request-id request-id :now now)
           :redeemed))
        (t :stale)))
