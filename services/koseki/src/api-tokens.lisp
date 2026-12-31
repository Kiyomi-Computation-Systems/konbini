(in-package #:konbini.service.koseki)

;;;; The store of API tokens (ADR 0014, "API token lifetime and limits"; TOK-01 to TOK-06). Shell;
;;;; as sessions.lisp, it reads no clock and makes no identifier. A token is live when
;;;; API-TOKEN-LIVE? at NOW.

(defstruct (api-token (:copier nil))
  "An API token as its owner may see it: no verifier and no secret. PERMISSIONS, keywords sorted by
their stored texts, are its fixed grant, or from AUTHENTICATE-API-TOKEN! what is left of it now.
LABEL, LAST-USED-AT (never used), EXPIRES-AT (never) and REVOKED-AT may be NIL. Times are Unix
milliseconds. It prints its type and its identifier only."
  (id "" :type string :read-only t)
  (subject "" :type string :read-only t)
  (label nil :type (or null string) :read-only t)
  (permissions '() :type list :read-only t)
  (issued-at 0 :type integer :read-only t)
  (last-used-at nil :type (or null integer) :read-only t)
  (expires-at nil :type (or null integer) :read-only t)
  (generation "" :type string :read-only t)
  (revoked-at nil :type (or null integer) :read-only t))

(defmethod print-object ((token api-token) stream)
  (print-unreadable-object (token stream)
    (format stream "API-TOKEN ~A" (api-token-id token))))

(defmethod describe-object ((token api-token) stream)
  "As PRINT-OBJECT: the default description would show the label."
  (format stream "~&~S~%" token))

(defun revoke-api-tokens! (connection subject now)
  "TOK-05, inside the caller's write transaction: revoke at NOW every API token of SUBJECT that has
no revocation time, the expired ones too, and return how many. One that was revoked before keeps its
time. It appends no event: the transition that calls it has one (the disabling, and later the
deletion). A CONNECTION in no write transaction is a TYPE-ERROR."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-times now)
  (let ((count (query-value connection
                            "SELECT count(*) FROM api_tokens WHERE subject = ? AND revoked_at_ms IS NULL"
                            subject)))
    (execute! connection
              "UPDATE api_tokens SET revoked_at_ms = ? WHERE subject = ? AND revoked_at_ms IS NULL"
              now subject)
    count))

;;; What the transitions below have in common

(defun %require-api-token-credential (credential)
  "A TYPE-ERROR that does not hold CREDENTIAL unless it is an :API-TOKEN credential."
  (%require-unprinted (credential-kind credential) '(eql :api-token)))

(defun %sorted-permissions (texts)
  "The permissions stored as TEXTS, strings and NILs of a join, as keywords, each once, sorted by
their texts. A text outside the vocabulary is a TYPE-ERROR."
  (%permissions (sort (remove-duplicates (remove nil texts) :test #'equal) #'string<)))

(defun %api-token-of-rows (rows)
  "The API-TOKEN of ROWS, one for each permission of its grant, or one whose permission is NIL: (ID
SUBJECT LABEL ISSUED-AT LAST-USED-AT EXPIRES-AT GENERATION REVOKED-AT PERMISSION)."
  ;; no DESTRUCTURING-BIND: its condition would hold the label
  (multiple-value-bind (id subject label issued-at last-used-at expires-at generation revoked-at)
      (values-list (first rows))
    (make-api-token :id id :subject subject :label label
                    :permissions (%sorted-permissions (mapcar #'ninth rows))
                    :issued-at issued-at :last-used-at last-used-at :expires-at expires-at
                    :generation generation :revoked-at revoked-at)))

(defun %session-may-issue? (connection session-id subject now absolute-ms idle-ms)
  "True when the session SESSION-ID of SUBJECT is live at NOW and the account active, as read in the
transaction that asks (MD-KOS-11)."
  (and (find-live-session connection session-id subject
                          :now now :absolute-ms absolute-ms :idle-ms idle-ms)
       (%account-active? connection subject)))

(defun %held-permissions (connection subject)
  "The permissions that the account SUBJECT holds now."
  (%sorted-permissions
   (mapcar #'first
           (query-rows connection "SELECT permission FROM account_permissions WHERE subject = ?"
                       subject))))

(defun %live-api-token-count (connection subject now)
  "How many tokens of SUBJECT are live at NOW, by the comparisons of API-TOKEN-LIVE?."
  (values (query-value connection
                       "SELECT count(*) FROM api_tokens WHERE subject = ? AND revoked_at_ms IS NULL AND (expires_at_ms IS NULL OR ? < expires_at_ms)"
                       subject now)))

(defun %insert-api-token! (connection credential keys subject label permissions expires-at now)
  "Store the row of CREDENTIAL, a new :API-TOKEN credential, for SUBJECT, and one row for each of
PERMISSIONS: MAKE-VERIFIER's two values of KEYS, issued at NOW, never used. The API-TOKEN. TOK-01
and TOK-03 both begin a token with it."
  (multiple-value-bind (verifier generation) (make-verifier keys credential)
    (let* ((id (credential-id credential))
           (texts (sort (mapcar (lambda (permission)
                                  (cdr (assoc permission +stored-permissions+)))
                                (remove-duplicates permissions))
                        #'string<)))
      (execute! connection
                "INSERT INTO api_tokens (id, subject, label, verifier, generation, issued_at_ms, expires_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?)"
                id subject label verifier generation now expires-at)
      (dolist (text texts)
        (execute! connection "INSERT INTO api_token_permissions (token, permission) VALUES (?, ?)"
                  id text))
      (make-api-token :id id :subject subject :label label :permissions (%permissions texts)
                      :issued-at now :expires-at expires-at :generation generation))))

;;; TOK-01

(defun create-api-token! (connection credential
                          &key keys session-id subject label permissions expires-at maximum
                            event-id request-id now absolute-ms idle-ms)
  "TOK-01, inside the caller's write transaction: store the token of CREDENTIAL, a new :API-TOKEN
credential, for SUBJECT, whose session SESSION-ID asks. An API-TOKEN, or the first that holds of:

  :UNAUTHORIZED          FIND-LIVE-SESSION finds no such session at NOW, with ABSOLUTE-MS and
                         IDLE-MS, or the account is not active (MD-KOS-11)
  :PERMISSION-NOT-HELD   PERMISSIONS, keywords, names one that the account does not hold now
  :EXPIRY-NOT-IN-FUTURE  EXPIRES-AT, Unix milliseconds or NIL for never, is at or before NOW
  :LIMIT-REACHED         the account has MAXIMUM live tokens or more, counted in this transaction;
                         revoked and expired ones are not counted

Each keyword writes nothing. Else the row, with MAKE-VERIFIER's two values of KEYS, issued at NOW
and never used; one row for each permission, duplicates once; and one :API-TOKEN-ISSUED, subject and
actor SUBJECT, resource the token.

LABEL is a normalized text or NIL; it is in no event. The credential's text is the caller's to give
out, after the commit, and the credential its to wipe. A CONNECTION in no write transaction, a
CREDENTIAL of another kind and an argument of another type are a TYPE-ERROR that holds none of
them."
  (%require-write-transaction connection)
  (%require-api-token-credential credential)
  (%require-unprinted label '(or null string))
  (%require-unprinted permissions '(satisfies %permissions?))
  (%require-unprinted expires-at '(or null integer))
  (%require-unprinted maximum '(integer 1))
  ;; FIND-LIVE-SESSION judges the identifiers and the times
  (cond ((not (%session-may-issue? connection session-id subject now absolute-ms idle-ms))
         :unauthorized)
        ((set-difference permissions (%held-permissions connection subject)) :permission-not-held)
        ((and expires-at (<= expires-at now)) :expiry-not-in-future)
        ((>= (%live-api-token-count connection subject now) maximum) :limit-reached)
        (t
         ;; the event first, as in ISSUE-SESSION!: what it refuses leaves no row behind
         (append-audit-event! connection :id event-id :kind :api-token-issued :subject subject
                                         :resource (credential-id credential) :actor subject
                                         :request-id request-id :now now)
         (%insert-api-token! connection credential keys subject label permissions expires-at now))))

;;; TOK-03

(defun %live-token? (token now)
  "True when TOKEN, an API-TOKEN as it is stored, is live at NOW."
  (api-token-live? (api-token-expires-at token) (api-token-revoked-at token) now))

(defun %revoke-api-token-row! (connection id now)
  "Revoke the token ID, which is live, at NOW."
  (execute! connection "UPDATE api_tokens SET revoked_at_ms = ? WHERE id = ?" now id))

(defun rotate-api-token! (connection credential
                          &key id keys session-id subject event-id request-id now absolute-ms
                            idle-ms)
  "TOK-03, inside the caller's write transaction: replace the token ID of SUBJECT by that of
CREDENTIAL, a new :API-TOKEN credential. An API-TOKEN, the new one, or the first that holds of:

  :UNAUTHORIZED   as in CREATE-API-TOKEN!
  :NOT-FOUND      no token ID, or one of another subject; the two are not told apart
  :NOT-EFFECTIVE  it is revoked or has expired at NOW

Each keyword writes nothing. Else the new row, under the current key of KEYS, issued at NOW and
never used, with the label, the STORED grant and the expiry of the old one, a permission the account
no longer holds included; the old one revoked at NOW; and one :API-TOKEN-ROTATED, subject and actor
SUBJECT, resource %ROTATION-EVENT-RESOURCE of the two identifiers, as for a session. The limit is
not asked: one live token takes the place of one. Conditions and credential as in
CREATE-API-TOKEN!."
  (%require-write-transaction connection)
  (%require-api-token-credential credential)
  (%require-unprinted id '(satisfies uuidv7?))
  (if (not (%session-may-issue? connection session-id subject now absolute-ms idle-ms))
      :unauthorized
      (let ((replaced (find-api-token connection id subject)))
        (cond ((null replaced) :not-found)
              ((not (%live-token? replaced now)) :not-effective)
              (t
               (append-audit-event! connection
                                    :id event-id :kind :api-token-rotated :subject subject
                                    :resource (%rotation-event-resource
                                               id (credential-id credential))
                                    :actor subject :request-id request-id :now now)
               (prog1 (%insert-api-token! connection credential keys subject
                                          (api-token-label replaced)
                                          (api-token-permissions replaced)
                                          (api-token-expires-at replaced) now)
                 (%revoke-api-token-row! connection id now)))))))

;;; TOK-04

(defun revoke-api-token! (connection id subject &key actor event-id request-id now)
  "TOK-04, inside the caller's write transaction, for the owner and for an administrator:

  :NOT-FOUND  no token ID, or one of another subject than SUBJECT; the two are not told apart
  :UNCHANGED  it was revoked or had expired already: nothing is written, no revocation time either
  :REVOKED    revoked at NOW, and one :API-TOKEN-REVOKED: subject SUBJECT, resource ID, actor ACTOR

ID is a UUIDv7 that a client sent. A CONNECTION in no write transaction is a TYPE-ERROR."
  (%require-write-transaction connection)
  (%require-times now)
  ;; FIND-API-TOKEN judges the two identifiers
  (let ((token (find-api-token connection id subject)))
    (cond ((null token) :not-found)
          ((not (%live-token? token now)) :unchanged)
          (t
           (append-audit-event! connection :id event-id :kind :api-token-revoked :subject subject
                                           :resource id :actor actor :request-id request-id
                                           :now now)
           (%revoke-api-token-row! connection id now)
           :revoked))))

;;; Reading

(defun find-api-token (connection id subject)
  "The API-TOKEN ID of SUBJECT, with its stored grant, one that has ended too (the owner's answer
4A), or NIL when there is none or it is another subject's. One statement; it writes nothing. A
stored permission outside the vocabulary is a TYPE-ERROR, never dropped."
  (%require-unprinted connection 'connection)
  (%require-unprinted id '(satisfies uuidv7?))
  (%require-unprinted subject '(satisfies uuidv7?))
  (let ((rows (query-rows connection
                          "SELECT t.id, t.subject, t.label, t.issued_at_ms, t.last_used_at_ms, t.expires_at_ms, t.generation, t.revoked_at_ms, p.permission FROM api_tokens t LEFT JOIN api_token_permissions p ON p.token = t.id WHERE t.id = ? AND t.subject = ?"
                          id subject)))
    (and rows (%api-token-of-rows rows))))

(defun list-api-tokens (connection subject &key after
                                             (limit (alexandria:required-argument :limit))
                                             (now (alexandria:required-argument :now)))
  "The live tokens of SUBJECT as a list of API-TOKEN with their stored grants, newest first: by
identifier, descending (the owner's answers 1A and 4A). AFTER is an identifier or NIL; only tokens
below it. LIMIT is the most tokens to answer, one more than the page shows, and counts tokens and
not their permissions.

Revocation and expiry are judged in the statement, with the comparisons of API-TOKEN-LIVE?, so a
page is full whatever has ended. One statement, by the index API_TOKENS_BY_SUBJECT and without a
sort of the tokens. It writes nothing."
  (%require-unprinted connection 'connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-unprinted after '(or null (satisfies uuidv7?)))
  (%require-unprinted limit '(integer 1))
  (%require-times now)
  (let ((rows (query-rows connection
                          ;; the limit is inside, so that it counts tokens
                          "SELECT t.id, t.subject, t.label, t.issued_at_ms, t.last_used_at_ms, t.expires_at_ms, t.generation, t.revoked_at_ms, p.permission FROM (SELECT * FROM api_tokens WHERE subject = ? AND id < ? AND revoked_at_ms IS NULL AND (expires_at_ms IS NULL OR ? < expires_at_ms) ORDER BY id DESC LIMIT ?) t LEFT JOIN api_token_permissions p ON p.token = t.id ORDER BY t.id DESC"
                          ;; an identifier begins with a hexadecimal digit, so each is below "g"
                          subject (or after "g") now limit)))
    ;; RUNS makes one empty run of no rows
    (and rows (mapcar #'%api-token-of-rows (serapeum:runs rows :key #'first :test #'equal)))))

;;; TOK-02 and TOK-06

(defun %judge-presented-token (connection credential keys now)
  "The API-TOKEN of CREDENTIAL with its effective permissions, as the rows are now, or NIL when it is
not good, with no word of why. One statement: a row for each permission of the grant with each of the
account, NIL where there is none."
  (let* ((rows (query-rows connection
                           "SELECT t.verifier, t.subject, t.label, t.issued_at_ms, t.last_used_at_ms, t.expires_at_ms, t.generation, t.revoked_at_ms, a.state, g.permission, p.permission FROM api_tokens t JOIN accounts a ON a.subject = t.subject LEFT JOIN api_token_permissions g ON g.token = t.id LEFT JOIN account_permissions p ON p.subject = t.subject WHERE t.id = ?"
                           (credential-id credential)))
         (row (first rows)))
    ;; no DESTRUCTURING-BIND: its condition would hold the verifier and the label
    (multiple-value-bind (verifier subject label issued-at last-used-at expires-at generation
                          revoked-at state)
        (values-list row)
      ;; asked without a row too: the time does not tell the two apart
      (let ((verified? (verifier-matches? keys credential generation verifier)))
        (when (and verified?
                   (api-token-live? expires-at revoked-at now)
                   (equal "active" state))
          (make-api-token :id (credential-id credential) :subject subject :label label
                          :permissions (effective-permissions
                                        (%sorted-permissions (mapcar #'tenth rows))
                                        (%sorted-permissions
                                         (mapcar (lambda (row) (nth 10 row)) rows)))
                          :issued-at issued-at :last-used-at last-used-at
                          :expires-at expires-at :generation generation
                          :revoked-at revoked-at))))))

(defun %database-failing? (condition)
  "True when CONDITION, a DATABASE-ERROR, says that the database was busy or that its storage
failed: nothing that the calling code did. A misused connection, a violated constraint and a
statement that SQLite does not take are defects of the code."
  (typecase condition
    (database-busy t)
    (database-statement-failed
     (and (member (database-statement-failed-code condition)
                  '(:locked :nomem :readonly :ioerr :corrupt :full :cantopen :protocol :notadb))
          t))))

(defun %touch-api-token! (connection id now)
  "Set the last use of the token ID to NOW, unless it was revoked since or was used later. No value,
also when the database is busy or failing (%DATABASE-FAILING?): the last use is information only,
and the next one tries again. Every other condition passes through."
  (block touch
    (handler-bind ((database-error (lambda (condition)
                                     (when (%database-failing? condition)
                                       (return-from touch)))))
      (with-write-transaction (connection)
        (execute! connection
                  "UPDATE api_tokens SET last_used_at_ms = ? WHERE id = ? AND revoked_at_ms IS NULL AND (last_used_at_ms IS NULL OR last_used_at_ms < ?)"
                  now id now))))
  (values))

(defun authenticate-api-token! (connection credential &key keys now)
  "TOK-02 and TOK-06 for CREDENTIAL, an :API-TOKEN credential a client presented: (values :PASS
API-TOKEN), whose PERMISSIONS are EFFECTIVE-PERMISSIONS of its grant and of the account's
permissions now, or :REFUSE, with no word of why: no row, another verifier, a key generation that is
not accepted, revoked, expired at NOW, or the account not active.

- One statement reads the token, its grant, the account's state and its permissions.
  VERIFIER-MATCHES? of KEYS is asked exactly once, also when there is no row, with NIL for both.
- :REFUSE writes nothing: an expired token is not revoked here (TOK-06).
- When the token was never used or TOUCH-DUE?, one conditional UPDATE sets last_used_at_ms to NOW where
  the row is still not revoked and its value would not move back. The API-TOKEN's LAST-USED-AT is
  the one that was read, before this write. When this write cannot be made because the database is
  busy or failing, the token passes all the same: its last use is information only (TOK-02). Every
  other DATABASE-ERROR passes through, of this write too.

A permission in either table that is not of the vocabulary is an error, never dropped. No event, no
audit row."
  (%require-unprinted connection 'connection)
  (%require-api-token-credential credential)
  (%require-times now)
  (let ((token (%judge-presented-token connection credential keys now)))
    (cond ((null token) :refuse)
          (t
           (when (or (null (api-token-last-used-at token))
                     (touch-due? (api-token-last-used-at token) now))
             (%touch-api-token! connection (api-token-id token) now))
           (values :pass token)))))
