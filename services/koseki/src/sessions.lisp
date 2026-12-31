(in-package #:konbini.service.koseki)

;;;; The store of sessions. Shell; as accounts.lisp, it reads no clock and makes no identifier.

(defstruct (session (:copier nil))
  "A session as a caller may see it: no verifier and no secret. PERMISSIONS, keywords, are the
account's as they are now. Times are Unix milliseconds."
  (id "" :type string :read-only t)
  (subject "" :type string :read-only t)
  (permissions '() :type list :read-only t)
  (generation "" :type string :read-only t)
  (issued-at 0 :type integer :read-only t)
  (last-used-at 0 :type integer :read-only t))

;;; The permissions, whose stored texts are +STORED-PERMISSIONS+ of accounts.lisp

(defun %permission-text? (value)
  (and (stringp value) (rassoc value +stored-permissions+ :test #'string=) t))

(defun %permissions (texts)
  "The permissions stored as TEXTS, as keywords. A text outside the vocabulary is a TYPE-ERROR."
  (mapcar (lambda (text)
            (%require-unprinted text '(satisfies %permission-text?))
            (car (rassoc text +stored-permissions+ :test #'string=)))
          texts))

(defun %require-session-credential (credential)
  "A TYPE-ERROR that does not hold CREDENTIAL unless it is a :SESSION credential."
  (%require-unprinted (credential-kind credential) '(eql :session)))

;;; SES-01

(defun %insert-session! (connection credential keys subject issued-at now)
  "Store the row of CREDENTIAL, a new :SESSION credential, for SUBJECT: MAKE-VERIFIER's two values
of KEYS, issued at ISSUED-AT, last used at NOW. The SESSION, with the account's permissions as they are
now. SES-01 and SES-03 both begin a session with it."
  (multiple-value-bind (verifier generation) (make-verifier keys credential)
    (execute! connection
              "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms) VALUES (?, ?, ?, ?, ?, ?)"
              (credential-id credential) subject verifier generation issued-at now)
    (make-session :id (credential-id credential) :subject subject
                  :permissions (%permissions
                                (mapcar #'first
                                        (query-rows connection
                                                    "SELECT permission FROM account_permissions WHERE subject = ?"
                                                    subject)))
                  :generation generation :issued-at issued-at :last-used-at now)))

(defun issue-session! (connection credential &key keys subject event-id request-id now)
  "SES-01, inside the caller's write transaction, which has found the account active: store the row
of CREDENTIAL, a new :SESSION credential, for SUBJECT, with MAKE-VERIFIER's two values of KEYS, and
issued and last used at NOW; and append :SESSION-ISSUED with SUBJECT as subject and actor and the
session as resource. The SESSION. The credential's text is the caller's to give out, after the
commit."
  (%require-session-credential credential)
  (%require-unprinted now 'integer)
  ;; the event first: it is refused outside a write transaction and for an argument that is no
  ;; identifier, and then no row stands without it
  (append-audit-event! connection :id event-id :kind :session-issued :subject subject
                                  :resource (credential-id credential) :actor subject
                                  :request-id request-id :now now)
  (%insert-session! connection credential keys subject now now))

;;; SES-02, SES-06 and SES-10

(defun %judge-presented (connection credential keys now absolute-ms idle-ms csrf-passes?)
  "What JUDGE-SESSION says of CREDENTIAL and the rows as they are now and, when it passes, the SESSION
as it is once the touch that is due has been made. One statement: a row for each permission of the
account, or one without a permission."
  (let* ((rows (query-rows connection
                           "SELECT s.subject, s.verifier, s.generation, s.issued_at_ms, s.last_used_at_ms, s.revoked_at_ms, a.state, p.permission FROM sessions s JOIN accounts a ON a.subject = s.subject LEFT JOIN account_permissions p ON p.subject = s.subject WHERE s.id = ?"
                           (credential-id credential)))
         (row (first rows)))
    (destructuring-bind (&optional subject verifier generation issued-at last-used-at revoked-at
                           state permission)
        row
      (declare (ignore permission))
      (let ((judgement
              (judge-session
               ;; asked without a row too: the time does not tell the two apart
               :verified? (verifier-matches? keys credential generation verifier)
               :revoked? revoked-at
               :effective? (and row (session-effective? issued-at last-used-at now absolute-ms
                                                        idle-ms))
               :account-active? (equal "active" state)
               :touch-due? (and row (touch-due? last-used-at now))
               :csrf-passes? csrf-passes?)))
        (values judgement
                (when (member judgement '(:pass :pass-and-touch))
                  (make-session :id (credential-id credential) :subject subject
                                :permissions (%permissions (remove nil (mapcar #'eighth rows)))
                                :generation generation :issued-at issued-at
                                :last-used-at (if (eq :pass-and-touch judgement)
                                                  now
                                                  last-used-at))))))))

(defun %touch-session! (connection credential now look)
  "The answer of AUTHENTICATE-SESSION! once LOOK, called again in the write transaction, has judged
what stands there."
  (with-write-transaction (connection)
    (multiple-value-bind (judgement session) (funcall look)
      (ecase judgement
        (:pass-and-touch
         (execute! connection "UPDATE sessions SET last_used_at_ms = ? WHERE id = ?"
                   now (credential-id credential))
         (values :pass session))
        (:pass (values :pass session))
        ;; :REVOKE cannot follow a first look that found it effective at the same NOW, since a
        ;; last-used time never moves back; the next authentication would revoke it
        ((:refuse :revoke) :refuse)
        (:forbid :forbid)))))

(defun %revoke-expired-session! (connection credential now)
  "SES-10 for the session of CREDENTIAL. No value, also when it could not be written."
  (handler-case
      (with-write-transaction (connection)
        (execute! connection
                  "UPDATE sessions SET revoked_at_ms = ? WHERE id = ? AND revoked_at_ms IS NULL"
                  now (credential-id credential)))
    ;; the session stays expired, and the next authentication tries again
    (database-error () nil))
  (values))

(defun authenticate-session! (connection credential
                              &key keys now absolute-ms idle-ms csrf-passes?)
  "SES-02, SES-06 and SES-10 for CREDENTIAL, a :SESSION credential a client presented: (values
:PASS SESSION), :REFUSE or :FORBID, by JUDGE-SESSION.

- One statement reads the session, its account's state and the permissions, by the credential's
  identifier. VERIFIER-MATCHES? of KEYS is asked also when there is no row, with NIL for both, so
  that the two take one HMAC each.
- :PASS, :REFUSE and :FORBID write nothing.
- :PASS-AND-TOUCH opens a write transaction, reads and judges again there, and sets last_used_at_ms
  to NOW in it. What the second look finds wins: a session revoked in between is refused and not
  touched, one another request has touched passes unchanged, and the value never moves back. The
  SESSION has the time as stored. When the write cannot be made the DATABASE-ERROR passes through,
  and the caller has no session: the application answers 503.
- :REVOKE opens a write transaction and sets revoked_at_ms to NOW where the row is still active.
  The answer is :REFUSE whether or not it commits: a DATABASE-ERROR of this write alone is handled
  here. No audit event is appended.

Call it in no transaction, or the second look sees what the first saw. A permission in the table
that is not of the vocabulary is an error, never dropped: the context would lack it unseen."
  (%require-unprinted connection 'connection)
  (%require-session-credential credential)
  (dolist (time (list now absolute-ms idle-ms))
    (%require-unprinted time 'integer))
  (flet ((look ()
           (%judge-presented connection credential keys now absolute-ms idle-ms csrf-passes?)))
    (multiple-value-bind (judgement session) (look)
      (ecase judgement
        (:pass (values :pass session))
        (:pass-and-touch (%touch-session! connection credential now #'look))
        (:revoke (%revoke-expired-session! connection credential now)
         :refuse)
        ((:refuse :forbid) judgement)))))
