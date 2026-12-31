(in-package #:konbini.service.koseki)

;;;; What is done to a session once it stands (SES-03, SES-04, SES-05; ADR 0014, "Public API").
;;;; Shell; as sessions.lisp, it reads no clock and makes no identifier. A session is live when it
;;;; is not revoked and SESSION-EFFECTIVE? at NOW.

(defun %require-times (&rest times)
  "A TYPE-ERROR that holds none of TIMES unless each is an integer."
  (dolist (time times) (%require-unprinted time 'integer)))

(defun %session-of-row (row)
  "The SESSION of ROW, its id, subject, generation, issue time and last-used time, without the
permissions."
  (destructuring-bind (id subject generation issued-at last-used-at) row
    (make-session :id id :subject subject :generation generation :issued-at issued-at
                  :last-used-at last-used-at)))

(defun list-sessions (connection subject &key after
                                           (limit (alexandria:required-argument :limit))
                                           (now (alexandria:required-argument :now))
                                           (absolute-ms (alexandria:required-argument :absolute-ms))
                                           (idle-ms (alexandria:required-argument :idle-ms)))
  "The live sessions of SUBJECT as a list of SESSION, newest first: by identifier, descending (the
owner's answers 1A and 4A). AFTER is an identifier or NIL; only sessions below it. LIMIT is the most
to answer, one more than the page shows.

Revocation and both lifetimes are judged in the statement, with the comparisons of
SESSION-EFFECTIVE?, so a page is full whatever has expired. The slot PERMISSIONS of these sessions
is '(): a list says nothing of them. It writes nothing: an expired session is left for SES-10 and
the maintenance run."
  (%require-unprinted connection 'connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-unprinted after '(or null (satisfies uuidv7?)))
  (%require-unprinted limit '(integer 1))
  (%require-times now absolute-ms idle-ms)
  (mapcar #'%session-of-row
          (query-rows connection
                      "SELECT id, subject, generation, issued_at_ms, last_used_at_ms FROM sessions WHERE subject = ? AND id < ? AND revoked_at_ms IS NULL AND ? < issued_at_ms + ? AND ? < last_used_at_ms + ? ORDER BY id DESC LIMIT ?"
                      ;; an identifier begins with a hexadecimal digit, so each is below "g"
                      subject (or after "g") now absolute-ms now idle-ms limit)))

(defun find-live-session (connection id subject
                          &key (now (alexandria:required-argument :now))
                            (absolute-ms (alexandria:required-argument :absolute-ms))
                            (idle-ms (alexandria:required-argument :idle-ms)))
  "The SESSION ID when it is of SUBJECT and live, else NIL, with no word of why. PERMISSIONS is '(),
as in LIST-SESSIONS. It writes nothing."
  (%require-unprinted connection 'connection)
  (%require-unprinted id '(satisfies uuidv7?))
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-times now absolute-ms idle-ms)
  (let* ((row (first (query-rows connection
                                 "SELECT id, subject, generation, issued_at_ms, last_used_at_ms FROM sessions WHERE id = ? AND subject = ? AND revoked_at_ms IS NULL"
                                 id subject)))
         (session (and row (%session-of-row row))))
    (and session
         (session-effective? (session-issued-at session) (session-last-used-at session)
                             now absolute-ms idle-ms)
         session)))

(defun %account-active? (connection subject)
  "True when the account SUBJECT is there and active."
  (nth-value 1 (query-value connection
                            "SELECT 1 FROM accounts WHERE subject = ? AND state = 'active'"
                            subject)))

(defun %rotation-event-resource (replaced-id new-id)
  "Which of the two sessions the one event session_rotated names as its resource: NEW-ID. THE ONE
PLACE OF THIS CHOICE, which is still open with the owner (question 1 of the batch's plan). With the
new one, every session that ever worked is named by the event that made it. To name the replaced one
instead, return REPLACED-ID here and change nothing else."
  (declare (ignore replaced-id))
  new-id)

(defun rotate-session! (connection credential
                        &key keys session-id subject event-id request-id now absolute-ms idle-ms)
  "SES-03, inside the caller's write transaction: replace the session SESSION-ID of SUBJECT by that
of CREDENTIAL, a new :SESSION credential. The new SESSION, or NIL with nothing written when, as read
here, the session is absent, of another subject, revoked or not effective at NOW, or the account is
not active.

Else, in this transaction:

- the new row: MAKE-VERIFIER's two values of KEYS (the current generation), last used NOW, and the
  issue time COPIED from the replaced row, never NOW: no chain of rotations outlives the absolute
  lifetime of the sign-in (ADR 0014 AC 43);
- the replaced row is revoked at NOW;
- one :SESSION-ROTATED, with SUBJECT as subject and actor and %ROTATION-EVENT-RESOURCE as resource.

The SESSION has the account's permissions as they are now. The credential's text is the caller's to
give out, after the commit, and the credential its to wipe. A CONNECTION in no write transaction,
and a CREDENTIAL of another kind, are a TYPE-ERROR that holds neither."
  (%require-write-transaction connection)
  (%require-session-credential credential)
  (let ((replaced (find-live-session connection session-id subject :now now
                                                                   :absolute-ms absolute-ms
                                                                   :idle-ms idle-ms)))
    (when (and replaced (%account-active? connection subject))
      ;; the event first, as in ISSUE-SESSION!: what it refuses leaves no row behind
      (append-audit-event! connection :id event-id :kind :session-rotated :subject subject
                                      :resource (%rotation-event-resource
                                                 session-id (credential-id credential))
                                      :actor subject :request-id request-id :now now)
      (prog1 (%insert-session! connection credential keys subject (session-issued-at replaced) now)
        (execute! connection "UPDATE sessions SET revoked_at_ms = ? WHERE id = ?" now
                  session-id)))))

(defun revoke-session! (connection id subject
                        &key actor event-id request-id now absolute-ms idle-ms)
  "SES-04, inside the caller's write transaction, for the owner and for an administrator (WP30):

  :NOT-FOUND  no session ID, or one of another subject than SUBJECT; the two are not told apart
  :UNCHANGED  it was revoked or had expired already: nothing is written, no revocation time either
  :REVOKED    revoked at NOW, and one :SESSION-REVOKED: subject SUBJECT, resource ID, actor ACTOR

ID is a UUIDv7 that a client sent. A CONNECTION in no write transaction is a TYPE-ERROR."
  (%require-write-transaction connection)
  ;; FIND-LIVE-SESSION judges the other arguments
  (cond ((find-live-session connection id subject :now now :absolute-ms absolute-ms
                                                  :idle-ms idle-ms)
         (append-audit-event! connection :id event-id :kind :session-revoked :subject subject
                                         :resource id :actor actor :request-id request-id
                                         :now now)
         (execute! connection "UPDATE sessions SET revoked_at_ms = ? WHERE id = ?" now id)
         :revoked)
        ((nth-value 1 (query-value connection
                                   "SELECT 1 FROM sessions WHERE id = ? AND subject = ?"
                                   id subject))
         :unchanged)
        (t :not-found)))

(defun revoke-sessions! (connection subject now)
  "SES-05, inside the caller's write transaction: revoke at NOW every session of SUBJECT that has no
revocation time, the expired ones too, and return how many. A session that was revoked before keeps
its time. It appends no event: the transition that calls it has one (the password change here, and
later the disabling, the redemption of a setup token and the deletion). A CONNECTION in no write
transaction is a TYPE-ERROR."
  (%require-write-transaction connection)
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-times now)
  (let ((count (query-value connection
                            "SELECT count(*) FROM sessions WHERE subject = ? AND revoked_at_ms IS NULL"
                            subject)))
    (execute! connection
              "UPDATE sessions SET revoked_at_ms = ? WHERE subject = ? AND revoked_at_ms IS NULL"
              now subject)
    count))
