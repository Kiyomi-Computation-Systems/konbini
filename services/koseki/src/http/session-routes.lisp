(in-package #:konbini.service.koseki.http)

;;;; The operations on the caller's own sessions (ADR 0014, "Public API"; SES-03, SES-04). Each
;;;; function here is a handler factory of KOSEKI-MANIFEST: it takes the started SERVICE and the
;;;; application's CONTEXT, with :URL-BUILDER, :CURSOR-KEY and :WALL-CLOCK. The subject is the
;;;; request context's and never the client's (ADR 0004, AC 2). The private value is the property
;;;; list (:SESSION-ID ID :CSRF-TOKEN TEXT) of KOSEKI-AUTHENTICATOR. No answer but a success that
;;;; ends or replaces the presented session has a Set-Cookie (the owner's answer 12A).

(defun %call-with-sessions (service function)
  "The values of FUNCTION, called with a pooled connection of SERVICE, one reading of its clock and
the two lifetimes of a session."
  (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
    (with-pooled-connection (connection (koseki-pool service))
      (funcall function connection (service-now service) absolute-ms idle-ms))))

(defun list-sessions-stages (service context)
  "GET /sessions, for a session or a token. :VALIDATE is READ-LIST-PAGE in the LIST-PAGE-SCOPE of
the subject and \"accounts.listSessions\", with the context's :CURSOR-KEY and :WALL-CLOCK. The
handler asks LIST-SESSIONS for one more than the limit, at SERVICE-NOW and SESSION-LIFETIMES, and
answers LIST-PAGE-ANSWER of SESSION-BODY without a csrf_token. A session has no ETag."
  (let ((cursor-key (getf context :cursor-key))
        (wall-clock (getf context :wall-clock)))
    (flet ((scope (context)
             (list-page-scope :subject (context-subject-id context)
                              :operation "accounts.listSessions")))
      (make-operation-stages
       :validate (lambda (context request body)
                   (declare (ignore body))
                   (read-list-page (getf request :query) cursor-key (scope context)
                                   :now (funcall wall-clock)))
       :handler (lambda (context request page)
                  (declare (ignore request))
                  (list-page-answer
                   (%call-with-sessions
                    service
                    (lambda (connection now absolute-ms idle-ms)
                      (list-sessions connection (context-subject-id context)
                                     :after (list-page-after page)
                                     :limit (1+ (page-request-limit page))
                                     :now now :absolute-ms absolute-ms :idle-ms idle-ms)))
                   page cursor-key (scope context) #'session-body #'session-id
                   :now (funcall wall-clock)))))))

(defun current-session-stages (service context)
  "GET /sessions/current, for a session. The row of the private value's :SESSION-ID is read again
with FIND-LIVE-SESSION: 200 with SESSION-BODY and the private value's :CSRF-TOKEN. Gone since the
authentication: unauthorized, never not_found."
  (declare (ignore context))
  (make-operation-stages
   :private-value? t
   :handler (lambda (context request input private)
              (declare (ignore request input))
              (let ((session (%call-with-sessions
                              service
                              (lambda (connection now absolute-ms idle-ms)
                                (find-live-session connection (getf private :session-id)
                                                   (context-subject-id context)
                                                   :now now :absolute-ms absolute-ms
                                                   :idle-ms idle-ms)))))
                (if session
                    (list 200 '()
                          (session-body session :csrf-token (getf private :csrf-token)))
                    (make-refusal "unauthorized"))))))

(defun %rotated-response (service url-builder session credential now)
  "The 201 of SESSION, which CREDENTIAL opens and which was made at NOW."
  (created-response
   url-builder "/sessions/current"
   (session-body session :csrf-token (csrf-token credential))
   :headers (list :set-cookie
                  (session-cookie (credential-text credential)
                                  (remaining-session-seconds
                                   (session-issued-at session) now
                                   (values (session-lifetimes service)))))))

(defun rotate-session-stages (service context)
  "POST /sessions/current/rotation, for a session, with no body. The new credential is made with
%NEW-SESSION-CREDENTIAL before the transaction; ROTATE-SESSION! runs in one write transaction on a
pooled connection, at one reading of SERVICE-NOW.

- A SESSION: CREATED-RESPONSE at \"/sessions/current\" with SESSION-BODY and the new CSRF token, and
  Set-Cookie SESSION-COOKIE of the new credential's text for REMAINING-SESSION-SECONDS of the COPIED
  issue time at now. The text stands in the cookie and nowhere else.
- NIL, the session or the account gone since the authentication: unauthorized, without Set-Cookie.

The credential is wiped however this ends. An Idempotency-Key that is sent changes nothing and
leaves no record: a retry presents the replaced session and is 401."
  (let ((url-builder (getf context :url-builder)))
    (make-operation-stages
     :private-value? t
     :handler
     (lambda (context request input private)
       (declare (ignore input))
       (let* ((now (service-now service))
              (credential (%new-session-credential service now)))
         (unwind-protect
              (let ((session
                      (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
                        (with-pooled-connection (connection (koseki-pool service))
                          (with-write-transaction (connection)
                            (rotate-session! connection credential
                                             :keys (koseki-verifier-keys service)
                                             :session-id (getf private :session-id)
                                             :subject (context-subject-id context)
                                             :event-id (service-identifier service now)
                                             :request-id (getf request :request-id)
                                             :now now :absolute-ms absolute-ms
                                             :idle-ms idle-ms))))))
                (if session
                    (%rotated-response service url-builder session credential now)
                    (make-refusal "unauthorized")))
           (wipe-credential! credential)))))))

(defun presented-session? (id private)
  "True when ID names the session of the private value PRIVATE: false for a principal that has
none."
  (equal id (getf private :session-id)))

(defun delete-session-stages (service context)
  "DELETE /sessions/{session_id}, for a session: sign out, or end another of one's sessions.
:VALIDATE refuses a PATH-IDENTIFIER-ISSUE of \"session_id\" with validation_error. The handler calls
REVOKE-SESSION! in one write transaction, the subject as actor:

- :REVOKED and :UNCHANGED: NO-CONTENT-RESPONSE, with Set-Cookie CLEARED-SESSION-COOKIE when the
  identifier is the private value's :SESSION-ID, and only then;
- :NOT-FOUND: not_found, the same for an absent session and for another subject's."
  (declare (ignore context))
  (make-operation-stages
   :private-value? t
   :validate (lambda (context request body)
               (declare (ignore context body))
               (let ((issue (path-identifier-issue request "session_id")))
                 (if issue
                     (values :refuse (make-refusal "validation_error" :issues (list issue)))
                     (values :pass (path-identifier request "session_id")))))
   :handler (lambda (context request id private)
              (let ((subject (context-subject-id context)))
                (ecase (%call-with-sessions
                        service
                        (lambda (connection now absolute-ms idle-ms)
                          (with-write-transaction (connection)
                            (revoke-session! connection id subject
                                             :actor subject
                                             :event-id (service-identifier service now)
                                             :request-id (getf request :request-id)
                                             :now now :absolute-ms absolute-ms
                                             :idle-ms idle-ms))))
                  ((:revoked :unchanged)
                   (no-content-response
                    :headers (and (presented-session? id private)
                                  (list :set-cookie (cleared-session-cookie)))))
                  (:not-found (make-refusal "not_found")))))))
