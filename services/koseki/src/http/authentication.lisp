(in-package #:konbini.service.koseki.http)

;;;; Koseki's authenticator (ADR 0004; ADR 0018, stage 1; decisions 22 and 23), as the
;;;; :AUTHENTICATOR of the application's service specification asks for it. The Origin, the kind of
;;;; principal and the policy are the application's, after it.

(defun %csrf-passes? (credential method text)
  "True when a request of METHOD with the X-CSRF-Token header TEXT, or NIL, may use CREDENTIAL."
  (or (member method '(:get :head))
      (csrf-token-matches? credential text)))

(defun %session-answer (service credential method csrf-text request-id)
  "The outcome of AUTHENTICATE-SESSION! for CREDENTIAL and, when it passes, the context and the
private value."
  (multiple-value-bind (outcome session)
      (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
        (with-pooled-connection (connection (koseki-pool service))
          (authenticate-session! connection credential
                                 :keys (koseki-verifier-keys service) :now (service-now service)
                                 :absolute-ms absolute-ms :idle-ms idle-ms
                                 :csrf-passes? (%csrf-passes? credential method csrf-text))))
    (if (eq :pass outcome)
        (values :pass
                (make-request-context :subject-id (session-subject session)
                                      :principal-kind :session
                                      :permissions (session-permissions session)
                                      :request-id request-id)
                (list :session-id (session-id session) :csrf-token (csrf-token credential)))
        outcome)))

(defun %cookie-answer (service text method csrf-text request-id)
  "%SESSION-ANSWER for the credential that TEXT, the value of the session cookie, spells, which is
wiped afterwards; :REFUSE when it spells none."
  (let ((credential (parse-credential :session text)))
    (if credential
        (unwind-protect (%session-answer service credential method csrf-text request-id)
          (wipe-credential! credential))
        :refuse)))

(defun %bearer-answer (service header request-id)
  "The answer for the API token that HEADER, an Authorization header, holds as its bearer:
TOKEN-ANSWER of it, with a private value that says there is no session. :REFUSE when it holds none.
The credential is wiped afterwards."
  (let* ((text (presented-bearer-text header))
         (credential (and text (parse-credential :api-token text))))
    (if credential
        (unwind-protect
             (multiple-value-bind (outcome context) (token-answer service credential request-id)
               (if (eq :pass outcome)
                   (values :pass context (list :session-id nil))
                   outcome))
          (wipe-credential! credential))
        :refuse)))

(defun %refused! (service request-id code)
  "The refusal CODE of a credential that was sent, and its event, which says no reason."
  (log-service-event! service :info "authentication_refused" "request_id" request-id)
  (values :refuse (make-refusal code)))

(defun koseki-authenticator (service)
  "The authenticator of SERVICE, a started KOSEKI: a function of the property list :METHOD,
:AUTHORIZATION, :COOKIE, :X-CSRF-TOKEN, :REQUEST-ID and :CLIENT-ADDRESS. It answers

- (values :PASS CONTEXT PRIVATE): for a session CONTEXT is a request context of its subject,
  :SESSION, the account's permissions now and the REQUEST-ID, and PRIVATE (:SESSION-ID ID
  :CSRF-TOKEN TEXT); for an API token CONTEXT is TOKEN-ANSWER's and PRIVATE (:SESSION-ID NIL), so
  a comparison of a :SESSION-ID with an identifier is EQUAL and never STRING=;
- (values :REFUSE REFUSAL) with a bare MAKE-REFUSAL of \"unauthorized\", the same for every reason,
  or of \"forbidden\" for a good session on a method other than :GET and :HEAD whose X-CSRF-Token is
  absent or not its own.

An Authorization header that is there decides alone, whatever it holds, and the cookie is not looked
at: PRESENTED-BEARER-TEXT and PARSE-CREDENTIAL of :API-TOKEN, then TOKEN-ANSWER; a header that holds
no such credential, one of a session or a setup token too, is \"unauthorized\". Without one,
PRESENTED-SESSION-TEXT and PARSE-CREDENTIAL of :SESSION: a text that is no credential is refused
without a connection. Else AUTHENTICATE-SESSION! on a pooled connection with SERVICE-NOW and
SESSION-LIFETIMES.

A credential that was sent and refused writes one event, \"authentication_refused\" at :INFO, with
request_id alone; a request without one writes none, and nothing writes an audit row. A condition of
the database passes through: the application answers 503. The credential is wiped however this ends.
A SERVICE that is no KOSEKI is a TYPE-ERROR here, not at the first request; it says no value."
  (%require-unprinted service 'koseki)
  (lambda (credentials)
    (destructuring-bind (&key method authorization cookie x-csrf-token request-id
                         &allow-other-keys)
        credentials
      (let ((text (and (null authorization) (presented-session-text cookie))))
        (cond ((not (or authorization text)) (values :refuse (make-refusal "unauthorized")))
              (t (multiple-value-bind (outcome context private)
                     (if authorization
                         (%bearer-answer service authorization request-id)
                         (%cookie-answer service text method x-csrf-token request-id))
                   (ecase outcome
                     (:pass (values :pass context private))
                     (:refuse (%refused! service request-id "unauthorized"))
                     (:forbid (%refused! service request-id "forbidden"))))))))))
