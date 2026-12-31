(in-package #:konbini.service.koseki.http)

;;;; What an administrator does to another's account beside changing it (ADR 0014, "Administration
;;;; API"; KAC-01, KAC-05, KAC-06, SES-04, TOK-04). Handler factories, as in account-routes.lisp.
;;;; The manifest's rules have refused a token what a session alone may do, with 403, before
;;;; anything here.

;;; The parts that the validators share

(defun %missing-member-issues (body names)
  "The issue required for each of NAMES that BODY, a JSON object, does not have."
  (mapcar (lambda (name) (%body-issue "required" "The member is required." name))
          (remove-if (lambda (name) (nth-value 1 (json-object-get body name))) names)))

(defun %path-issues (request names)
  "The PATH-IDENTIFIER-ISSUE of each of the path parameters NAMES of REQUEST that has one."
  (remove nil (mapcar (lambda (name) (path-identifier-issue request name)) names)))

(defun %joined (issues outcome value)
  "OUTCOME and VALUE, a validator's two values, when ISSUES is empty; else the refusal
validation_error with ISSUES and then those of VALUE when it is a refusal too."
  (if (endp issues)
      (values outcome value)
      (values :refuse
              (make-refusal "validation_error"
                            :issues (append issues
                                            (and (eq :refuse outcome) (refusal-issues value)))))))

(defun %path-validator (&rest names)
  "The :VALIDATE of an operation that takes nothing but the identifiers NAMES in its path."
  (lambda (context request body)
    (declare (ignore context body))
    (%joined (%path-issues request names) :pass nil)))

(defun %path-parameter (request name)
  (cdr (assoc name (getf request :path-parameters) :test #'string=)))

;;; Creating an account

(alexandria:define-constant +creation-members+ '("login_name" "display_name" "permissions")
  :test #'equal
  :documentation "The members of the body of POST /subjects, each required.")

(defun subject-creation-validator ()
  "The :VALIDATE of CREATE-SUBJECT-STAGES: that of ACCOUNT-CHANGES-VALIDATOR for login_name,
display_name and permissions, all of them required: one that is missing is validation_error with the
issue required at its pointer, beside the issues of the others. [] is good for permissions. :PASS
has the property list :LOGIN-NAME, :DISPLAY-NAME and :PERMISSIONS, the names normalized."
  (let ((changes-of (account-changes-validator +creation-members+)))
    (lambda (context request body)
      (multiple-value-bind (outcome value) (funcall changes-of context request body)
        (%joined (and (json-object? body) (%missing-member-issues body +creation-members+))
                 outcome value)))))

(defun %create-subject! (service url-builder connection context request input now)
  "PROVISION-ACCOUNT! of INPUT, what SUBJECT-CREATION-VALIDATOR passed, on CONNECTION at NOW: the
three values that CALL-WITH-KEYED-TRANSACTION takes."
  (let ((subject (service-identifier service now)))
    (ecase (apply #'provision-account! connection
                  :subject subject :phc nil
                  :actor (context-subject-id context)
                  :event-id (service-identifier service now)
                  :request-id (getf request :request-id) :now now
                  input)
      (:created
       (let* ((account (find-account connection subject))
              (answer (created-response url-builder (concatenate 'string "/subjects/" subject)
                                        (account-body account)
                                        :entity-tag (account-entity-tag account))))
         (values answer (stored-answer answer) subject)))
      (:login-name-conflict (make-refusal "conflict")))))

(defun create-subject-stages (service context)
  "POST /subjects of the administration, for a session, or for a token when permissions does not
contain admin; with an Idempotency-Key. :VALIDATE is SUBJECT-CREATION-VALIDATOR's and the gate
KOSEKI-GATE of \"accounts.createSubject\". The handler calls PROVISION-ACCOUNT! with a new subject,
no PHC and the administrator as actor, inside CALL-WITH-KEYED-TRANSACTION at one reading of
SERVICE-NOW:

- :CREATED: CREATED-RESPONSE at \"/subjects/ID\" of the administration, with ACCOUNT-ENTITY-TAG and
  ACCOUNT-BODY of the account as FIND-ACCOUNT reads it in the transaction. The account is active and
  has neither a password nor a setup token. What is stored for the key is STORED-ANSWER of the
  answer, about the new subject (decision 26): a retry gets the first 201 whatever became of the
  account;
- :LOGIN-NAME-CONFLICT: conflict;
- what the second look found: RECORD-ANSWER."
  (let ((url-builder (getf context :url-builder)))
    (make-operation-stages
     :validate (subject-creation-validator)
     :idempotency-gate (koseki-gate service "accounts.createSubject")
     :handler
     (lambda (context request input keyed)
       (let ((now (service-now service)))
         (multiple-value-bind (answer stored)
             (call-with-keyed-transaction
              service keyed now
              (lambda (connection)
                (%create-subject! service url-builder connection context request input now)))
           (or (record-answer answer stored) answer)))))))

;;; Its state

(defun %read-state (body)
  "Two values: :ACTIVE or :DISABLED, what the member state of BODY names, or NIL; and its issues."
  (multiple-value-bind (sent present?) (json-object-get body "state")
    (cond ((not present?) (values nil (%missing-member-issues body '("state"))))
          ((not (stringp sent))
           (values nil (list (%body-issue "not_a_string" "Must be a string." "state"))))
          ((string= "active" sent) (values :active '()))
          ((string= "disabled" sent) (values :disabled '()))
          (t (values nil (list (%body-issue "unknown_state" "Must be active or disabled."
                                            "state")))))))

(defun subject-state-validator ()
  "The :VALIDATE of REPLACE-SUBJECT-STATE-STAGES: a function of the context, the request and the
parsed body, made with MAKE-BODY-VALIDATOR of state. :PASS has :ACTIVE or :DISABLED. Else
validation_error, which joins the PATH-IDENTIFIER-ISSUE of \"subject_id\" with the issue at
\"/state\": required for a missing member, not_a_string, and unknown_state for every word but
\"active\" and \"disabled\", \"deletion_pending\" among them."
  (let ((state-of (make-body-validator
                   '("state")
                   (lambda (context request body)
                     (declare (ignore context request))
                     (multiple-value-bind (state issues) (%read-state body)
                       (%joined issues :pass state))))))
    (lambda (context request body)
      (multiple-value-call #'%joined
        (%path-issues request '("subject_id"))
        (funcall state-of context request body)))))

(defun replace-subject-state-stages (service context)
  "PUT /subjects/{subject_id}/state of the administration, with If-Match, for a session, or for a
token that names disabled for another subject than its own. :VALIDATE is SUBJECT-STATE-VALIDATOR's.
SET-ACCOUNT-STATE! runs in one write transaction with the administrator as actor and IF-MATCH? as
CURRENT?, asked inside the transaction, as in UPDATE-SUBJECT-STAGES:

  :NOT-FOUND                         not_found
  :STALE                             OUTCOME-REFUSAL :REVISION-PRECONDITION-FAILED
  :STATE-CONFLICT                    conflict
  :UNCHANGED, :DISABLED, :ENABLED    200 with the ETag and ACCOUNT-BODY as they now are
  :LAST-ADMIN                        last_admin

An administrator who disables their own account by a session has ended that session too: that 200,
and no other, has Set-Cookie CLEARED-SESSION-COOKIE."
  (declare (ignore context))
  (make-operation-stages
   :validate (subject-state-validator)
   :handler
   (lambda (context request target)
     (let ((subject (%path-parameter request "subject_id"))
           (actor (context-subject-id context))
           (now (service-now service)))
       (multiple-value-bind (outcome account)
           (with-pooled-connection (connection (koseki-pool service))
             (with-write-transaction (connection)
               (set-account-state! connection
                                   :subject subject :target target
                                   :current? (lambda (account)
                                               (if-match? (getf request :headers)
                                                          (account-entity-tag account)))
                                   :actor actor
                                   :event-id (service-identifier service now)
                                   :request-id (getf request :request-id) :now now)))
         (ecase outcome
           (:not-found (make-refusal "not_found"))
           (:stale (outcome-refusal :revision-precondition-failed))
           (:state-conflict (make-refusal "conflict"))
           (:last-admin (make-refusal "last_admin"))
           ((:unchanged :enabled) (%account-answer account))
           (:disabled
            ;; a token is refused its own subject, so only a session comes here with it
            (destructuring-bind (status headers body) (%account-answer account)
              (list status
                    (append headers
                            (and (string= subject actor)
                                 (list :set-cookie (cleared-session-cookie))))
                    body)))))))))

;;; Its sessions and API tokens

(defun %subject-list-stages (service context operation list to-json identifier)
  "The stages of the list OPERATION, an operation identifier, of what belongs to the account of the
path. LIST is a function of a connection, the subject, a position, a limit and the time, TO-JSON of
an item and the time; IDENTIFIER answers an item's identifier."
  (let ((cursor-key (getf context :cursor-key))
        (wall-clock (getf context :wall-clock)))
    (flet ((scope (context subject)
             (list-page-scope :subject (context-subject-id context) :operation operation
                              :filters (list (cons "subject_id" subject)))))
      (make-operation-stages
       :validate
       (lambda (context request body)
         (declare (ignore body))
         (read-list-page (getf request :query) cursor-key
                         (scope context (%path-parameter request "subject_id"))
                         :now (funcall wall-clock)
                         :issues (%path-issues request '("subject_id"))))
       :handler
       (lambda (context request page)
         (let ((subject (%path-parameter request "subject_id"))
               (now (service-now service)))
           (multiple-value-bind (found? items)
               (with-pooled-connection (connection (koseki-pool service))
                 (if (find-account connection subject)
                     (values t (funcall list connection subject (list-page-after page)
                                        (1+ (page-request-limit page)) now))
                     (values nil '())))
             (if found?
                 (list-page-answer items page cursor-key (scope context subject)
                                   (lambda (item) (funcall to-json item now)) identifier
                                   :now (funcall wall-clock))
                 (make-refusal "not_found")))))))))


(defun list-subject-sessions-stages (service context)
  "GET /subjects/{subject_id}/sessions of the administration. As LIST-SESSIONS-STAGES for the
subject of the path: a PATH-IDENTIFIER-ISSUE is validation_error, joined with the page's; the
LIST-PAGE-SCOPE is of the ADMINISTRATOR's subject, \"accounts.listSubjectSessions\" and the filter
subject_id, so that a cursor is good for one account's list; and an account that is not there is
not_found, asked on the connection of the list. A disabled account's list is empty."
  (%subject-list-stages
   service context "accounts.listSubjectSessions"
   (lambda (connection subject after limit now)
     (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
       (list-sessions connection subject :after after :limit limit :now now
                                         :absolute-ms absolute-ms :idle-ms idle-ms)))
   (lambda (session now)
     (declare (ignore now))
     (session-body session))
   #'session-id))

(defun %revocation-answer (outcome &optional headers)
  "The answer to a DELETE whose revocation answered OUTCOME, with HEADERS when it is a 204."
  (ecase outcome
    ((:revoked :unchanged) (no-content-response :headers headers))
    (:not-found (make-refusal "not_found"))))

(defun delete-subject-session-stages (service context)
  "DELETE /subjects/{subject_id}/sessions/{session_id} of the administration. A
PATH-IDENTIFIER-ISSUE of either is validation_error, both at once. REVOKE-SESSION! in one write
transaction, the administrator as actor and the subject of the path as subject: :REVOKED and
:UNCHANGED are NO-CONTENT-RESPONSE, with Set-Cookie CLEARED-SESSION-COOKIE when the identifier is
EQUAL to the private value's :SESSION-ID and only then: that is NIL for an API token, which no
STRING= takes; :NOT-FOUND is not_found, for no such account, no such session and another subject's
alike."
  (declare (ignore context))
  (make-operation-stages
   :private-value? t
   :validate (%path-validator "subject_id" "session_id")
   :handler
   (lambda (context request input private)
     (declare (ignore input))
     (let ((id (%path-parameter request "session_id")))
       (%revocation-answer
        (%call-with-sessions
         service
         (lambda (connection now absolute-ms idle-ms)
           (with-write-transaction (connection)
             (revoke-session! connection id (%path-parameter request "subject_id")
                              :actor (context-subject-id context)
                              :event-id (service-identifier service now)
                              :request-id (getf request :request-id)
                              :now now :absolute-ms absolute-ms :idle-ms idle-ms))))
        (and (equal id (getf private :session-id))
             (list :set-cookie (cleared-session-cookie))))))))

(defun list-subject-api-tokens-stages (service context)
  "GET /subjects/{subject_id}/api-tokens of the administration: as LIST-SUBJECT-SESSIONS-STAGES,
with \"accounts.listSubjectApiTokens\", LIST-API-TOKENS and API-TOKEN-BODY. Never a secret."
  (%subject-list-stages
   service context "accounts.listSubjectApiTokens"
   (lambda (connection subject after limit now)
     (list-api-tokens connection subject :after after :limit limit :now now))
   #'api-token-body #'api-token-id))

(defun delete-subject-api-token-stages (service context)
  "DELETE /subjects/{subject_id}/api-tokens/{token_id} of the administration: as
DELETE-SUBJECT-SESSION-STAGES, with REVOKE-API-TOKEN!, and never a Set-Cookie."
  (declare (ignore context))
  (make-operation-stages
   :validate (%path-validator "subject_id" "token_id")
   :handler
   (lambda (context request input)
     (declare (ignore input))
     (let ((now (service-now service)))
       (%revocation-answer
        (with-pooled-connection (connection (koseki-pool service))
          (with-write-transaction (connection)
            (revoke-api-token! connection (%path-parameter request "token_id")
                               (%path-parameter request "subject_id")
                               :actor (context-subject-id context)
                               :event-id (service-identifier service now)
                               :request-id (getf request :request-id) :now now))))))))
