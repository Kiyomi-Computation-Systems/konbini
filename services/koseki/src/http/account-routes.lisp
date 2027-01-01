(in-package #:konbini.service.koseki.http)

;;;; The operations on accounts: /me, and the administrator's /subjects (ADR 0014, "Public API" and
;;;; "Administration API"; KAC-02, KAC-03, KAC-04). Handler factories, as in session-routes.lisp.

(defun %account-answer (account)
  "The 200 of a PATCH: ACCOUNT as it now is, with its entity tag."
  (list 200 (list :etag (account-entity-tag account)) (account-body account)))

(defun %account-retrieval (request account)
  "The 200 or the 304 of a GET of ACCOUNT."
  (retrieval-response (getf request :headers) (account-entity-tag account) '()
                      (account-body account)))

(defun %active? (account)
  "True when ACCOUNT, an ACCOUNT or NIL, is there and active."
  (and account (eq :active (account-state account))))

(defun %known-outcome (connection subject outcome deleted)
  "OUTCOME of a change of the account SUBJECT, read in the change's transaction; DELETED in the place of
:NOT-FOUND when SUBJECT has a tombstone. A deleted account has no stored revision, so that a change of its
profile or its state is :STALE, while a setup token for it is a conflict of its state (ADR 0014,
\"Accounts in every state\")."
  (if (and (eq :not-found outcome) (find-tombstone connection subject)) deleted outcome))

(defun %replace! (service connection context request subject changes)
  "REPLACE-ACCOUNT! of SUBJECT on CONNECTION, in the caller's write transaction, for the principal of
CONTEXT. The If-Match of REQUEST is held to the account as it stands in that transaction."
  (let ((now (service-now service)))
    (replace-account! connection
                      :subject subject :changes changes
                      :current? (lambda (account)
                                  (if-match? (getf request :headers) (account-entity-tag account)))
                      :actor (context-subject-id context)
                      :event-id (service-identifier service now)
                      :request-id (getf request :request-id) :now now)))

(defun own-account-stages (service context)
  "GET /me, for a session or a token: FIND-ACCOUNT of the context's subject, and RETRIEVAL-RESPONSE
with ACCOUNT-ENTITY-TAG and ACCOUNT-BODY, so 200 or 304. An account that is gone or no longer active
since the authentication: unauthorized."
  (declare (ignore context))
  (make-operation-stages
   :handler (lambda (context request input)
              (declare (ignore input))
              (let ((account (with-pooled-connection (connection (koseki-pool service))
                               (find-account connection (context-subject-id context)))))
                (if (%active? account)
                    (%account-retrieval request account)
                    (make-refusal "unauthorized"))))))

(defun update-own-account-stages (service context)
  "PATCH /me, for a session or a token, with If-Match. :VALIDATE is ACCOUNT-CHANGES-VALIDATOR of
display_name alone. In one write transaction the handler reads the account, and one that is gone or
no longer active is unauthorized, before any other answer; then REPLACE-ACCOUNT! with the subject as
actor and, as CURRENT?, IF-MATCH? of the request's headers and ACCOUNT-ENTITY-TAG:

- :UPDATED and :UNCHANGED: 200 with the new ETag and ACCOUNT-BODY; {} is :UNCHANGED;
- :STALE: OUTCOME-REFUSAL :REVISION-PRECONDITION-FAILED.

The other outcomes cannot follow: an owner changes neither a login name nor permissions, and an
account that waits for its deletion is not active. So the operation documents no 409."
  (declare (ignore context))
  (make-operation-stages
   :validate (account-changes-validator '("display_name"))
   :handler
   (lambda (context request changes)
     (let ((subject (context-subject-id context)))
       (multiple-value-bind (outcome account)
           (with-pooled-connection (connection (koseki-pool service))
             (with-write-transaction (connection)
               (if (%active? (find-account connection subject))
                   (%replace! service connection context request subject changes)
                   :unauthorized)))
         (ecase outcome
           (:unauthorized (make-refusal "unauthorized"))
           (:stale (outcome-refusal :revision-precondition-failed))
           ((:unchanged :updated) (%account-answer account))))))))

(alexandria:define-constant +state-filters+
    (append '(("deleted" . :deleted))
            (mapcar (lambda (entry) (cons (cdr entry) (car entry))) +account-state-words+))
  :test #'equal
  :documentation "Each word of the filter state and what it asks for.")

(defun %read-filter (query name read code detail)
  "Two values: what READ makes of the parameter NAME of QUERY, or NIL without one, and NIL; or NIL and
its issue, CODE with DETAIL when READ answers NIL."
  (let ((sent (remove name query :key #'car :test-not #'string=)))
    (flet ((issue (code detail) (make-validation-issue :query code detail :parameter name)))
      (cond ((endp sent) (values nil nil))
            ((rest sent)
             (values nil (issue "repeated_parameter" "The parameter may be given once.")))
            (t (let ((value (values (funcall read (cdr (first sent))))))
                 (values value (and (null value) (issue code detail)))))))))

(defun %state-filter (text)
  (cdr (assoc text +state-filters+ :test #'string=)))

(defun list-subjects-stages (service context)
  "GET /subjects of the administration. :VALIDATE reads the filters and then READ-LIST-PAGE with
their issues, in the LIST-PAGE-SCOPE of the administrator, \"accounts.listSubjects\" and the filters
that were given, normalized: a cursor of another filter is invalid_cursor.

- state: \"active\", \"disabled\", \"deletion_pending\" or \"deleted\"; another text is a query
  issue unknown_state. \"deleted\" answers what is left of deleted accounts, which are in the list
  without a state too.
- login_name: normalized and compared whole; a text that is no login name is invalid_login_name. It
  never finds a deleted account.
- one given twice: repeated_parameter. An empty one is no state and no login name.

The handler asks LIST-ACCOUNTS for one more than the limit and answers LIST-PAGE-ANSWER of
LISTED-ACCOUNT-BODY."
  (let ((key (getf context :cursor-key))
        (wall-clock (getf context :wall-clock)))
    (flet ((scope (context state login-name)
             (list-page-scope
              :subject (context-subject-id context) :operation "accounts.listSubjects"
              :filters (append (and state
                                    (list (cons "state" (car (rassoc state +state-filters+)))))
                               (and login-name (list (cons "login_name" login-name)))))))
      (make-operation-stages
       :validate
       (lambda (context request body)
         (declare (ignore body))
         (let ((query (getf request :query)))
           (multiple-value-bind (state state-issue)
               (%read-filter query "state" #'%state-filter "unknown_state"
                             "Must be the name of a state.")
             (multiple-value-bind (login-name name-issue)
                 (%read-filter query "login_name" #'normalized-login-name "invalid_login_name"
                               "Must be a login name.")
               (multiple-value-bind (outcome page)
                   (read-list-page query key (scope context state login-name)
                                   :now (funcall wall-clock)
                                   :issues (remove nil (list state-issue name-issue)))
                 (values outcome
                         (if (eq :pass outcome) (list page state login-name) page)))))))
       :handler
       (lambda (context request input)
         (declare (ignore request))
         (destructuring-bind (page state login-name) input
           (list-page-answer
            (with-pooled-connection (connection (koseki-pool service))
              (list-accounts connection :after (list-page-after page) :state state
                                        :login-name login-name
                                        :limit (1+ (page-request-limit page))))
            page key (scope context state login-name)
            #'listed-account-body #'listed-account-subject
            :now (funcall wall-clock))))))))

(defun subject-stages (service context)
  "GET /subjects/{subject_id} of the administration: a PATH-IDENTIFIER-ISSUE is validation_error; an
account in any state is RETRIEVAL-RESPONSE as in OWN-ACCOUNT-STAGES, 200 or 304; a deleted one is 200
with DELETED-ACCOUNT-BODY and no ETag, whatever the If-None-Match; a subject that Koseki never had is
not_found."
  (declare (ignore context))
  (make-operation-stages
   :validate (%path-validator "subject_id")
   :handler (lambda (context request input)
              (declare (ignore context input))
              (let ((subject (path-identifier request "subject_id")))
                (multiple-value-bind (account deleted-at)
                    (with-pooled-connection (connection (koseki-pool service))
                      ;; the account first: one that is finalized between the two reads has its
                      ;; tombstone by the second
                      (let ((account (find-account connection subject)))
                        (values account
                                (and (null account)
                                     (values (find-tombstone connection subject))))))
                  (cond (account (%account-retrieval request account))
                        (deleted-at (list 200 '() (deleted-account-body subject deleted-at)))
                        (t (make-refusal "not_found"))))))))

(defun %subject-changes-validator ()
  "The :VALIDATE of UPDATE-SUBJECT-STAGES."
  (let ((changes-of (account-changes-validator '("login_name" "display_name" "permissions"))))
    (lambda (context request body)
      (multiple-value-call #'%joined
        (%path-issues request '("subject_id"))
        (funcall changes-of context request body)))))

(defun update-subject-stages (service context)
  "PATCH /subjects/{subject_id} of the administration, with If-Match. The manifest's rules have
refused a token what a session alone may do, with 403, before anything here. :VALIDATE joins the
PATH-IDENTIFIER-ISSUE with the issues of ACCOUNT-CHANGES-VALIDATOR of login_name, display_name and
permissions. REPLACE-ACCOUNT! runs in one write transaction with the administrator as actor and
CURRENT? as in UPDATE-OWN-ACCOUNT-STAGES, asked INSIDE the transaction, so that of two patches with
one entity tag one fails:

  :NOT-FOUND            not_found
  :STALE                OUTCOME-REFUSAL :REVISION-PRECONDITION-FAILED, a deleted account too
  :STATE-CONFLICT       conflict
  :UNCHANGED, :UPDATED  200 with the ETag and ACCOUNT-BODY as they now are
  :LOGIN-NAME-CONFLICT  conflict
  :LAST-ADMIN           last_admin, the service's own code, with no extension member"
  (declare (ignore context))
  (make-operation-stages
   :validate (%subject-changes-validator)
   :handler
   (lambda (context request changes)
     (multiple-value-bind (outcome account)
         (let ((subject (path-identifier request "subject_id")))
           (with-pooled-connection (connection (koseki-pool service))
             (with-write-transaction (connection)
               (multiple-value-bind (outcome account)
                   (%replace! service connection context request subject changes)
                 (values (%known-outcome connection subject outcome :stale) account)))))
       (ecase outcome
         (:not-found (make-refusal "not_found"))
         (:stale (outcome-refusal :revision-precondition-failed))
         ((:state-conflict :login-name-conflict) (make-refusal "conflict"))
         ((:unchanged :updated) (%account-answer account))
         (:last-admin (make-refusal "last_admin")))))))
