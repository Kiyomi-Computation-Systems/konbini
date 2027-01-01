(in-package #:konbini.service.koseki.http)

;;;; The deletions of the administration (ADR 0014, "Administration API"; KAC-07, KAC-10, DEL-06).
;;;; Handler factories, as in account-routes.lisp. The manifest has refused a token the first of them,
;;;; with 403, before anything here.

(defun %deletion-accepted (url-builder operation)
  "The 202 that names OPERATION, in its body and by its path."
  (list 202
        (list :location (funcall url-builder (concatenate 'string "/deletion-operations/" operation)))
        (deletion-accepted-body operation)))

(defun %answer-request! (service url-builder connection context request subject now)
  "REQUEST-DELETION! of SUBJECT on CONNECTION at NOW: the three values that CALL-WITH-KEYED-TRANSACTION
takes."
  (multiple-value-bind (outcome operation)
      (request-deletion! connection
                         :subject subject :participants (service-deletion-participants service)
                         :actor (context-subject-id context)
                         :operation (service-identifier service now)
                         :event-id (service-identifier service now)
                         :request-id (getf request :request-id) :now now)
    (ecase outcome
      ((:accepted :existing-operation)
       (let ((answer (%deletion-accepted url-builder operation)))
         (values answer (stored-answer answer)
                 ;; a deleted account has no row that the record could be about
                 (and (find-account connection subject) subject))))
      (:not-found (make-refusal "not_found"))
      (:last-admin (make-refusal "last_admin")))))

(defun %signing-out (answer)
  "ANSWER, a handler's, with the Set-Cookie that clears the session's cookie."
  (destructuring-bind (status headers body) answer
    (list status (append headers (list :set-cookie (cleared-session-cookie))) body)))

(defun request-deletion-stages (service context)
  "POST /subjects/{subject_id}/deletion, for a session, with no body and with an Idempotency-Key. :VALIDATE
refuses a PATH-IDENTIFIER-ISSUE of \"subject_id\" with validation_error. The gate is KOSEKI-GATE of
\"accounts.requestDeletion\".

The handler calls REQUEST-DELETION! with a new operation identifier, the participants of the running build
\(SERVICE-DELETION-PARTICIPANTS) and the administrator as actor, inside CALL-WITH-KEYED-TRANSACTION at one
reading of SERVICE-NOW:

- :ACCEPTED and :EXISTING-OPERATION alike: 202 with DELETION-ACCEPTED-BODY and Location, the path of
  \"/deletion-operations/ID\" that the application's URL builder gives. What is stored for the key is
  STORED-ANSWER of it, about the subject, which the record's path names; about nobody when the subject has
  no account row, which is a deleted one. An administrator who deletes their own account has ended their
  session: that 202 has Set-Cookie CLEARED-SESSION-COOKIE besides, and the stored answer has none;
- :NOT-FOUND: not_found;
- :LAST-ADMIN: last_admin;
- what the second look found: RECORD-ANSWER.

A retry with the key gets the first 202 whatever the operation has become; after the finalization, which
removes the record, it runs as KAC-10 and gets the same 202."
  (let ((url-builder (getf context :url-builder)))
    (make-operation-stages
     :validate (%path-identifier-validator "subject_id")
     :idempotency-gate (koseki-gate service "accounts.requestDeletion")
     :handler
     (lambda (context request subject keyed)
       (let ((now (service-now service)))
         (multiple-value-bind (answer stored)
             (call-with-keyed-transaction
              service keyed now
              (lambda (connection)
                (%answer-request! service url-builder connection context request subject now)))
           (cond ((record-answer answer stored))
                 ((and (consp answer) (string= subject (context-subject-id context)))
                  (%signing-out answer))
                 (t answer))))))))

(defun %deletion-state-filter (text)
  (car (rassoc text +deletion-state-texts+ :test #'string=)))

(defun list-deletion-operations-stages (service context)
  "GET /deletion-operations, for a session or a token of an administrator. :VALIDATE reads the filter with
%READ-FILTER and then READ-LIST-PAGE with its issue, in the LIST-PAGE-SCOPE of the administrator,
\"accounts.listDeletionOperations\" and the filter that was given: a cursor of another filter is
invalid_cursor.

- state: a text of +DELETION-STATE-TEXTS+; else the query issue unknown_state. Given twice:
  repeated_parameter.

The handler asks LIST-DELETION-OPERATIONS for one more than the limit and answers LIST-PAGE-ANSWER of
DELETION-OPERATION-BODY."
  (let ((key (getf context :cursor-key))
        (wall-clock (getf context :wall-clock)))
    (flet ((scope (context state)
             (list-page-scope
              :subject (context-subject-id context) :operation "accounts.listDeletionOperations"
              :filters (and state
                            (list (cons "state" (cdr (assoc state +deletion-state-texts+))))))))
      (make-operation-stages
       :validate
       (lambda (context request body)
         (declare (ignore body))
         (let ((query (getf request :query)))
           (multiple-value-bind (state issue)
               (%read-filter query "state" #'%deletion-state-filter "unknown_state"
                             "Must be the name of a state.")
             (multiple-value-bind (outcome page)
                 (read-list-page query key (scope context state)
                                 :now (funcall wall-clock) :issues (and issue (list issue)))
               (values outcome (if (eq :pass outcome) (list page state) page))))))
       :handler
       (lambda (context request input)
         (declare (ignore request))
         (destructuring-bind (page state) input
           (list-page-answer
            (with-pooled-connection (connection (koseki-pool service))
              (list-deletion-operations connection
                                        :after (list-page-after page) :state state
                                        :limit (1+ (page-request-limit page))))
            page key (scope context state) #'deletion-operation-body #'deletion-operation-id
            :now (funcall wall-clock))))))))

(defun deletion-operation-stages (service context)
  "GET /deletion-operations/{operation_id}, for a session or a token of an administrator. :VALIDATE refuses a
PATH-IDENTIFIER-ISSUE of \"operation_id\" with validation_error. 200 with DELETION-OPERATION-BODY of
FIND-DELETION-OPERATION and no ETag, or not_found. A completed one is read as any other."
  (declare (ignore context))
  (make-operation-stages
   :validate (%path-identifier-validator "operation_id")
   :handler (lambda (context request id)
              (declare (ignore context request))
              (let ((operation (with-pooled-connection (connection (koseki-pool service))
                                 (find-deletion-operation connection id))))
                (if operation
                    (list 200 '() (deletion-operation-body operation))
                    (make-refusal "not_found"))))))

(defun %answer-resumption! (service url-builder connection context request operation now)
  "RESUME-DELETION! of OPERATION on CONNECTION at NOW: the three values that CALL-WITH-KEYED-TRANSACTION
takes."
  (ecase (resume-deletion! connection :operation operation
                                      :actor (context-subject-id context)
                                      :event-id (service-identifier service now)
                                      :request-id (getf request :request-id) :now now)
    (:resumed
     (let ((answer (%deletion-accepted url-builder operation)))
       (values answer (stored-answer answer)
               (deletion-operation-subject (find-deletion-operation connection operation)))))
    (:not-found (make-refusal "not_found"))
    (:not-blocked (make-refusal "conflict"))))

(defun resume-deletion-stages (service context)
  "POST /deletion-operations/{operation_id}/resumption, for a session or a token of an administrator, with
no body and with an Idempotency-Key. :VALIDATE refuses a PATH-IDENTIFIER-ISSUE of \"operation_id\" with
validation_error. The gate is KOSEKI-GATE of \"accounts.resumeDeletion\".

The handler calls RESUME-DELETION! with the administrator as actor, inside CALL-WITH-KEYED-TRANSACTION at one
reading of SERVICE-NOW:

- :RESUMED: 202 with DELETION-ACCEPTED-BODY and the Location of the operation. What is stored for the key is
  STORED-ANSWER of it, about the account of the operation, which is there: a blocked one is not completed;
- :NOT-FOUND: not_found;
- :NOT-BLOCKED: conflict;
- what the second look found: RECORD-ANSWER. A retry gets the first 202 whatever became of the operation
  (ADR 0014 AC 41)."
  (let ((url-builder (getf context :url-builder)))
    (make-operation-stages
     :validate (%path-identifier-validator "operation_id")
     :idempotency-gate (koseki-gate service "accounts.resumeDeletion")
     :handler
     (lambda (context request operation keyed)
       (let ((now (service-now service)))
         (multiple-value-bind (answer stored)
             (call-with-keyed-transaction
              service keyed now
              (lambda (connection)
                (%answer-resumption! service url-builder connection context request operation now)))
           (or (record-answer answer stored) answer)))))))
