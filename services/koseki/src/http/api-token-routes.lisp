(in-package #:konbini.service.koseki.http)

;;;; The operations on the caller's own API tokens (ADR 0014, "Public API"; TOK-01, TOK-03, TOK-04,
;;;; TOK-08). Handler factories, as in session-routes.lisp. An ApiToken has no ETag: no operation
;;;; takes an If-Match for one.

(defun %token-identifier-validator ()
  "The :VALIDATE of an operation on one token: :PASS has the identifier of its path."
  (lambda (context request body)
    (declare (ignore context body))
    (let ((issue (path-identifier-issue request "token_id")))
      (if issue
          (values :refuse (make-refusal "validation_error" :issues (list issue)))
          (values :pass (cdr (assoc "token_id" (getf request :path-parameters)
                                    :test #'string=)))))))

(defun %issued-token-answer (service url-builder keyed issue refusal)
  "What the handler of CREATE-API-TOKEN-STAGES or ROTATE-API-TOKEN-STAGES answers. ISSUE, a function
of a connection in the write transaction, a new credential and a property list of the arguments that
CREATE-API-TOKEN! and ROTATE-API-TOKEN! share, answers as they do; REFUSAL makes the refusal of a
keyword of theirs. KEYED is what the gate passed. The credential is wiped however this ends."
  (let* ((now (service-now service))
         (credential (new-credential service :api-token now)))
    (unwind-protect
         (multiple-value-bind (absolute-ms idle-ms) (session-lifetimes service)
           (multiple-value-bind (answer stored)
               (call-with-keyed-transaction
                service keyed now
                (lambda (connection)
                  (let ((answer (funcall issue connection credential
                                         (list :keys (koseki-verifier-keys service)
                                               :event-id (service-identifier service now)
                                               :now now :absolute-ms absolute-ms
                                               :idle-ms idle-ms))))
                    ;; the record is made of the metadata, and no body with the secret is near it
                    (values answer
                            (and (typep answer 'api-token)
                                 (not-replayable-response (api-token-metadata answer)))))))
             (if (typep answer 'api-token)
                 (created-response url-builder
                                   (concatenate 'string "/api-tokens/" (api-token-id answer))
                                   (api-token-body answer now :text (credential-text credential)))
                 (or (record-answer answer stored) (funcall refusal answer)))))
      (wipe-credential! credential))))

(defun list-api-tokens-stages (service context)
  "GET /api-tokens, for a session or a token. As LIST-SESSIONS-STAGES, with the operation
\"accounts.listApiTokens\", LIST-API-TOKENS and API-TOKEN-BODY: the live tokens, newest first, and
never a secret."
  (let ((cursor-key (getf context :cursor-key))
        (wall-clock (getf context :wall-clock)))
    (flet ((scope (context)
             (list-page-scope :subject (context-subject-id context)
                              :operation "accounts.listApiTokens")))
      (make-operation-stages
       :validate (lambda (context request body)
                   (declare (ignore body))
                   (read-list-page (getf request :query) cursor-key (scope context)
                                   :now (funcall wall-clock)))
       :handler (lambda (context request page)
                  (declare (ignore request))
                  (let ((now (service-now service)))
                    (list-page-answer
                     (with-pooled-connection (connection (koseki-pool service))
                       (list-api-tokens connection (context-subject-id context)
                                        :after (list-page-after page)
                                        :limit (1+ (page-request-limit page)) :now now))
                     page cursor-key (scope context)
                     (lambda (token) (api-token-body token now)) #'api-token-id
                     :now (funcall wall-clock))))))))

(defun create-api-token-stages (service context)
  "POST /api-tokens, for a session, with an Idempotency-Key. :VALIDATE is
API-TOKEN-CREATION-VALIDATOR's and the gate KOSEKI-GATE of \"accounts.createApiToken\". The handler
makes the credential with NEW-CREDENTIAL of :API-TOKEN at one reading of SERVICE-NOW and calls
CREATE-API-TOKEN! with it, the private value's :SESSION-ID, API-TOKEN-MAXIMUM and SESSION-LIFETIMES,
inside CALL-WITH-KEYED-TRANSACTION at the same time:

- an API-TOKEN: CREATED-RESPONSE at \"/api-tokens/ID\" with API-TOKEN-BODY and the credential's
  text. What is stored for the key is NOT-REPLAYABLE-RESPONSE of API-TOKEN-METADATA;
- :UNAUTHORIZED: unauthorized, without Set-Cookie (the owner's answer 12A);
- :PERMISSION-NOT-HELD: validation_error, the issue permission_not_held at \"/permissions\";
- :EXPIRY-NOT-IN-FUTURE: validation_error, the issue not_in_future at \"/expires_at\";
- :LIMIT-REACHED: api_token_limit_reached, the service's own code, with no extension member;
- what the second look found: RECORD-ANSWER.

A retry is 409 credential_secret_not_replayable and makes no token, also once the token has expired
or the caller has lost the permission. The credential is wiped however this ends."
  (let ((url-builder (getf context :url-builder)))
    (flet ((invalid (pointer code detail)
             (make-refusal "validation_error"
                           :issues (list (make-validation-issue :body code detail
                                                                :pointer pointer)))))
      (make-operation-stages
       :private-value? t
       :validate (api-token-creation-validator)
       :idempotency-gate (koseki-gate service "accounts.createApiToken")
       :handler
       (lambda (context request input keyed private)
         (%issued-token-answer
          service url-builder keyed
          (lambda (connection credential shared)
            (apply #'create-api-token! connection credential
                   :session-id (getf private :session-id) :subject (context-subject-id context)
                   :request-id (getf request :request-id) :maximum (api-token-maximum service)
                   (append input shared)))
          (lambda (outcome)
            (ecase outcome
              (:unauthorized (make-refusal "unauthorized"))
              (:permission-not-held
               (invalid "/permissions" "permission_not_held"
                        "Must be permissions that the account holds."))
              (:expiry-not-in-future
               (invalid "/expires_at" "not_in_future" "Must be in the future."))
              (:limit-reached (make-refusal "api_token_limit_reached"))))))))))

(defun api-token-stages (service context)
  "GET /api-tokens/{token_id}, for a session or a token. :VALIDATE refuses a PATH-IDENTIFIER-ISSUE
of \"token_id\" with validation_error. FIND-API-TOKEN of the caller: 200 with API-TOKEN-BODY, an
ended token too, with its state (the owner's answer 4A); not_found for one that is absent or another
subject's."
  (declare (ignore context))
  (make-operation-stages
   :validate (%token-identifier-validator)
   :handler (lambda (context request id)
              (declare (ignore request))
              (let ((token (with-pooled-connection (connection (koseki-pool service))
                             (find-api-token connection id (context-subject-id context)))))
                (if token
                    (list 200 '() (api-token-body token (service-now service)))
                    (make-refusal "not_found"))))))

(defun rotate-api-token-stages (service context)
  "POST /api-tokens/{token_id}/rotation, for a session, with no body and with an Idempotency-Key.
:VALIDATE as in API-TOKEN-STAGES; the gate is KOSEKI-GATE of \"accounts.rotateApiToken\".
ROTATE-API-TOKEN! runs as CREATE-API-TOKEN! does in CREATE-API-TOKEN-STAGES:

- an API-TOKEN: CREATED-RESPONSE at \"/api-tokens/ID\" of the new token, with API-TOKEN-BODY and the
  new text, and NOT-REPLAYABLE-RESPONSE of the new token's API-TOKEN-METADATA stored for the key;
- :UNAUTHORIZED: unauthorized, without Set-Cookie;
- :NOT-FOUND: not_found;
- :NOT-EFFECTIVE: conflict;
- what the second look found: RECORD-ANSWER.

A retry with the key finds the record before the old token, which is revoked by then: 409
credential_secret_not_replayable, and not conflict. The credential is wiped however this ends."
  (let ((url-builder (getf context :url-builder)))
    (make-operation-stages
     :private-value? t
     :validate (%token-identifier-validator)
     :idempotency-gate (koseki-gate service "accounts.rotateApiToken")
     :handler
     (lambda (context request id keyed private)
       (%issued-token-answer
        service url-builder keyed
        (lambda (connection credential shared)
          (apply #'rotate-api-token! connection credential
                 :id id :session-id (getf private :session-id)
                 :subject (context-subject-id context) :request-id (getf request :request-id)
                 shared))
        (lambda (outcome)
          (make-refusal (ecase outcome
                          (:unauthorized "unauthorized")
                          (:not-found "not_found")
                          (:not-effective "conflict")))))))))

(defun delete-api-token-stages (service context)
  "DELETE /api-tokens/{token_id}, for a session. :VALIDATE as in API-TOKEN-STAGES. REVOKE-API-TOKEN!
in one write transaction, the subject as actor: :REVOKED and :UNCHANGED are NO-CONTENT-RESPONSE, and
:NOT-FOUND is not_found, the same for an absent token and for another subject's."
  (declare (ignore context))
  (make-operation-stages
   :validate (%token-identifier-validator)
   :handler (lambda (context request id)
              (let ((subject (context-subject-id context))
                    (now (service-now service)))
                (ecase (with-pooled-connection (connection (koseki-pool service))
                         (with-write-transaction (connection)
                           (revoke-api-token! connection id subject
                                              :actor subject
                                              :event-id (service-identifier service now)
                                              :request-id (getf request :request-id) :now now)))
                  ((:revoked :unchanged) (no-content-response))
                  (:not-found (make-refusal "not_found")))))))
