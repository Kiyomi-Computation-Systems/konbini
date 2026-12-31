(in-package #:konbini.service.koseki.http)

;;;; The API-token half of Koseki's authenticator (ADR 0004; TOK-02, TOK-06). KOSEKI-AUTHENTICATOR
;;;; has read the header and parsed the credential, writes the event of a refusal and wipes the
;;;; credential.

(defun token-answer (service credential request-id)
  "What the authenticator says of CREDENTIAL, an :API-TOKEN credential that a client sent as its
bearer: (values :PASS CONTEXT), or :REFUSE with no word of why.

AUTHENTICATE-API-TOKEN! on a pooled connection of SERVICE with KOSEKI-VERIFIER-KEYS and SERVICE-NOW.
CONTEXT is a request context of the token's subject, of kind :API-TOKEN, with the effective
permissions and REQUEST-ID. The private value is not made here: KOSEKI-AUTHENTICATOR gives every
token (:SESSION-ID NIL). The method, the Origin and an X-CSRF-Token are not looked at: a bearer is
no browser's (ADR 0004). It counts nothing, whatever the outcome: Koseki never answers 429 to a
token (ADR 0014 AC 35). It writes no event. A condition of the database passes through."
  (multiple-value-bind (outcome token)
      (with-pooled-connection (connection (koseki-pool service))
        (authenticate-api-token! connection credential
                                 :keys (koseki-verifier-keys service) :now (service-now service)))
    (ecase outcome
      (:pass (values :pass
                     (make-request-context :subject-id (api-token-subject token)
                                           :principal-kind :api-token
                                           :permissions (api-token-permissions token)
                                           :request-id request-id)))
      (:refuse :refuse))))
