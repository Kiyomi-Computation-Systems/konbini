(in-package #:konbini.service.koseki.http)

;;;; What the operations that take an Idempotency-Key have in common: the gate, and an answer as a
;;;; stored response and back (ADR 0003, "Idempotency and retries"; ADR 0014, "Idempotency and
;;;; retries"; ADR 0012 on secrets). The transaction is CALL-WITH-KEYED-TRANSACTION's.
;;;;
;;;; An operation that hands out a secret stores NOT-REPLAYABLE-RESPONSE and never STORED-ANSWER:
;;;; the body of its 201 comes near neither (FL-KOS-SECRET-01).

(defun %stored-json (status headers body)
  "The STORED-RESPONSE of STATUS, HEADERS and BODY, a JSON value."
  (make-stored-response status headers
                        :media-type "application/json"
                        :body (coerce (sb-ext:string-to-octets (write-json body)
                                                               :external-format :utf-8)
                                      '(simple-array (unsigned-byte 8) (*)))))

(defun %answer? (value)
  "True when VALUE is a proper list of three elements."
  (and (consp value)
       (consp (rest value))
       (consp (cddr value))
       (null (cdddr value))))

(defun stored-answer (answer)
  "The STORED-RESPONSE of ANSWER, a handler's (STATUS HEADERS BODY) with a JSON body and no secret:
a retry is answered with the same. An ANSWER of another shape is a TYPE-ERROR that does not hold
it."
  (%require-unprinted answer '(satisfies %answer?))
  (destructuring-bind (status headers body) answer
    (%stored-json status headers body)))

(defun %not-replayable-members (metadata)
  "The extension members of credential_secret_not_replayable for METADATA, the JSON object of what
is safe to say of the credential that was made: (NAME . VALUE) conses. THE ONE PLACE OF THIS CHOICE,
which is still open with the owner (question 2 of the batch's plan): one member, credential, that
holds them all. The example and the schema accounts.CredentialMember in openapi.yaml have to agree."
  (list (cons "credential" metadata)))

(defun %metadata? (value)
  "True when VALUE is a JSON object without the member that holds a secret in a 201."
  (and (json-object? value)
       (not (nth-value 1 (json-object-get value "token")))))

(defun not-replayable-response (metadata)
  "The STORED-RESPONSE of an operation that has handed out a secret, which is no answer it sent: the
409 that a retry gets, with METADATA, the JSON object of SETUP-TOKEN-METADATA or
API-TOKEN-METADATA. The body of the 201 is no METADATA: an object with the member token is a
TYPE-ERROR that does not hold it."
  (%require-unprinted metadata '(satisfies %metadata?))
  (%stored-json 409 '() (json-object-from-alist (%not-replayable-members metadata))))

(defun replayed-answer (stored)
  "What a handler answers for STORED, a STORED-RESPONSE of this file: the answer of STORED-ANSWER;
or for that of NOT-REPLAYABLE-RESPONSE the refusal credential_secret_not_replayable with its
members, whose Problem then carries the request identifier of the retry and not of the first
request."
  (let ((status (stored-response-status stored))
        (body (parse-json (stored-response-body stored))))
    (if (= 409 status)
        (make-refusal "credential_secret_not_replayable" :members (json-object-members body))
        (list status (stored-response-headers stored) body))))

(defun record-answer (found stored)
  "What a handler answers when a look at the records said FOUND and STORED, the two values of
CALL-WITH-KEYED-TRANSACTION: REPLAYED-ANSWER for :REPLAY, the refusal idempotency_key_reused for
:IDEMPOTENCY-KEY-REUSED, and NIL for anything else, the operation's own answer."
  (case found
    (:replay (replayed-answer stored))
    (:idempotency-key-reused (outcome-refusal :idempotency-key-reused))))

(defun koseki-gate (service operation)
  "The :IDEMPOTENCY-GATE of OPERATION, its operation identifier: a function that names the record of
the request by the principal's subject, the method, the path, OPERATION and the key, digests the
body and the query as they were sent, and looks for the record at SERVICE-NOW. It passes the
KEYED-REQUEST for the handler, or answers RECORD-ANSWER. It is asked for a request with a key only,
after the authentication and the validation."
  (lambda (context request input octets key)
    (declare (ignore input))
    (let ((keyed (make-keyed-request
                  (make-record-name :subject (context-subject-id context)
                                    :method (getf request :method)
                                    :path (getf request :path)
                                    :operation operation
                                    :key key)
                  :body octets :query (getf request :query-string))))
      (let ((answer (multiple-value-call #'record-answer
                      (look-up-keyed-request service keyed (service-now service)))))
        (cond ((null answer) (values :pass keyed))
              ((refusal? answer) (values :refuse answer))
              (t (values :replay answer)))))))
