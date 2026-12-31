(in-package #:konbini.service.koseki.http)

;;;; The representation ApiToken of the wire (ADR 0014, "Public API"), and what a client sends to
;;;; make one. Pure.

(alexandria:define-constant +api-token-state-words+
    '((:active . "active") (:expired . "expired") (:revoked . "revoked"))
  :test #'equal
  :documentation "Each value of API-TOKEN-STATE and its word on the wire.")

(defun %optional-time (time)
  "TIME, Unix milliseconds or NIL, as a JSON value."
  (if time (format-wire-timestamp time) :null))

(defun %api-token-members (token)
  "The members of TOKEN that never change, as (NAME . VALUE) conses in the order of the wire."
  (%require-unprinted token 'api-token)
  (list (cons "id" (api-token-id token))
        (cons "label" (or (api-token-label token) :null))
        (cons "permissions"
              (json-array-from-list
               (mapcar (lambda (permission) (cdr (assoc permission +stored-permissions+)))
                       (api-token-permissions token))))
        (cons "created_at" (format-wire-timestamp (api-token-issued-at token)))
        (cons "expires_at" (%optional-time (api-token-expires-at token)))
        (cons "key_generation" (api-token-generation token))))

(defun api-token-metadata (token)
  "The JSON object of what never changes of TOKEN, an API-TOKEN, in this order, and no other member:

  id              its UUIDv7
  label           its label, or null
  permissions     an array of the stored texts of its fixed grant, sorted: not what is left of it
                  now
  created_at      its issue time, RFC 3339 in UTC with milliseconds (FORMAT-WIRE-TIMESTAMP)
  expires_at      likewise, or null for never
  key_generation  the label of its verifier key

It is the \"safe metadata\" of ADR 0014 that a retry is given: no secret, no verifier, no subject,
and neither state nor last_used_at, which would be old by then. A TOKEN that is none is a TYPE-ERROR
that does not hold it."
  (json-object-from-alist (%api-token-members token)))

(defun api-token-body (token now &key text)
  "The JSON object ApiToken of TOKEN, an API-TOKEN, at NOW, in this order, and no other member:

  id              as in API-TOKEN-METADATA, and so label, permissions, created_at, expires_at and
                  key_generation in their places
  token           TEXT, and only when it is given: in the one 201 that shows it
  label, permissions, created_at
  last_used_at    a time, or null for a token that was never used
  expires_at, key_generation
  state           \"active\", \"expired\" or \"revoked\": the word of API-TOKEN-STATE at NOW

The same under /api-tokens and under the administration. It says no revocation time."
  ;; not left to JSON-OBJECT-FROM-ALIST: its report prints a value it refuses
  (%require-unprinted text '(or null string))
  (unless (or (null text) (konbini.lib.json:json-value? text))
    (error 'type-error :datum :redacted :expected-type 'string))
  (%require-unprinted now 'integer)
  (destructuring-bind (id label permissions created-at expires-at key-generation)
      (%api-token-members token)
    (json-object-from-alist
     `(,id
       ,@(and text (list (cons "token" text)))
       ,label ,permissions ,created-at
       ("last_used_at" . ,(%optional-time (api-token-last-used-at token)))
       ,expires-at ,key-generation
       ("state" . ,(cdr (assoc (api-token-state (api-token-expires-at token)
                                                (api-token-revoked-at token) now)
                               +api-token-state-words+)))))))

;;; What a client sends. A reader is as in account-input.lisp: the value and its issues

(defun %read-label (value)
  (if (eq :null value)
      (values nil '())
      (%read-name "label" value #'normalized-display-name "invalid_label" "Must be a label.")))

(defun %timestamp-of (text)
  "The instant that TEXT, a string, spells, or NIL."
  (handler-case (parse-wire-timestamp text)
    (wire-timestamp-malformed () nil)))

(defun %read-expiry (value)
  (if (eq :null value)
      (values nil '())
      (%read-name "expires_at" value #'%timestamp-of "invalid_timestamp"
                  "Must be an RFC 3339 timestamp.")))

(defun api-token-creation-validator ()
  "The :VALIDATE of CREATE-API-TOKEN-STAGES: a function of the context, the request and the parsed
body, made with MAKE-BODY-VALIDATOR of label, permissions and expires_at. :PASS has a property list
of :LABEL, a normalized text or NIL, :PERMISSIONS, keywords in the order of +STORED-PERMISSIONS+,
and :EXPIRES-AT, Unix milliseconds or NIL.

Else validation_error with an issue for each fault, at the member's pointer and with no value in it:

  label        optional; null is none. No string: not_a_string; one that NORMALIZED-DISPLAY-NAME
               refuses: invalid_label (the owner's answer 3A)
  permissions  required (issue required); [] is good. The issues are those of %READ-PERMISSIONS
  expires_at   optional; null is never. No string: not_a_string; one that PARSE-WIRE-TIMESTAMP
               refuses: invalid_timestamp

Whether the caller holds the permissions and whether the expiry is in the future is not asked here:
that needs stored state and the clock, and a retry sent after the expiry must reach the gate."
  (make-body-validator
   '("label" "permissions" "expires_at")
   (lambda (context request body)
     (declare (ignore context request))
     (multiple-value-bind (label label-issues)
         (%read-label (or (json-object-get body "label") :null))
       (multiple-value-bind (sent present?) (json-object-get body "permissions")
         (multiple-value-bind (permissions permission-issues)
             (if present?
                 (%read-permissions sent)
                 (values nil (list (%body-issue "required" "The member is required."
                                                "permissions"))))
           (multiple-value-bind (expires-at expiry-issues)
               (%read-expiry (or (json-object-get body "expires_at") :null))
             (let ((issues (append label-issues permission-issues expiry-issues)))
               (if issues
                   (values :refuse (make-refusal "validation_error" :issues issues))
                   (values :pass (list :label label :permissions permissions
                                       :expires-at expires-at)))))))))))
