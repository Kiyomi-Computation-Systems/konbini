;;;; The authenticator of the fixture (Phase 3 plan, WP9): one session cookie and
;;;; one bearer token, looked up in the service's own database. It stands in for
;;;; Koseki's, which keeps verifiers and compares in constant time (WP23, WP24).

(in-package #:konbini.service.fake-koseki.http)

(defun %text-after (prefix text)
  "What follows PREFIX in TEXT, a string or NIL, or NIL when TEXT does not begin
with it."
  (and text
       (alexandria:starts-with-subseq prefix text)
       (subseq text (length prefix))))

(defun %presented (credentials)
  "Two values, the kind and the text of the credential in CREDENTIALS, or NIL. An
Authorization comes before a Cookie."
  (let ((token (%text-after "Bearer " (getf credentials :authorization))))
    (if token
        (values :api-token token)
        (let ((session (%text-after "__Host-konbini_session=" (getf credentials :cookie))))
          (and session (values :session session))))))

(defun fake-koseki-authenticator (service)
  "The authenticator of SERVICE, a started FAKE-KOSEKI, as the application's
service specification asks for it. It passes the request context of the credential
and, for a session, the private value (:CSRF-TOKEN TOKEN); it refuses an unknown
credential with unauthorized, and a session on an unsafe method without its CSRF
token with forbidden."
  (check-type service fake-koseki)
  (lambda (credentials)
    (multiple-value-bind (kind secret) (%presented credentials)
      (let ((found (and kind (find-credential service kind secret))))
        (if (null found)
            (values :refuse (make-refusal "unauthorized"))
            (destructuring-bind (subject-id admin? csrf-token) found
              (if (and (eq kind :session)
                       (not (member (getf credentials :method) '(:get :head)))
                       (not (equal csrf-token (getf credentials :x-csrf-token))))
                  (values :refuse (make-refusal "forbidden"))
                  (values :pass
                          (make-request-context :subject-id subject-id
                                                :principal-kind kind
                                                :permissions (if admin? '(:admin) '())
                                                :request-id (getf credentials :request-id))
                          (and (eq kind :session)
                               (list :csrf-token csrf-token))))))))))
