(in-package #:konbini.service.koseki.http)

;;;; POST /sessions (ADR 0014, "Public API"): from a request to SIGN-IN! and back.

(defun admit-sign-in! (service body client-address)
  "The budget admission, right after the parse. (values :PASS TICKET) with a ticket of
RESERVE-ATTEMPT! for the normalized login name and CLIENT-ADDRESS. Or (values :REFUSE REFUSAL):
malformed_request when BODY is no JSON object, or its login_name is no string or no name that
NORMALIZED-LOGIN-NAME takes, with nothing reserved; rate_limited with its seconds as RETRY-AFTER
when either budget is at its limit."
  (let* ((sent (and (json-object? body) (values (json-object-get body "login_name"))))
         (login-name (and (stringp sent) (normalized-login-name sent))))
    (if (null login-name)
        (values :refuse (make-refusal "malformed_request"))
        (multiple-value-bind (ticket seconds)
            (reserve-attempt! (koseki-attempt-budget service) client-address
                              :login-name login-name)
          (if ticket
              (values :pass ticket)
              (values :refuse (make-refusal "rate_limited" :retry-after seconds)))))))

(defun %sign-in-member (body name problem)
  "Two values: the member NAME of BODY and NIL, or NIL and its issue. PROBLEM, a function of a
string, answers (CODE DETAIL) for one that is refused, else NIL."
  (multiple-value-bind (value present?) (json-object-get body name)
    (let ((refused (cond ((not present?) '("required" "The member is required."))
                         ((not (stringp value)) '("not_a_string" "Must be a string."))
                         (t (funcall problem value)))))
      (if refused
          (values nil (make-validation-issue :body (first refused) (second refused)
                                             :pointer (concatenate 'string "/" name)))
          (values value nil)))))

(defun %login-name-refusal (text)
  (unless (normalized-login-name text)
    '("invalid_login_name" "Must be a login name.")))

(defun sign-in-validator ()
  "The :VALIDATE of SIGN-IN-STAGES: a function of the context, the request and the parsed body."
  (let ((members
          (make-body-validator
           '("login_name" "password")
           (lambda (context request body)
             (declare (ignore context request))
             (multiple-value-bind (login-name name-issue)
                 (%sign-in-member body "login_name" #'%login-name-refusal)
               (multiple-value-bind (password password-issue)
                   (%sign-in-member body "password" (constantly nil))
                 (if (or name-issue password-issue)
                     (values :refuse
                             (make-refusal "validation_error"
                                           :issues (remove nil (list name-issue password-issue))))
                     (values :pass (list login-name password)))))))))
    (lambda (context request body)
      (multiple-value-bind (kind value) (funcall members context request body)
        ;; the PASSWORD only now: an unknown member overrides the :PASS above, and one made there
        ;; would be left with nobody to wipe it
        (if (eq :pass kind)
            (values :pass (list (normalized-login-name (first value))
                                (make-password (second value))))
            (values kind value))))))

(defun %signed-in-response (service url-builder session credential)
  "The 201 of SESSION. CREDENTIAL is wiped once its text and its CSRF token are taken."
  (unwind-protect
       (let ((issued-at (session-issued-at session)))
         (created-response
          url-builder "/sessions/current"
          (session-body session :csrf-token (csrf-token credential))
          :headers (list :set-cookie
                         (session-cookie (credential-text credential)
                                         ;; as of its issue: the setting, whole
                                         (remaining-session-seconds
                                          issued-at issued-at
                                          (values (session-lifetimes service))))
                         :cache-control "no-store")))
    (wipe-credential! credential)))

(defun sign-in-stages (service context)
  "The operation stages of POST /sessions, of SERVICE; CONTEXT holds the application's
:URL-BUILDER.

- :BUDGET-ADMISSION is ADMIT-SIGN-IN!; :BUDGET-RELEASE settles the ticket :REFUNDED.
- :VALIDATE is MAKE-BODY-VALIDATOR's of login_name and password, both strings, else
  validation_error with an issue at the member's pointer and no value in it. A password of a wrong
  length is not refused here: SIGN-IN! judges the policy after its verification. Its value is the
  list (LOGIN-NAME PASSWORD), the first normalized and the second a PASSWORD. A password with a
  surrogate, which MAKE-PASSWORD refuses, does not get here: no string of a JSON value has one.
- :HANDLER calls SIGN-IN! with the ticket and the request's :REQUEST-ID. Signed in:
  CREATED-RESPONSE at \"/sessions/current\", the body SESSION-BODY with the CSRF token, Set-Cookie
  SESSION-COOKIE of the credential's text for REMAINING-SESSION-SECONDS, and Cache-Control
  \"no-store\", which the application adds to authenticated operations only. The credential is wiped
  once its text is made. NIL: unauthorized. HASH-CAPACITY-UNAVAILABLE: service_unavailable with
  RETRY-AFTER 1. Every other condition passes to the application.

A Cookie or an Idempotency-Key that is sent changes nothing: the application gives neither to a
handler."
  (let ((url-builder (getf context :url-builder)))
    (make-operation-stages
     :budget-admission (lambda (context request body client-address)
                         (declare (ignore context request))
                         (admit-sign-in! service body client-address))
     :budget-release (lambda (ticket)
                       (settle-attempt! (koseki-attempt-budget service) ticket :refunded))
     :validate (sign-in-validator)
     :handler (lambda (context request input ticket)
                (declare (ignore context))
                (destructuring-bind (login-name password) input
                  (handler-case (sign-in! service ticket login-name password
                                          (getf request :request-id))
                    (hash-capacity-unavailable ()
                      (make-refusal "service_unavailable" :retry-after 1))
                    (:no-error (session &optional credential)
                      (if session
                          (%signed-in-response service url-builder session credential)
                          (make-refusal "unauthorized")))))))))
