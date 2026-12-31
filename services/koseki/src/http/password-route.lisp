(in-package #:konbini.service.koseki.http)

;;;; PUT /me/password (ADR 0014, "Public API"; PWD-07): from a request to CHANGE-PASSWORD! and back.

(defun %new-password-refusal (service text)
  "The (CODE DETAIL) of what the policy has against TEXT as a new password, or NIL."
  (let ((password (make-password text)))
    (unwind-protect
         (ecase (password-problem password (koseki-blocklist service))
           ((nil) nil)
           ((:too-short :too-long)
            '("out_of_range" "Must have 15 to 256 characters."))
           (:blocked
            '("password_blocked" "This password is known to be common. Choose another.")))
      (wipe-password! password))))

(defun password-change-validator (service)
  "The :VALIDATE of CHANGE-PASSWORD-STAGES: a function of the context, the request and the parsed
body, made with MAKE-BODY-VALIDATOR of current_password and new_password. :PASS has the list
(CURRENT NEW) of the two members as strings, not as PASSWORDs: the budget may still refuse the
request, after which nothing would wipe them. The handler makes the PASSWORDs.

Else validation_error, before the budget is asked, so a refused new password counts nothing (the
owner, MD-KOS-19), with issues at the member's pointer and no value in them: a member that is
missing (required) or no string (not_a_string); and for new_password what PASSWORD-PROBLEM has
against it with KOSEKI-BLOCKLIST, out_of_range for either length and password_blocked for the list.
The PASSWORD made to ask is wiped however that ends. A current password is never judged by the
policy here: it is verified and rejected."
  (make-body-validator
   '("current_password" "new_password")
   (lambda (context request body)
     (declare (ignore context request))
     (multiple-value-bind (current current-issue)
         (%sign-in-member body "current_password" (constantly nil))
       (multiple-value-bind (new new-issue)
           (%sign-in-member body "new_password"
                            (lambda (text) (%new-password-refusal service text)))
         (if (or current-issue new-issue)
             (values :refuse (make-refusal "validation_error"
                                           :issues (remove nil (list current-issue new-issue))))
             (values :pass (list current new))))))))

(defun admit-password-change! (service subject client-address)
  "The budget admission, after the validation: (values :PASS TICKET) or (values :REFUSE REFUSAL). It
reads the login name of the account SUBJECT on a pooled connection and calls RESERVE-ATTEMPT! with
it and CLIENT-ADDRESS, the two keys of a sign-in. For an account that is gone it reserves the
client's unit alone and passes: the handler answers unauthorized. At a limit: rate_limited with its
seconds as RETRY-AFTER, and nothing is reserved. It runs with interrupts held off: one statement, no
transaction. So it can wait for a pooled connection, up to the checkout timeout, with interrupts
held off; no product code interrupts a request thread."
  (let ((login-name (with-pooled-connection (connection (koseki-pool service))
                      (values (query-value
                               connection "SELECT login_name FROM accounts WHERE subject = ?"
                               subject)))))
    ;; the connection is back before the budget's lock is taken
    (multiple-value-bind (ticket seconds)
        (reserve-attempt! (koseki-attempt-budget service) client-address :login-name login-name)
      (if ticket
          (values :pass ticket)
          (values :refuse (make-refusal "rate_limited" :retry-after seconds))))))

(defun %call-with-passwords (current new function)
  "The values of FUNCTION, called with the PASSWORDs of the strings CURRENT and NEW. Each one that
was made is wiped on every exit, also when making the second signals."
  (let ((first (make-password current)))
    (unwind-protect
         (let ((second (make-password new)))
           (unwind-protect (funcall function first second)
             (wipe-password! second)))
      (wipe-password! first))))

(defun change-password-stages (service context)
  "The operation stages of PUT /me/password, of SERVICE, for a session, with the budget after the
validation. :VALIDATE is PASSWORD-CHANGE-VALIDATOR's; :BUDGET-ADMISSION is ADMIT-PASSWORD-CHANGE!
for the request context's subject; :BUDGET-RELEASE settles the ticket :REFUNDED.

The handler makes the two PASSWORDs and calls CHANGE-PASSWORD!, which wipes them, with the ticket,
the private value's :SESSION-ID and the request's :REQUEST-ID:

- :CHANGED: NO-CONTENT-RESPONSE with Set-Cookie CLEARED-SESSION-COOKIE; every session has ended, no
  new one is issued and no csrf_token is given;
- :UNAUTHORIZED: unauthorized, without Set-Cookie;
- :REJECTED: forbidden, without Set-Cookie;
- HASH-CAPACITY-UNAVAILABLE: service_unavailable with RETRY-AFTER 1. Every other condition passes.

An Idempotency-Key that is sent changes nothing and leaves no record or digest."
  (declare (ignore context))
  (make-operation-stages
   :private-value? t
   :validate (password-change-validator service)
   :budget-admission (lambda (context request body client-address)
                       (declare (ignore request body))
                       (admit-password-change! service (context-subject-id context)
                                               client-address))
   :budget-release (lambda (ticket)
                     (settle-attempt! (koseki-attempt-budget service) ticket :refunded))
   :handler (lambda (context request input ticket private)
              (destructuring-bind (current new) input
                (handler-case
                    (%call-with-passwords
                     current new
                     (lambda (current new)
                       (change-password! service ticket
                                         :subject (context-subject-id context)
                                         :session-id (getf private :session-id)
                                         :current current :new new
                                         :request-id (getf request :request-id))))
                  (hash-capacity-unavailable ()
                    (make-refusal "service_unavailable" :retry-after 1))
                  (:no-error (outcome)
                    (ecase outcome
                      (:changed (no-content-response
                                 :headers (list :set-cookie (cleared-session-cookie))))
                      (:unauthorized (make-refusal "unauthorized"))
                      (:rejected (make-refusal "forbidden")))))))))
