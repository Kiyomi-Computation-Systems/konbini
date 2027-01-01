(in-package #:konbini.app.tests)

;;;; Exit criteria of Phase 3 that no earlier test held: the request path with Koseki (WP41).
;;;; Helpers are prefixed EXR-. Those with KS-, KSI-, KSS-, KSU-, KSA- and KSD- are of
;;;; koseki-support.lisp and of the tests of sign-in, sessions, setup tokens, accounts and states.

;;; What a token that holds admin reads

(define-test an-administrators-token-reads-the-sessions-and-the-tokens-of-another-subject
  ;; ADR 0014 AC 16, the "can still" list: "every subject's session and API-token metadata".
  ;; WATCHED: either list answering a token for its owner alone; the list of who asks in the place of
  ;; that of the subject of the path
  (ksu-call
   (lambda (application port path hana)
     (declare (ignore hana))
     (let ((token (ks-add-api-token! application path :id +ksi-yui+ :permissions '("admin"))))
       (ksd-session! application path +ksi-ren+ 1)
       (ksd-session! application path +ksi-ren+ 2)
       (ks-add-api-token! application path :subject +ksi-ren+ :id (ksd-number 3) :octet 8)
       (flet ((ids (subject list)
                (multiple-value-bind (status headers body)
                    (ks-request port :get (concatenate 'string (ksa-subject subject) list)
                                :headers token)
                  (if (eql 200 status)
                      (ksd-ids (coerce (ksi-member body "items") 'list))
                      (ksa-code status headers body)))))
         (is equal (list (ksd-number 2) (ksd-number 1)) (ids +ksi-ren+ "/sessions"))
         (is equal (list (ksd-number 3)) (ids +ksi-ren+ "/api-tokens"))
         ;; the owner has others, so neither answer was of the owner's
         (is = 1 (length (ids +ks-subject+ "/sessions")))
         (is equal (list +ksi-yui+) (ids +ks-subject+ "/api-tokens")))))))

;;; The life of a setup token

(defun exr-call-at (time function)
  "The values of FUNCTION while Koseki's clock stands at TIME."
  (sb-int:encapsulate 'konbini.service.koseki:service-now 'exr-clock
                      (lambda (next service) (declare (ignore next service)) time))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.service.koseki:service-now 'exr-clock)))

(define-test a-setup-token-lives-as-long-as-the-configuration-says
  ;; ADR 0014 AC 4, "expired after its configured life": one life shorter and one longer than the
  ;; default of 86400 s. WATCHED: a life of 86400 s whatever is configured
  (dolist (seconds '(300 604800))
    (ksu-call-hashing
     (lambda (application port events path admin hashed)
       (declare (ignore events path hashed))
       (let* ((issued (funcall (konbini.app::application-runtime-wall-clock application)))
              (end (+ issued (* 1000 seconds)))
              (text (exr-call-at issued (lambda () (ksu-text port admin)))))
         (flet ((redeemed-at (time)
                  (exr-call-at time (lambda () (values (ksu-redeem port text))))))
           ;; the end first: a refusal leaves the token as it is, so the 204 shows that nothing but
           ;; the time refused it
           (is eql 401 (redeemed-at end) "~D s: at its end" seconds)
           (is eql 204 (redeemed-at (1- end)) "~D s: just before" seconds))))
     (list (cons "koseki.password-setup.ttl-seconds" (princ-to-string seconds))))))

;;; The admission gate, filled by requests that Koseki has authenticated

(defun exr-call-counting-authentications (function)
  "Call FUNCTION with a function of no arguments that answers how often Koseki's authenticator was
asked, by an application that starts inside of it."
  (let ((calls (list 0)))
    (sb-int:encapsulate 'konbini.service.koseki.http:koseki-authenticator 'exr-count
                        (lambda (next service)
                          (let ((authenticator (funcall next service)))
                            (lambda (credentials)
                              (sb-ext:atomic-incf (car calls))
                              (funcall authenticator credentials)))))
    (unwind-protect (funcall function (lambda () (car calls)))
      (sb-int:unencapsulate 'konbini.service.koseki.http:koseki-authenticator 'exr-count))))

(defun exr-call-holding (function)
  "Call FUNCTION with two semaphores: each call of VAULT's handler, of an application that starts
inside of it, signals the first and then waits for the second."
  (let ((arrived (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore)))
    (sb-int:encapsulate 'ks-caller 'exr-hold
                        (lambda (next &rest arguments)
                          (sb-thread:signal-semaphore arrived)
                          (ksi-reached? release)
                          (apply next arguments)))
    (unwind-protect (funcall function arrived release)
      (sb-int:unencapsulate 'ks-caller 'exr-hold))))

(define-test requests-that-koseki-let-in-fill-the-gate-from-inside-their-handlers
  ;; ADR 0007 AC 43 with real authentication: a session and an API token, each held in a handler.
  ;; WATCHED: the full gate admits; the authenticator asked before the gate; the place given back
  ;; once a request is authenticated; /health counted by the gate
  (exr-call-counting-authentications
   (lambda (authentications)
     (exr-call-holding
      (lambda (arrived release)
        (ks-call-with-application
         (lambda (application port events path)
           (let* ((session (ks-cookie-header (ks-add-session! application path)))
                  (token (first (ks-add-api-token! application path)))
                  (bad (list (kss-cookie (kss-another-text :session 8))
                             (cons "Authorization"
                                   (concatenate 'string "Bearer "
                                                (kss-another-text :api-token 8))))))
             (flet ((answer (&rest headers)
                      (multiple-value-bind (status answered body)
                          (apply #'au-send port :get "/api/v1/vault/caller" headers)
                        (list status (ksi-header answered "retry-after") (bd-member body "code"))))
                    (held (header)
                      (dp-safe-thread (lambda ()
                                        (multiple-value-list
                                         (au-send port :get "/api/v1/vault/caller" header)))
                                      "held in a handler")))
               (let ((threads (list (held session) (held token))))
                 (unwind-protect
                      (progn
                        (true (ksi-reached? arrived 2) "both are in the handler")
                        (is = 2 (application-in-flight application))
                        (is = 2 (funcall authentications))
                        ;; who would be let in, who would be 401 and who sends nothing
                        (dolist (headers (list (list session) (list token) (list (first bad))
                                               (list (second bad)) '()))
                          (is equal '(503 "1" "service_unavailable") (apply #'answer headers)))
                        (is = 2 (funcall authentications))
                        (is equal '() (bz-events-of events "authentication_refused"))
                        (dolist (target '("/health" "/health/ready" "/openapi.json"))
                          (is eql 200 (hc-get port target) target))
                        (is = 2 (application-in-flight application)))
                   ;; for later calls too
                   (sb-thread:signal-semaphore release 100))
                 (dolist (thread threads)
                   (destructuring-bind (status headers body) (sb-thread:join-thread thread)
                     (declare (ignore headers))
                     (is eql 200 status)
                     (is equal +ks-subject+ (bd-member body "subject_id")))))
               ;; with a place free the same credentials are asked about, and refused
               (dolist (header bad)
                 (is equal '(401 nil "unauthorized") (answer header)))
               (is = 4 (funcall authentications))
               (is = 2 (length (bz-events-of events "authentication_refused"))))))
         '(("application.request.max-in-flight" . "2"))))))))
