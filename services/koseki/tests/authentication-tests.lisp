(in-package #:konbini.service.koseki.tests)

;;;; Koseki's authenticator, called as the application calls it. The helpers are prefixed
;;;; AUTHENTICATION-.

(defun authentication-of (service &rest credentials)
  "The outcome of the authenticator of SERVICE for CREDENTIALS and, for a refusal, its code."
  (multiple-value-bind (outcome value private)
      (funcall (koseki-authenticator service)
               (append credentials (list :method :get :request-id +store-request-id+
                                         :client-address "192.0.2.1")))
    (if (eq :refuse outcome)
        (list outcome (konbini.lib.http:refusal-code value))
        (list outcome (konbini.lib.identity:context-subject-id value) private))))

(define-test the-authenticator-of-what-is-no-service-is-refused-at-once-and-says-no-value
  ;; the application takes the authenticator at the start, not at the first request. WATCHED: the
  ;; argument not checked
  (dolist (other (list nil "canary-argument"))
    (let ((condition (handler-case (progn (koseki-authenticator other) nil)
                       (type-error (condition) condition))))
      (true condition)
      (when condition
        (is eq :redacted (type-error-datum condition))
        (false (search "canary" (princ-to-string condition)))))))

(define-test an-unsafe-request-without-its-csrf-token-is-forbidden-and-touches-nothing
  ;; WATCHED: skip the check when the header is absent (the plan's second watched failure of WP23)
  (with-database (path)
    (with-started-service (service ledger path)
      (let* ((credential (store-credential))
             (cookie (concatenate 'string "__Host-konbini_session=" (credential-text credential)))
             (issued-at (- +store-now+ 60001)))
        (with-connection (connection path)
          (store-account! connection)
          (store-session! connection (koseki-verifier-keys service) credential
                          :issued-at issued-at)
          (is equal '(:refuse "forbidden") (authentication-of service :method :post :cookie cookie))
          (is equal '(:refuse "forbidden")
              (authentication-of service :method :post :cookie cookie :x-csrf-token "another"))
          (is equal (list issued-at issued-at nil) (store-session-times connection))
          (is equal (list :pass +store-subject+
                          (list :session-id (credential-id credential)
                                :csrf-token (csrf-token credential)))
              (authentication-of service :method :post :cookie cookie
                                         :x-csrf-token (csrf-token credential)))
          ;; decision 23: a bad bearer never falls back to the cookie
          (is equal '(:refuse "unauthorized")
              (authentication-of service :authorization "Bearer x" :cookie cookie)))))))

(defun authentication-cookie (text)
  "The Cookie header of a client whose session cookie is TEXT."
  (concatenate 'string "__Host-konbini_session=" text))

(defun call-with-authentication (function &key slice)
  "Call FUNCTION with a started service, a connection to its database, which holds one account with
the permission admin and one session of it, that session's credential, the recorder of the service's
log, empty after the start, and the path. SLICE is given to SLICE-FOR."
  (with-database (path)
    (let ((recorder (make-log-recorder)))
      (with-started-service (service ledger (service-of (apply #'slice-for path slice)
                                                        :log-event (recorder-function recorder)))
        (setf (log-recorder-events recorder) '())
        (with-connection (connection path)
          (let ((credential (store-credential)))
            (store-account! connection :permissions '("admin"))
            (store-session! connection (koseki-verifier-keys service) credential)
            (funcall function service connection credential recorder path)))))))

(defun authentication-events (recorder)
  "(LEVEL CODE . FIELDS) of each event of RECORDER."
  (mapcar (lambda (event) (list* (event-level event) (event-code event) (event-fields event)))
          (recorded-events recorder)))

(define-test the-csrf-token-is-asked-of-unsafe-methods-only
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore connection path))
     (let ((cookie (authentication-cookie (credential-text credential))))
       (dolist (method '(:get :head))
         (is eq :pass (first (authentication-of service :method method :cookie cookie)))
         (is eq :pass (first (authentication-of service :method method :cookie cookie
                                                        :x-csrf-token "another"))))
       (is equal '() (authentication-events recorder))
       (dolist (method '(:post :put :patch :delete :options))
         (is equal '(:refuse "forbidden")
             (authentication-of service :method method :cookie cookie) "~S" method)
         (is eq :pass (first (authentication-of service :method method :cookie cookie
                                                        :x-csrf-token (csrf-token credential)))))
       ;; the token of another session
       (is equal '(:refuse "forbidden")
           (authentication-of service :method :post :cookie cookie
                                      :x-csrf-token (csrf-token (sessions-other-secret))))))))

(define-test the-context-is-the-accounts-as-it-is-now
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore recorder path))
     (flet ((context ()
              (nth-value 1 (funcall (koseki-authenticator service)
                                    (list :method :get :request-id +store-request-id+
                                          :cookie (authentication-cookie
                                                   (credential-text credential)))))))
       (let ((context (context)))
         (is eq :session (konbini.lib.identity:context-principal-kind context))
         (is equal '(:admin) (konbini.lib.identity:context-permissions context))
         (is equal +store-request-id+ (konbini.lib.identity:context-request-id context)))
       (execute! connection "DELETE FROM account_permissions")
       (is equal '() (konbini.lib.identity:context-permissions (context)))))))

(defun authentication-refused-cases (credential)
  "Credentials that are sent and refused beside a row of CREDENTIAL: (WHAT . PROPERTY-LIST)."
  (let ((good (credential-text credential)))
    (flet ((cookie (text) (list :cookie (authentication-cookie text))))
      (list (cons "another secret" (cookie (credential-text (sessions-other-secret))))
            (cons "no such session"
                  (cookie (credential-text (sessions-other-secret +store-event-id+))))
            (cons "an API token as the cookie"
                  (cookie (credential-text (make-credential :api-token *canary-credential-id*
                                                            (credential-counting-secret)))))
            (cons "a setup token as the cookie"
                  (cookie (credential-text (make-credential :setup-token *canary-credential-id*
                                                            (credential-counting-secret)))))
            (cons "a text that is no credential" (cookie "canary"))
            (cons "an empty text" (cookie ""))
            (cons "two lines" (cookie (format nil "~A,a=b" good)))
            (cons "a bearer" (list :authorization "Bearer x"))
            (cons "the session as a bearer beside itself"
                  (list* :authorization (concatenate 'string "Bearer " good) (cookie good)))
            (cons "an empty Authorization" (list* :authorization "" (cookie good)))
            (cons "another scheme" (list* :authorization "Basic YTpi" (cookie good)))))))

(define-test every-refused-credential-has-one-answer-and-one-event-with-no-reason
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore path))
     (let ((expected (list :info "authentication_refused" (cons "request_id" +store-request-id+))))
       (flet ((refused! (what credentials)
                (let ((before (length (recorded-events recorder))))
                  (multiple-value-bind (outcome refusal)
                      (funcall (koseki-authenticator service)
                               (append credentials (list :method :get
                                                         :request-id +store-request-id+)))
                    (is eq :refuse outcome "~A" what)
                    ;; the application takes a refusal that carries nothing else
                    (is equal '("unauthorized" nil nil nil nil)
                        (list (konbini.lib.http:refusal-code refusal)
                              (konbini.lib.http:refusal-issues refusal)
                              (konbini.lib.http:refusal-members refusal)
                              (konbini.lib.http:refusal-allow refusal)
                              (konbini.lib.http:refusal-retry-after refusal))
                        "~A" what))
                  (is equal (list expected)
                      (nthcdr before (authentication-events recorder)) "~A" what)))
              (good () (list :cookie (authentication-cookie (credential-text credential)))))
         (dolist (case (authentication-refused-cases credential))
           (refused! (car case) (cdr case)))
         (dolist (change '("UPDATE accounts SET state = 'disabled'"
                           "UPDATE accounts SET state = 'deletion-pending'"
                           "UPDATE sessions SET revoked_at_ms = 1"
                           "UPDATE sessions SET revoked_at_ms = NULL, issued_at_ms = 1, last_used_at_ms = 1"
                           "UPDATE sessions SET generation = 's0'"))
           (execute! connection change)
           (refused! change (good))
           (execute! connection "UPDATE accounts SET state = 'active'")))
       ;; decision 22
       (is equal '() (store-audit-rows connection))))))

(define-test a-request-without-a-credential-is-refused-and-logged-nowhere
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore connection path))
     (is equal '(:refuse "unauthorized") (authentication-of service))
     (is equal '(:refuse "unauthorized") (authentication-of service :cookie "a=1; b=2"))
     (is equal '(:refuse "unauthorized") (authentication-of service :method :post))
     (is equal '() (authentication-events recorder))
     ;; two cookies of the name: neither is believed
     (let ((cookie (authentication-cookie (credential-text credential))))
       (is equal '(:refuse "unauthorized")
           (authentication-of service :cookie (format nil "~A; ~A" cookie cookie)))))))

(define-test the-lifetimes-are-those-of-the-configuration
  (dolist (case '((:pass 299999) (:refuse 300000)))
    (destructuring-bind (expected unused-ms) case
      (call-with-authentication
       (lambda (service connection credential recorder path)
         (declare (ignore recorder path))
         (execute! connection "UPDATE sessions SET issued_at_ms = ?, last_used_at_ms = ?"
                   (- +store-now+ 1000000) (- +store-now+ unused-ms))
         (is eq expected
             (first (authentication-of service
                                       :cookie (authentication-cookie
                                                (credential-text credential))))))
       :slice '(:settings (("session.idle-ttl-seconds" . 300)))))))

;;; The database, and the secrets

(defun authentication-credentials-of (function)
  "The credentials PARSE-CREDENTIAL made while FUNCTION ran."
  (let ((made '()))
    (sb-int:encapsulate 'parse-credential 'authentication-made
                        (lambda (next &rest arguments)
                          (let ((credential (apply next arguments)))
                            (when credential (push credential made))
                            credential)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'parse-credential 'authentication-made))
    made))

(define-test the-credential-is-wiped-however-the-authenticator-ends
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore recorder path))
     (let ((cookie (authentication-cookie (credential-text credential))))
       (flet ((wiped! (what function)
                (let ((made (authentication-credentials-of function)))
                  (is = 1 (length made) "~A" what)
                  (dolist (one made)
                    (true (redaction-wiped? (lambda () (credential-text one))) "~A" what)))))
         (wiped! "passed" (lambda () (authentication-of service :cookie cookie)))
         (wiped! "forbidden" (lambda () (authentication-of service :method :post :cookie cookie)))
         (wiped! "refused" (lambda ()
                             (authentication-of service
                                                :cookie (authentication-cookie
                                                         (credential-text
                                                          (sessions-other-secret))))))
         (execute! connection "UPDATE sessions SET last_used_at_ms = ?" (- +store-now+ 60001))
         (execute! connection "CREATE TRIGGER no_touch BEFORE UPDATE ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
         (wiped! "a condition of the database"
                 (lambda ()
                   (fail (authentication-of service :cookie cookie)
                       'konbini.lib.sqlite:database-error))))))))

(define-test a-text-that-is-no-credential-takes-no-connection
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore connection recorder path))
     (with-pooled-connection (held (koseki-pool service))
       (declare (ignore held))
       (is equal '(:refuse "unauthorized")
           (authentication-of service :cookie (authentication-cookie "canary")))
       (is equal '(:refuse "unauthorized") (authentication-of service :authorization "Bearer x"))
       (is equal '(:refuse "unauthorized") (authentication-of service))
       ;; and one that is waits for it, and its condition passes through
       (fail (authentication-of service :cookie (authentication-cookie (credential-text credential)))
           'database-pool-exhausted)))
   :slice '(:pool-size 1 :checkout-timeout-ms 50)))

(define-test no-secret-of-a-session-is-shown-or-stored
  (let ((search (make-canary-search (koseki-canaries))))
    (call-with-authentication
     (lambda (service connection credential recorder path)
       (let* ((cookie (authentication-cookie (credential-text credential)))
              (token (csrf-token credential))
              (cases (list (list :cookie cookie)
                           (list :cookie cookie :method :post :x-csrf-token token)
                           (list :cookie cookie :method :post
                                 :x-csrf-token (concatenate 'string token "x"))
                           (list :authorization (concatenate 'string "Bearer "
                                                             (credential-text credential)))
                           (list :cookie (concatenate 'string cookie "x")))))
         (flet ((ask! (credentials)
                  (multiple-value-bind (outcome value)
                      (funcall (koseki-authenticator service)
                               (append credentials (list :method :get
                                                         :request-id +store-request-id+)))
                    (is equal '() (search-content search (string outcome) (prin1-to-string value))))))
           (mapc #'ask! cases)
           ;; the touch, the condition of one that fails, and the revocation
           (execute! connection "UPDATE sessions SET last_used_at_ms = ?" (- +store-now+ 60001))
           (execute! connection "CREATE TRIGGER no_touch BEFORE UPDATE ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
           (let ((condition (handler-case (progn (ask! (first cases)) nil)
                              (konbini.lib.sqlite:database-error (condition) condition))))
             (true condition)
             (when condition
               (is equal '() (search-condition search condition))))
           (execute! connection "DROP TRIGGER no_touch")
           (ask! (first cases))
           (execute! connection "UPDATE sessions SET last_used_at_ms = 1")
           (ask! (first cases)))
         (is = 4 (length (recorded-events recorder)))
         (is equal '() (search-log search recorder))
         (close-connection! connection)
         ;; the pool of the service keeps the write-ahead log
         (true (store-log-held? path))
         (is equal '() (search-database search path)))))))
