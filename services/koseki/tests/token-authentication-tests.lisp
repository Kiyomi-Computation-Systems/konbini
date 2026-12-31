(in-package #:konbini.service.koseki.tests)

;;;; A request with an API token (TOK-02, TOK-06), asked of the store and of the whole
;;;; authenticator. The helpers are prefixed PRESENTED-; those with TOKEN- are of
;;;; api-token-store-tests.lisp.

(define-test an-api-token-passes-with-what-is-left-of-its-grant-until-it-has-expired
  ;; ADR 0004 AC 3 and AC 5; ADR 0014 AC 11. WATCHED: the permissions from the grant alone; <= for <
  ;; at the expiry; an expired token revoked by the request
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore credential path))
     (let ((token (store-token-credential :api-token)))
       (store-api-token! connection (koseki-verifier-keys service) token
                         :permissions '("admin") :expires-at (+ +store-now+ 1))
       (flet ((context ()
                (nth-value 1 (funcall (koseki-authenticator service)
                                      (list :method :post :request-id +store-request-id+
                                            :authorization (bearer-header token))))))
         (let ((context (context)))
           (is equal +store-subject+ (konbini.lib.identity:context-subject-id context))
           (is eq :api-token (konbini.lib.identity:context-principal-kind context))
           (is equal '(:admin) (konbini.lib.identity:context-permissions context)))
         (is = +store-now+ (second (store-api-token-times connection)))
         (execute! connection "DELETE FROM account_permissions")
         (is equal '() (konbini.lib.identity:context-permissions (context))))
       (is equal '() (authentication-events recorder))
       (execute! connection "UPDATE api_tokens SET issued_at_ms = 1, expires_at_ms = ?" +store-now+)
       (is equal '(:refuse "unauthorized")
           (authentication-of service :authorization (bearer-header token)))
       (is eq nil (fourth (store-api-token-times connection)))
       (is = 1 (length (authentication-events recorder)))))))

;;; The store: AUTHENTICATE-API-TOKEN!

(defmacro with-presented-token ((connection keys credential &key account token) &body body)
  "BODY with CONNECTION to a new database that holds one account and one API token of it, that of
CREDENTIAL under the current of the two token KEYS. ACCOUNT and TOKEN are arguments of STORE-ACCOUNT!
and STORE-API-TOKEN!."
  (alexandria:with-gensyms (path)
    `(with-database (,path)
       (with-connection (,connection ,path)
         (let ((,keys (token-keys :previous? t))
               (,credential (store-token-credential :api-token)))
           (store-account! ,connection ,@account)
           (store-api-token! ,connection ,keys ,credential ,@token)
           ,@body)))))

(defun presented-ask (connection keys credential &optional (after 0))
  "The outcome of AUTHENTICATE-API-TOKEN! for CREDENTIAL, AFTER milliseconds after +STORE-NOW+, and
the API-TOKEN or NIL."
  (multiple-value-bind (outcome token)
      (authenticate-api-token! connection credential :keys keys :now (+ +store-now+ after))
    (values outcome token)))

(defun presented-last-use (connection)
  "The stored last use of the token as milliseconds after +STORE-NOW+, or NIL."
  (let ((time (second (store-api-token-times connection))))
    (and time (- time +store-now+))))

(defun presented-other-secret (&optional (id *canary-credential-id*))
  (make-credential :api-token id (credential-secret-of 5)))

(define-test a-token-is-used-at-its-first-request-and-then-once-a-minute
  ;; TOK-02: "under the same 60-second throttle". WATCHED: a write at every request. WATCHED:
  ;; none at the first; >= for > at the 60 seconds
  (with-presented-token (connection keys credential)
    (execute! connection "CREATE TABLE touches (at INTEGER)")
    (execute! connection "CREATE TRIGGER count_touch AFTER UPDATE ON api_tokens BEGIN INSERT INTO touches VALUES (NEW.last_used_at_ms); END")
    (flet ((use! (after)
             (is eq :pass (presented-ask connection keys credential after))
             (list (presented-last-use connection)
                   (query-value connection "SELECT count(*) FROM touches"))))
      (is equal '(5 1) (use! 5))
      (is equal '(5 1) (use! 6))
      (is equal '(5 1) (use! 60005))
      (is equal '(60006 2) (use! 60006))
      ;; a clock set back
      (is equal '(60006 2) (use! -900000))
      (is equal '() (store-audit-rows connection)))))

(defun presented-touching (signal function)
  "The values of FUNCTION while a write transaction calls SIGNAL, a function of no arguments, in the
place of what it should do."
  (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'presented-touching
                      (lambda (next &rest arguments)
                        (declare (ignore next arguments))
                        (funcall signal)))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'presented-touching)))

(define-test a-last-use-that-cannot-be-written-refuses-nothing
  ;; TOK-02: "information only and never affects effectiveness". A session's does (SES-02). WATCHED: the
  ;; condition let through. WATCHED: the conditions of the read handled too
  (with-presented-token (connection keys credential :account (:permissions '("admin"))
                                                    :token (:permissions '("admin")))
    (dolist (arguments (cons (list 'database-busy)
                             (mapcar (lambda (code) (list 'database-statement-failed :code code))
                                     '(:locked :nomem :readonly :ioerr :corrupt :full :cantopen
                                       :protocol :notadb))))
      (multiple-value-bind (outcome token)
          (presented-touching (lambda () (apply #'error arguments))
                              (lambda () (presented-ask connection keys credential)))
        (is eq :pass outcome "~S" arguments)
        (is equal '(:admin) (and token (api-token-permissions token)) "~S" arguments)))
    (is equal nil (presented-last-use connection))
    (is eq :pass (presented-ask connection keys credential 1))
    (is equal 1 (presented-last-use connection))
    (execute! connection "DROP TABLE api_token_permissions")
    (fail (presented-ask connection keys credential) 'konbini.lib.sqlite:database-error)))

(define-test a-defect-in-the-write-of-the-last-use-is-not-passed-over
  ;; WATCHED: every DATABASE-ERROR of the write handled
  (with-presented-token (connection keys credential)
    ;; a real one: the write asked for inside a read transaction
    (fail (with-read-transaction (connection) (presented-ask connection keys credential))
        'connection-misuse)
    (dolist (arguments '((connection-misuse :reason :closed) (database-constraint-violation)
                         (database-statement-failed :code :error)
                         (database-statement-failed :code :misuse)))
      (is eq (first arguments)
          (handler-case (presented-touching
                         (lambda () (apply #'error arguments))
                         (lambda () (presented-ask connection keys credential)))
            (konbini.lib.sqlite:database-error (condition) (type-of condition)))
          "~S" arguments))
    (is eq :pass (presented-ask connection keys credential))))

(define-test a-last-use-does-not-undo-what-was-written-since-the-token-was-read
  ;; the race of the touch, in both of its forms. WATCHED: either condition of the UPDATE left out
  (flet ((left-after (statement &rest parameters)
           (with-presented-token (connection keys credential :token (:last-used-at 1))
             (let ((outcome (sessions-interposed
                             (lambda () (apply #'execute! connection statement parameters))
                             (lambda () (values (presented-ask connection keys credential 5))))))
               (cons outcome (rest (store-api-token-times connection)))))))
    ;; it was good when it was read; the next request is refused
    (is equal '(:pass 1 nil 7) (left-after "UPDATE api_tokens SET revoked_at_ms = 7"))
    (is equal (list :pass (+ +store-now+ 6) nil nil)
        (left-after "UPDATE api_tokens SET last_used_at_ms = ?" (+ +store-now+ 6)))
    (is equal (list :pass (+ +store-now+ 5) nil nil) (left-after "SELECT 1"))))

(define-test every-refused-token-writes-nothing-and-takes-the-same-work
  ;; TOK-06; ADR 0004 AC 3; ADR 0012 on the time of an absent credential. WATCHED: the HMAC left
  ;; out when there is no row; the account's state not asked; an expired token revoked. WATCHED:
  ;; the HMAC left out once the row has said no; another guard left out
  (dolist (case (list (list nil :pass)
                      (list nil :refuse (presented-other-secret))
                      (list nil :refuse (presented-other-secret +store-event-id+))
                      (list "UPDATE api_tokens SET revoked_at_ms = 1")
                      (list "UPDATE api_tokens SET issued_at_ms = 1, expires_at_ms = 2")
                      (list "UPDATE api_tokens SET issued_at_ms = 1, expires_at_ms = 1789309531482")
                      (list "UPDATE api_tokens SET generation = 't0'")
                      (list "UPDATE accounts SET state = 'disabled'")
                      (list "UPDATE accounts SET state = 'deletion-pending'")
                      (list "UPDATE api_tokens SET id = '0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c03'")))
    (destructuring-bind (change &optional (expected :refuse) other) case
      (with-presented-token (connection keys credential :token (:last-used-at +store-now+))
        (when change (execute! connection change))
        (let ((before (token-rows connection)))
          (flet ((ask ()
                   (is equal (list expected (and (eq :pass expected) t))
                       (multiple-value-bind (outcome token)
                           (presented-ask connection keys (or other credential))
                         (list outcome (and token t)))
                       "~S" case)))
            (is = 1 (verifier-calls 'ironclad:make-mac #'ask) "~S" case)
            (is = 1 (verifier-calls 'ironclad:constant-time-equal #'ask) "~S" case)
            (is = 1 (verifier-calls 'query-rows #'ask) "~S" case)
            (is = 0 (verifier-calls 'execute! #'ask) "~S" case))
          (is equalp before (token-rows connection) "~S" case))))))

(define-test a-token-is-good-under-the-current-and-the-previous-generation
  ;; ADR 0012, "Verifier-key generations"; ADR 0004 AC 3, "verifier-key-mismatched". WATCHED:
  ;; every key tried whatever the row names
  (with-presented-token (connection keys credential)
    (flet ((ask-with (verifier generation)
             (execute! connection "UPDATE api_tokens SET verifier = ?, generation = ?"
                       verifier generation)
             (values (presented-ask connection keys credential))))
      (let ((current (make-verifier keys credential))
            (previous (make-verifier (token-old-keys) credential)))
        (is eq :pass (ask-with current "t2"))
        (is eq :pass (ask-with previous "t1"))
        (is eq :refuse (ask-with previous "t2"))
        (is eq :refuse (ask-with current "t1"))
        (is eq :refuse (ask-with previous "t0"))
        ;; a session's generation is not a token's
        (is eq :refuse (ask-with current "s2"))
        ;; the verifier of a setup token of the same identifier and secret (ADR 0014)
        (is eq :refuse (ask-with (make-verifier keys (store-token-credential :setup-token))
                                 "t2"))))))

(define-test a-token-may-do-what-is-in-its-grant-and-held-now
  ;; TOK-02: "expand no stored or effective permission". WATCHED: the grant alone; the
  ;; account's alone; those of another account
  (dolist (case '((() () ()) (("admin") () ()) (() ("admin") ()) (("admin") ("admin") (:admin))))
    (destructuring-bind (grant held expected) case
      (with-presented-token (connection keys credential :account (:permissions held)
                                                        :token (:permissions grant))
        (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                   :permissions '("admin"))
        (store-api-token! connection keys (presented-other-secret (invariant-uuid 9))
                          :subject +store-other-subject+ :permissions '("admin"))
        (is equal expected
            (api-token-permissions (nth-value 1 (presented-ask connection keys credential)))
            "~S" case)))))

(define-test a-presented-token-is-the-one-that-is-stored
  (with-presented-token (connection keys credential
                         :token (:label "laptop" :issued-at 5 :last-used-at 6
                                 :expires-at (1+ +store-now+)))
    (is equal (list *canary-credential-id* +store-subject+ "laptop" '() 5 6 (1+ +store-now+) "t2"
                    nil)
        (token-slots (nth-value 1 (presented-ask connection keys credential))))))

;;; The authenticator

(define-test every-refused-bearer-has-the-answer-of-every-other-and-one-event
  ;; ADR 0004 AC 3; decisions 22 and 23. WATCHED: a code or an event of its own for any
  ;; reason; the cookie tried after a token that was refused
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore path))
     (let* ((token (store-token-credential :api-token))
            (cookie (authentication-cookie (credential-text credential)))
            (expected (list :info "authentication_refused"
                            (cons "request_id" +store-request-id+))))
       (store-api-token! connection (koseki-verifier-keys service) token)
       (flet ((refused! (what header &rest others)
                (let ((before (length (recorded-events recorder))))
                  (multiple-value-bind (outcome refusal private)
                      (funcall (koseki-authenticator service)
                               (list* :method :get :request-id +store-request-id+
                                      :authorization header others))
                    (is equal '(:refuse "unauthorized" nil nil nil nil nil)
                        (list outcome (konbini.lib.http:refusal-code refusal)
                              (konbini.lib.http:refusal-issues refusal)
                              (konbini.lib.http:refusal-members refusal)
                              (konbini.lib.http:refusal-allow refusal)
                              (konbini.lib.http:refusal-retry-after refusal) private)
                        "~A" what))
                  (is equal (list expected)
                      (nthcdr before (authentication-events recorder)) "~A" what))))
         ;; beside a good session, which none of them falls back to
         (dolist (bearer (list credential (store-token-credential :setup-token)
                               (presented-other-secret) (presented-other-secret +store-event-id+)))
           (refused! bearer (bearer-header bearer) :cookie cookie))
         (refused! "malformed" "Bearer canary" :cookie cookie)
         (dolist (change '("UPDATE api_tokens SET revoked_at_ms = 1"
                           "UPDATE api_tokens SET issued_at_ms = 1, expires_at_ms = 2"
                           "UPDATE api_tokens SET generation = 't0'"
                           "UPDATE accounts SET state = 'disabled'"
                           "UPDATE accounts SET state = 'deletion-pending'"))
           (execute! connection change)
           (refused! change (bearer-header token) :cookie cookie)
           (execute! connection "UPDATE accounts SET state = 'active'")
           (execute! connection "UPDATE api_tokens SET revoked_at_ms = NULL, expires_at_ms = NULL, generation = 't2'")
           (is eq :pass (first (authentication-of service :authorization (bearer-header token)))
               "good again after ~A" change)))
       ;; a token as the cookie is no session
       (is equal '(:refuse "unauthorized")
           (authentication-of service :cookie (authentication-cookie (credential-text token))))
       (is equal '() (store-audit-rows connection))))))

(define-test a-token-is-asked-for-no-csrf-token-and-wins-over-the-cookie
  ;; ADR 0004 AC 5, the token half. WATCHED: the rule of a session asked of a token
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore path))
     (store-account! connection :subject +store-other-subject+ :login-name "ren")
     (let ((token (store-token-credential :api-token)))
       (store-api-token! connection (koseki-verifier-keys service) token
                         :subject +store-other-subject+)
       (dolist (method '(:get :head :post :put :patch :delete))
         (dolist (others (list '() (list :x-csrf-token "another")
                               (list :cookie (authentication-cookie (credential-text credential))
                                     :x-csrf-token (csrf-token credential))))
           ;; Ren's token, whatever Hana's session says beside it
           (is equal (list :pass +store-other-subject+ (list :session-id nil))
               (apply #'authentication-of service :method method
                                                  :authorization (bearer-header token) others)
               "~S" method)))
       (is equal '() (authentication-events recorder))))))

(define-test the-credential-of-a-token-is-wiped-and-its-connection-given-back
  ;; however the authenticator ends. WATCHED: a condition of the pool taken for a refusal
  (call-with-authentication
   (lambda (service connection credential recorder path)
     (declare (ignore credential recorder path))
     (let ((token (store-token-credential :api-token)))
       (store-api-token! connection (koseki-verifier-keys service) token)
       (flet ((wiped! (function)
                (let ((made (authentication-credentials-of function)))
                  (is = 1 (length made))
                  (dolist (one made)
                    (true (redaction-wiped? (lambda () (credential-text one)))))))
              (ask (credential)
                (first (authentication-of service :authorization (bearer-header credential)))))
         (wiped! (lambda () (is eq :pass (ask token))))
         (wiped! (lambda () (is eq :refuse (ask (presented-other-secret)))))
         ;; the one connection of the pool is taken
         (with-pooled-connection (held (koseki-pool service))
           (declare (ignore held))
           (wiped! (lambda () (fail (ask token) 'database-pool-exhausted))))
         (is eq :pass (ask token)))))
   :slice '(:pool-size 1 :checkout-timeout-ms 50)))

(define-test no-secret-of-a-token-is-shown-or-stored-by-its-use
  (let ((search (make-canary-search (koseki-canaries))))
    (call-with-authentication
     (lambda (service connection credential recorder path)
       (declare (ignore credential))
       (let ((token (store-token-credential :api-token)))
         (store-api-token! connection (koseki-verifier-keys service) token
                           :permissions '("admin"))
         (flet ((ask! (header)
                  (multiple-value-bind (outcome value private)
                      (funcall (koseki-authenticator service)
                               (list :method :post :request-id +store-request-id+
                                     :authorization header))
                    (is equal '() (search-content search (string outcome)
                                                  (prin1-to-string (list value private)))))))
           (ask! (bearer-header token))
           (ask! (concatenate 'string (bearer-header token) "x"))
           (execute! connection "UPDATE api_tokens SET revoked_at_ms = 1")
           (ask! (bearer-header token))
           ;; a condition of the read
           (execute! connection "DROP TABLE api_token_permissions")
           (let ((condition (handler-case (progn (ask! (bearer-header token)) nil)
                              (konbini.lib.sqlite:database-error (condition) condition))))
             (true condition)
             (when condition (is equal '() (search-condition search condition)))))
         (is = 2 (length (recorded-events recorder)))
         (is equal '() (search-log search recorder))
         (close-connection! connection)
         (true (store-log-held? path))
         (is equal '() (search-database search path)))))))
