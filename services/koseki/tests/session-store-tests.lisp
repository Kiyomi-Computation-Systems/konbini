(in-package #:konbini.service.koseki.tests)

;;;; The store of sessions (SES-01, SES-02, SES-06, SES-10). The helpers are prefixed SESSIONS-.

(define-test a-touch-that-cannot-be-written-gives-no-session
  ;; WATCHED: handle the condition of the touch (the plan's third watched failure of WP23)
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys))
            (credential (store-credential)))
        (store-account! connection :permissions '("admin"))
        (store-session! connection keys credential)
        (flet ((authenticate! (now)
                 (multiple-value-list
                  (authenticate-session! connection credential
                                         :keys keys :now now :csrf-passes? t
                                         :absolute-ms 2592000000 :idle-ms 604800000))))
          (destructuring-bind (outcome &optional session) (authenticate! (+ +store-now+ 60000))
            (is eq :pass outcome)
            (is equal +store-subject+ (session-subject session))
            (is equal '(:admin) (session-permissions session)))
          (is equal (list +store-now+ +store-now+ nil) (store-session-times connection))
          (execute! connection "CREATE TRIGGER no_touch BEFORE UPDATE ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
          (fail (authenticate! (+ +store-now+ 60001)) 'konbini.lib.sqlite:database-error)
          (execute! connection "DROP TRIGGER no_touch")
          (is eq :pass (first (authenticate! (+ +store-now+ 60001))))
          (is equal (list +store-now+ (+ +store-now+ 60001) nil)
              (store-session-times connection)))))))

(defconstant +sessions-absolute-ms+ 9000000)
(defconstant +sessions-idle-ms+ 2000000)

(defun sessions-ask (connection keys credential after
                     &key (absolute-ms +sessions-absolute-ms+) (idle-ms +sessions-idle-ms+)
                       (csrf-passes? t))
  "The outcome of AUTHENTICATE-SESSION! for CREDENTIAL, AFTER milliseconds after +STORE-NOW+, and the
SESSION or NIL."
  (multiple-value-bind (outcome session)
      (authenticate-session! connection credential :keys keys :now (+ +store-now+ after)
                                                   :absolute-ms absolute-ms :idle-ms idle-ms
                                                   :csrf-passes? csrf-passes?)
    (values outcome session)))

(defun sessions-times (connection)
  "STORE-SESSION-TIMES as milliseconds after +STORE-NOW+."
  (mapcar (lambda (time) (and time (- time +store-now+))) (store-session-times connection)))

(defun sessions-other-secret (&optional (id *canary-credential-id*))
  (make-credential :session id (credential-secret-of 5)))

(defmacro with-sessions ((connection keys credential &key account session) &body body)
  "BODY with CONNECTION to a new database that holds one account and one session of it, that of
CREDENTIAL under the current of the two KEYS. ACCOUNT and SESSION are arguments of STORE-ACCOUNT! and
STORE-SESSION!."
  (alexandria:with-gensyms (path)
    `(with-database (,path)
       (with-connection (,connection ,path)
         (let ((,keys (store-keys :previous? t))
               (,credential (store-credential)))
           (store-account! ,connection ,@account)
           (store-session! ,connection ,keys ,credential ,@session)
           ,@body)))))

;;; SES-01

(defun sessions-issue! (connection keys credential &rest arguments)
  (apply #'issue-session! connection credential
         (append arguments (list :keys keys :subject +store-subject+ :event-id +store-event-id+
                                 :request-id +store-request-id+ :now +store-now+))))

(define-test an-issued-session-is-stored-with-its-event-and-authenticates
  (with-database (path)
    (with-connection (connection path)
      (let* ((keys (store-keys :previous? t))
             (credential (store-credential)))
        (store-account! connection :permissions '("admin"))
        (let ((session (with-write-transaction (connection)
                         (sessions-issue! connection keys credential))))
          (is equal (list *canary-credential-id* +store-subject+ '(:admin) "s2" +store-now+ +store-now+)
              (list (session-id session) (session-subject session) (session-permissions session)
                    (session-generation session) (session-issued-at session)
                    (session-last-used-at session))))
        (is equal '((0 0 nil)) (list (sessions-times connection)))
        (is equalp (list (list +store-subject+ "s2" (make-verifier keys credential)))
            (query-rows connection "SELECT subject, generation, verifier FROM sessions"))
        ;; the sign-in is the account's own act
        (is equal (list (list "session_issued" "succeeded" +store-subject+ *canary-credential-id*
                              +store-subject+ +store-request-id+ +store-now+))
            (store-audit-rows connection))
        (is eq :pass (sessions-ask connection keys credential 0)))
      (close-connection! connection)
      (is equal '() (search-database (make-canary-search (koseki-canaries)) path)))))

(define-test a-session-and-its-event-commit-together-or-not-at-all
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys))
            (credential (store-credential)))
        (store-account! connection)
        (flet ((nothing? ()
                 (is equal nil (store-session-times connection))
                 (is equal '() (store-audit-rows connection))))
          ;; in no transaction the event is refused, and the row must not stand without it
          (fail (sessions-issue! connection keys credential) 'type-error)
          (nothing?)
          ;; a failure of either of the two takes the other with it
          (dolist (table '("sessions" "audit_events"))
            (execute! connection (format nil "CREATE TRIGGER no_row BEFORE INSERT ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END" table))
            (fail (with-write-transaction (connection)
                    (sessions-issue! connection keys credential))
                'konbini.lib.sqlite:database-error)
            (nothing?)
            (execute! connection "DROP TRIGGER no_row")))))))

(define-test only-a-session-is-issued-or-authenticated
  (with-sessions (connection keys credential)
    (let ((token (make-credential :api-token *canary-credential-id* (credential-counting-secret))))
      (credential-refusal-is-silent "a token to issue"
                                    (lambda ()
                                      (with-write-transaction (connection)
                                        (sessions-issue! connection keys token))))
      (credential-refusal-is-silent "a token to check"
                                    (lambda () (sessions-ask connection keys token 0))))
    (let ((m (redaction-opaque (copy-seq *redaction-marker*))))
      (redaction-silent "a text to check" (lambda () (sessions-ask connection keys m 0)))
      (redaction-silent "a text as keys" (lambda () (sessions-ask connection m credential 0)))
      (redaction-silent "a text as a lifetime"
                        (lambda () (sessions-ask connection keys credential 0 :idle-ms m)))
      (dolist (key '(:keys :subject :event-id :request-id :now))
        (redaction-silent key (lambda ()
                                (with-write-transaction (connection)
                                  (sessions-issue! connection keys
                                                   (sessions-other-secret +store-event-id+)
                                                   key m))))))))

;;; SES-02, SES-06 and SES-10: the lifetimes

(define-test a-session-expires-over-the-store-and-is-then-revoked
  ;; idle: last used at 0, so good until just before the idle lifetime
  (with-sessions (connection keys credential)
    (is eq :refuse (sessions-ask connection keys credential +sessions-idle-ms+))
    (is equal (list 0 0 +sessions-idle-ms+) (sessions-times connection))
    (is equal '() (store-audit-rows connection))
    ;; ADR 0014 AC 38: observed once, it stays refused when the lifetimes are raised
    (is eq :refuse (sessions-ask connection keys credential +sessions-idle-ms+
                                 :idle-ms 999999999 :absolute-ms 999999999))
    (is eq :refuse (sessions-ask connection keys credential 0))
    (is equal (list 0 0 +sessions-idle-ms+) (sessions-times connection)))
  (with-sessions (connection keys credential)
    (is eq :pass (sessions-ask connection keys credential (1- +sessions-idle-ms+)))
    (is equal (list 0 (1- +sessions-idle-ms+) nil) (sessions-times connection)))
  ;; absolute: used a moment ago
  (with-sessions (connection keys credential
                  :session (:last-used-at (+ +store-now+ +sessions-absolute-ms+ -5)))
    (is eq :pass (sessions-ask connection keys credential (1- +sessions-absolute-ms+)))
    (is eq :refuse (sessions-ask connection keys credential +sessions-absolute-ms+))
    (is equal (list 0 (- +sessions-absolute-ms+ 5) +sessions-absolute-ms+)
        (sessions-times connection))))

(define-test a-shortened-lifetime-ends-a-session-that-exists
  ;; ADR 0014 AC 9: one row, two settings
  (dolist (shorter '((:idle-ms 50000) (:absolute-ms 50000)))
    (with-sessions (connection keys credential)
      (is eq :pass (sessions-ask connection keys credential 50000))
      (is eq :refuse (apply #'sessions-ask connection keys credential 50000 shorter)))))

(define-test an-expired-session-is-refused-also-when-it-cannot-be-revoked
  (with-sessions (connection keys credential)
    (execute! connection "CREATE TRIGGER no_revoke BEFORE UPDATE ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
    (is eq :refuse (sessions-ask connection keys credential +sessions-idle-ms+))
    (is equal '(0 0 nil) (sessions-times connection))))

(define-test an-expired-session-is-not-revoked-by-who-cannot-prove-it
  (with-sessions (connection keys credential)
    (is eq :refuse (sessions-ask connection keys (sessions-other-secret) +sessions-idle-ms+))
    (is equal '(0 0 nil) (sessions-times connection))))

(define-test a-clock-set-back-refuses-nothing-and-moves-nothing
  (with-sessions (connection keys credential)
    (multiple-value-bind (outcome session) (sessions-ask connection keys credential -5000000)
      (is eq :pass outcome)
      (is eql +store-now+ (session-last-used-at session)))
    (is equal '(0 0 nil) (sessions-times connection))))

;;; What else refuses, and that it writes nothing

(define-test a-session-of-an-account-that-is-not-active-is-refused
  (dolist (state '("disabled" "deletion-pending"))
    (with-sessions (connection keys credential :account (:state state))
      (is eq :refuse (sessions-ask connection keys credential 60001))
      (is equal '(0 0 nil) (sessions-times connection)))))

(define-test a-revoked-session-is-refused-and-keeps-its-time
  (with-sessions (connection keys credential :session (:revoked-at (+ +store-now+ 10)))
    (is eq :refuse (sessions-ask connection keys credential 60001))
    (is eq :refuse (sessions-ask connection keys credential +sessions-idle-ms+))
    (is equal '(0 0 10) (sessions-times connection))))

(define-test a-forbidden-request-is-no-use-of-its-session
  ;; decision 23
  (with-sessions (connection keys credential)
    (is eq :forbid (sessions-ask connection keys credential 60001 :csrf-passes? nil))
    (is equal '(0 0 nil) (sessions-times connection))
    ;; who holds no good session does not learn that the token was wrong
    (is eq :refuse (sessions-ask connection keys (sessions-other-secret) 0 :csrf-passes? nil))
    (is eq :refuse (sessions-ask connection keys credential +sessions-idle-ms+
                                 :csrf-passes? nil))
    (is equal (list 0 0 +sessions-idle-ms+) (sessions-times connection))))

(define-test the-named-generation-alone-is-tried
  (with-sessions (connection keys credential)
    (let ((old (make-verifier-keys :session (verifier-key-of "s1" 1)
                                   :token (verifier-key-of "t2" 3))))
      (flet ((store! (verifier generation)
               (execute! connection "UPDATE sessions SET verifier = ?, generation = ?"
                         verifier generation)
               (sessions-ask connection keys credential 0)))
        (let ((current (make-verifier keys credential))
              (previous (make-verifier old credential)))
          (is eq :pass (store! current "s2"))
          (is eq :pass (store! previous "s1"))
          (is eq :refuse (store! previous "s2"))
          (is eq :refuse (store! current "s1"))
          (is eq :refuse (store! current "s0"))
          ;; a token's generation is not a session's
          (is eq :refuse (store! current "t2")))))))

(define-test every-refusal-of-a-credential-takes-one-hmac-and-one-comparison
  (with-sessions (connection keys credential)
    (dolist (case (list (cons :pass credential)
                        (cons :refuse (sessions-other-secret))
                        ;; no such row
                        (cons :refuse (sessions-other-secret +store-event-id+))))
      (flet ((ask () (is eq (car case) (sessions-ask connection keys (cdr case) 0))))
        (is = 1 (verifier-calls 'ironclad:constant-time-equal #'ask))
        (is = 1 (verifier-calls 'ironclad:make-mac #'ask))
        (is = 1 (verifier-calls 'query-rows #'ask))))))

;;; The second look: what happens between the first and the write

(defun sessions-interposed (between function)
  "The values of FUNCTION, with BETWEEN called once, right before its first write transaction."
  (let ((pending? t))
    (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'sessions-between
                        (lambda (next &rest arguments)
                          (when pending?
                            (setf pending? nil)
                            (funcall between))
                          (apply next arguments)))
    (unwind-protect (multiple-value-prog1 (funcall function)
                      (false pending? "no write transaction was opened"))
      (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'sessions-between))))

(define-test a-touch-believes-what-it-finds-in-its-own-transaction
  (flet ((ask-after (statement &rest parameters)
           (with-sessions (connection keys credential)
             (multiple-value-bind (outcome session)
                 (sessions-interposed (lambda () (apply #'execute! connection statement parameters))
                                      (lambda () (sessions-ask connection keys credential 60001)))
               (list outcome (and session (- (session-last-used-at session) +store-now+))
                     (sessions-times connection))))))
    (is equal '(:refuse nil (0 0 7))
        (ask-after "UPDATE sessions SET revoked_at_ms = ?" (+ +store-now+ 7)))
    (is equal '(:refuse nil (0 0 nil)) (ask-after "UPDATE accounts SET state = 'disabled'"))
    (is equal '(:refuse nil nil) (ask-after "DELETE FROM sessions"))
    ;; a request with a later clock was first: its time stands
    (is equal '(:pass 60002 (0 60002 nil))
        (ask-after "UPDATE sessions SET last_used_at_ms = ?" (+ +store-now+ 60002)))
    (is equal '(:pass 60001 (0 60001 nil)) (ask-after "SELECT 1"))))

(define-test two-requests-at-once-touch-a-session-once
  ;; ADR 0014 AC 8
  (with-sessions (connection keys credential)
    (execute! connection "CREATE TABLE touches (at INTEGER)")
    (execute! connection "CREATE TRIGGER count_touch AFTER UPDATE ON sessions BEGIN INSERT INTO touches VALUES (NEW.last_used_at_ms); END")
    (flet ((ask () (sessions-ask connection keys credential 60001)))
      (is eq :pass (sessions-interposed (lambda () (is eq :pass (ask))) #'ask)))
    (is eq :pass (sessions-ask connection keys credential 120001))
    (is eql 1 (query-value connection "SELECT count(*) FROM touches"))
    (is eq :pass (sessions-ask connection keys credential 120002))
    (is eql 2 (query-value connection "SELECT count(*) FROM touches"))))

(define-test an-expiry-does-not-repeat-another-revocation
  (with-sessions (connection keys credential)
    (is eq :refuse
        (sessions-interposed
         (lambda () (execute! connection "UPDATE sessions SET revoked_at_ms = ?" (+ 7 +store-now+)))
         (lambda () (sessions-ask connection keys credential +sessions-idle-ms+))))
    (is equal '(0 0 7) (sessions-times connection))))

;;; The permissions

(define-test a-permission-outside-the-vocabulary-is-an-error-and-no-use
  (with-sessions (connection keys credential :account (:permissions '("admin" "canary~~~")))
    (credential-refusal-is-silent "an unknown permission"
                                  (lambda () (sessions-ask connection keys credential 60001)))
    (is equal '(0 0 nil) (sessions-times connection))
    ;; a refusal does not look at them
    (is eq :refuse (sessions-ask connection keys (sessions-other-secret) 0))))

(define-test a-session-has-the-permissions-of-now-and-no-other-accounts
  (with-sessions (connection keys credential)
    (store-account! connection :subject +store-other-subject+ :login-name "ren"
                               :permissions '("admin"))
    (flet ((permissions ()
             (session-permissions (nth-value 1 (sessions-ask connection keys credential 0)))))
      (is equal '() (permissions))
      (execute! connection "INSERT INTO account_permissions VALUES (?, 'admin')" +store-subject+)
      (is equal '(:admin) (permissions)))))
