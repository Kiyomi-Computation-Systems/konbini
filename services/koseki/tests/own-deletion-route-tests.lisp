(in-package #:konbini.service.koseki.tests)

;;;; POST /me/deletion without the application (WP34): src/http/own-deletion-route.lisp. The answers over
;;;; HTTP are in the application's koseki-deletion-tests.lisp.

(define-test the-body-of-an-own-deletion-is-the-present-password-alone
  ;; ADR 0014, "Public API". A refused body never reaches the budget, and no issue holds a value.
  ;; THE DEFECT TO PLANT: a missing member passed as NIL
  (flet ((judged (text)
           (multiple-value-list
            (funcall (own-deletion-validator) nil '() (parse-json (utf-8 text))))))
    (is equal (list :pass "canary~~~password~~~")
        (judged "{\"current_password\":\"canary~~~password~~~\"}"))
    (dolist (text '("{}" "{\"current_password\":5}" "{\"current_password\":\"a\",\"reason\":\"b\"}"))
      (is eq :refuse (first (judged text)) "~A" text))))

(define-test an-own-deletion-ends-the-session-and-hashes-once
  ;; KAC-09; ADR 0012 AC 2; the settlement of ADR 0014 AC 21.
  ;; WATCHED: the ticket kept after an accepted request
  (with-sign-in-world (world)
    (let ((connection (world-connection world))
          (service (world-service world)))
      (store-account! connection :phc (store-phc (world-fake world)))
      (store-session! connection (koseki-verifier-keys service) (store-credential))
      (setf (fake-argon2-calls (world-fake world)) '())
      (let ((budget (koseki-attempt-budget service)))
        (is eq :accepted
            (values (delete-own-account! service
                                         (reserve-attempt! budget "10.0.0.1" :login-name "hana")
                                         :subject +store-subject+
                                         :session-id *canary-credential-id*
                                         :current (make-password *store-password*)
                                         :request-id +store-request-id+)))
        (is = 0 (tracked-entry-count budget)))
      (is = 1 (length (fake-argon2-calls (world-fake world))))
      (is equal "deletion-pending" (values (query-value connection "SELECT state FROM accounts")))
      (is equal "owner" (values (query-value connection
                                             "SELECT requested_by FROM deletion_operations"))))))

;;; The settlement table. The helpers are prefixed OWN-DELETION-; the world and its helpers are of
;;; sign-in-tests.lisp, and CHANGE-SESSIONS! of password-change-tests.lisp

(defun own-deletion-attempt! (world &key (session (invariant-uuid 1)) (current *store-password*))
  "The values of DELETE-OWN-ACCOUNT! of +STORE-SUBJECT+, with a ticket for \"hana\", as a list."
  (let ((service (world-service world)))
    (multiple-value-list
     (delete-own-account! service
                          (reserve-attempt! (koseki-attempt-budget service) +sign-in-address+
                                            :login-name "hana")
                          :subject +store-subject+ :session-id session
                          :current (make-password current) :request-id +store-request-id+))))

(defun own-deletion-run (world &key (session (invariant-uuid 1)) (current *store-password*)
                                 (around #'funcall))
  "The outcome of one attempt, made inside AROUND, a function of a function, or the type of its condition."
  (change-outcome (lambda ()
                    (first (funcall around
                                    (lambda ()
                                      (own-deletion-attempt! world :session session
                                                                   :current current)))))))

(alexandria:define-constant +own-deletion-administrator+
    (format nil "INSERT INTO account_permissions VALUES ('~A', 'admin')" +store-subject+)
  :test #'string= :documentation "Makes Hana the one administrator there is.")

(defparameter *own-deletion-rows*
  (flet ((plain (&rest options)
           (lambda (world) (apply #'own-deletion-run world options)))
         (before (statement)
           (lambda (world)
             (execute! (world-connection world) statement)
             (own-deletion-run world)))
         (between (&rest statements)
           (lambda (world)
             (own-deletion-run
              world :around (lambda (next)
                              (sessions-interposed
                               (lambda ()
                                 (dolist (statement statements)
                                   (execute! (world-connection world) statement)))
                               next)))))
         (aborting (name)
           (lambda (world)
             (own-deletion-run world :around (lambda (next) (sign-in-aborting name next))))))
    (let ((revoke "UPDATE sessions SET revoked_at_ms = 1")
          (replace "UPDATE password_credentials SET version = version + 1")
          (disable "UPDATE accounts SET state = 'disabled'"))
      (list
       ;; the row, the attempt, what it answers, its hashing, and whether its units are :KEPT or
       ;; :REFUNDED: each as the row of the same name of *CHANGE-ROWS*
       (list "it is accepted" (plain) :accepted '(:verify) :refunded)
       (list "a wrong password" (plain :current "another password~~~") :rejected '(:verify) :kept)
       (list "a wrong password that the policy refuses" (plain :current "short") :rejected
             '(:verify) :kept)
       (list "no password" (before "DELETE FROM password_credentials") :unauthorized '() :kept)
       (list "a disabled account" (before disable) :unauthorized '() :kept)
       (list "an account being deleted" (before "UPDATE accounts SET state = 'deletion-pending'")
             :unauthorized '() :kept)
       (list "another subject's session" (plain :session (invariant-uuid 3)) :unauthorized
             '(:verify) :kept)
       (list "no such session" (plain :session (invariant-uuid 9)) :unauthorized '(:verify) :kept)
       ;; MD-KOS-11: what the final transaction finds
       (list "its session revoked after the verification" (between revoke) :unauthorized
             '(:verify) :kept)
       (list "its session expired after the verification"
             (between "UPDATE sessions SET last_used_at_ms = 1") :unauthorized '(:verify) :kept)
       (list "disabled after the verification" (between disable) :unauthorized '(:verify) :kept)
       (list "its deletion admitted after the verification"
             (between "UPDATE accounts SET state = 'deletion-pending'") :unauthorized '(:verify)
             :kept)
       (list "its password replaced after the verification" (between replace) :rejected
             '(:verify) :kept)
       (list "its password gone after the verification"
             (between "DELETE FROM password_credentials") :rejected '(:verify) :kept)
       ;; the session and the account are asked before the version, and both before the guard
       (list "both after the verification" (between replace revoke) :unauthorized '(:verify) :kept)
       (list "disabled and replaced after the verification" (between replace disable)
             :unauthorized '(:verify) :kept)
       (list "replaced, and the last administrator" (between replace +own-deletion-administrator+)
             :rejected '(:verify) :kept)
       ;; the owner's answer 13A
       (list "the last administrator" (before +own-deletion-administrator+) :last-admin '(:verify)
             :refunded)
       (list "the last administrator since the verification"
             (between +own-deletion-administrator+) :last-admin '(:verify) :refunded)
       (list "no read" (aborting 'find-password-candidate) 'operation-aborted '() :refunded)
       (list "no connection"
             (lambda (world)
               (with-pooled-connection (connection (koseki-pool (world-service world)))
                 (true connection)
                 (own-deletion-run world)))
             'database-pool-exhausted '() :refunded)
       (list "no slot"
             (lambda (world)
               (with-hash-slot (slot (koseki-password-hasher (world-service world)))
                 (true slot)
                 (own-deletion-run world)))
             'hash-capacity-unavailable '() :refunded)
       (list "no transaction" (aborting 'konbini.lib.sqlite:call-with-write-transaction)
             'operation-aborted '(:verify) :refunded)
       (list "no event" (aborting 'append-audit-event!) 'operation-aborted '(:verify) :refunded)
       (list "no commit"
             (lambda (world) (own-deletion-run world :around #'sign-in-uncommitted))
             'operation-aborted '(:verify) :refunded)
       ;; "no later error ... refunds a failed guess"
       (list "an error after a wrong password"
             (lambda (world)
               (own-deletion-run world :current "another password~~~"
                                       :around (lambda (next)
                                                 (sign-in-aborting 'log-service-event! next))))
             'operation-aborted '(:verify) :kept)))))

(defun own-deletion-call-with-row (function)
  "Call FUNCTION with each row of *OWN-DELETION-ROWS* and a new world for it: Hana and Ren with a password
each, CHANGE-SESSIONS!, one hash slot and one pooled connection."
  (dolist (row *own-deletion-rows*)
    (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50
                                        :settings (("auth.max-concurrent-hashes" . 1)
                                                   ("auth.hash-wait-ms" . 100))))
      (world-account! world)
      (world-account! world :subject +store-other-subject+ :login-name "ren")
      (change-sessions! (world-connection world) (koseki-verifier-keys (world-service world)))
      (funcall function row world))))

(define-test each-end-of-an-own-deletion-keeps-or-refunds-its-units
  ;; ADR 0014 AC 21 and "Authentication budget"; PWD-05; MD-KOS-11; the owner's answer 13A.
  ;; WATCHED: a wrong password refunded; the last administrator's unit kept; the session
  ;; not asked again; the event of a failure left out. THE DEFECTS TO PLANT: the version asked before
  ;; the session; the event written for the last administrator
  (own-deletion-call-with-row
   (lambda (row world)
     (destructuring-bind (what run outcome calls units) row
       ;; a success leaves the one failure that was kept: 9 and not 10
       (is equal (cons outcome (ecase units (:kept '(8 97 9)) (:refunded '(9 98 9))))
           (world-rooms-after world "hana" (lambda () (funcall run world))) "~A" what)
       (is equal calls (world-calls world) "~A" what)
       (is equal (if (member outcome '(:unauthorized :rejected))
                     (list (list :warn "deletion_request_failed"
                                 (cons "request_id" +store-request-id+)))
                     '())
           (world-events world) "~A" what)
       (let ((connection (world-connection world)))
         (unless (eq :accepted outcome)
           (is equal '() (store-audit-rows connection) "~A" what)
           (is = 0 (query-value connection "SELECT count(*) FROM deletion_operations") "~A" what)
           (is = 0 (query-value connection
                                "SELECT count(*) FROM sessions WHERE revoked_at_ms = ?"
                                +store-now+)
               "~A" what)))))))

(define-test an-accepted-own-deletion-has-the-participants-of-the-build-and-its-owner-as-actor
  ;; KAC-09 with DEL-01. WATCHED: no participant; the trigger of an administrator. THE DEFECT TO
  ;; PLANT: another identifier answered than the one that was stored
  (with-sign-in-world (world)
    (world-account! world)
    (world-account! world :subject +store-other-subject+ :login-name "ren")
    (let ((connection (world-connection world))
          (service (world-service world)))
      (setf (slot-value service 'konbini.service.koseki::deletion-participants) +deletion-build+)
      (change-sessions! connection (koseki-verifier-keys service))
      (destructuring-bind (outcome operation) (own-deletion-attempt! world)
        (is eq :accepted outcome)
        (is equal (list (list operation +store-subject+ "owner" "pending" +store-now+ +store-now+))
            (query-rows connection "SELECT id, subject, requested_by, state, next_due_ms, created_at_ms FROM deletion_operations"))
        (is equal '(("archives" "unacknowledged" 0 nil) ("reader" "unacknowledged" 0 nil))
            (deletion-participant-rows connection operation))
        (is equal (list (list "deletion_requested" "succeeded" +store-subject+ operation
                              +store-subject+ +store-request-id+ +store-now+))
            (store-audit-rows connection)))
      ;; both sessions of Hana's, and not Ren's
      (is equal (list +store-now+ +store-now+ nil)
          (mapcar (lambda (number)
                    (third (store-session-times connection (invariant-uuid number))))
                  '(1 2 3)))
      ;; the same again, as after an answer that was lost: refused, and nothing more is made
      (is equal '(:unauthorized nil) (own-deletion-attempt! world))
      (is = 1 (query-value connection "SELECT count(*) FROM deletion_operations")))))

(define-test an-own-deletion-whose-any-write-fails-leaves-nothing-and-counts-nothing
  (with-sign-in-world (world)
    (world-account! world :permissions '("admin"))
    (world-account! world :subject +store-other-subject+ :login-name "ada" :permissions '("admin"))
    (let* ((connection (world-connection world))
           (service (world-service world))
           (keys (koseki-verifier-keys service)))
      (setf (slot-value service 'konbini.service.koseki::deletion-participants) +deletion-build+)
      (store-session! connection keys (store-credential (invariant-uuid 1)))
      (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 2)))
      (store-setup-token! connection keys (store-token-credential :setup-token (invariant-uuid 3)))
      (let ((before (admission-rows connection)))
        (dolist (write +admission-writes+)
          (execute! connection (format nil "CREATE TRIGGER no_write BEFORE ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                                       write))
          (fail (own-deletion-attempt! world) 'konbini.lib.sqlite:database-error)
          (execute! connection "DROP TRIGGER no_write")
          (is equalp before (admission-rows connection) "~A" write))
        (is = 0 (tracked-entry-count (koseki-attempt-budget service)))
        (is eq :accepted (first (own-deletion-attempt! world)))))))

(define-test a-password-the-policy-refuses-deletes-nothing-though-it-is-the-account-s
  ;; PWD-05, "policy rejection", as a change of the password has it.
  ;; WATCHED: the policy not asked. THE DEFECT TO PLANT: asked before the verification
  (dolist (password (list *blocklist-line* "short"))
    (with-sign-in-world (world)
      (world-account! world)
      (change-sessions-of-hana! world)
      (setf (gethash (first (world-credential-row world)) (fake-argon2-hashes (world-fake world)))
            (utf-8 password))
      (is equal '(:rejected nil) (own-deletion-attempt! world :current password))
      (is equal '(:verify) (world-calls world)))))

(define-test no-connection-is-held-while-an-own-deletion-hashes
  ;; THE DEFECT TO PLANT: the lease of the first read kept over the hash
  (let ((pool nil)
        (reads '()))
    (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50)
                               :before (lambda (call)
                                         (when pool
                                           (push (cons call
                                                       (with-pooled-connection (connection pool)
                                                         (query-value connection "SELECT 1")))
                                                 reads))))
      (world-account! world)
      (change-sessions-of-hana! world)
      (setf pool (koseki-pool (world-service world)))
      (is eq :accepted (first (own-deletion-attempt! world)))
      (is equal '((:verify . 1)) reads))))

;;; Its races

(define-test an-own-deletion-and-an-administrator-s-at-once-make-one-operation-in-either-order
  ;; The plan, 4.6. The later one is 401, or is told of the first
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (is equal '(:unauthorized nil)
        (sessions-interposed
         (lambda ()
           (is equal (list :accepted (invariant-uuid 50)) (admission-admit! world +store-subject+)))
         (lambda () (own-deletion-attempt! world))))
    (is equal (list (list (invariant-uuid 50) "administrator"))
        (query-rows (world-connection world) "SELECT id, requested_by FROM deletion_operations")))
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (let* ((own '())
           (told (sessions-interposed
                  (lambda () (setf own (own-deletion-attempt! world)))
                  (lambda () (admission-request! (world-connection world))))))
      (is eq :accepted (first own))
      (is equal (list :existing-operation (second own)) told)
      (is equal '(("owner"))
          (query-rows (world-connection world) "SELECT requested_by FROM deletion_operations"))
      (is = 1 (length (store-audit-rows (world-connection world)))))))

(define-test of-two-own-deletions-at-once-one-is-accepted
  ;; both have verified the password before either writes
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (flet ((ask () (values-list (own-deletion-attempt! world))))
      (is equal '(:accepted :unauthorized)
          (sort (mapcar #'first (admission-at-once #'ask #'ask)) #'string<)))
    (is = 1 (query-value (world-connection world) "SELECT count(*) FROM deletion_operations"))
    ;; the one failure is kept, the other unit is given back
    (is = 9 (attempts-room! (koseki-attempt-budget (world-service world)) +sign-in-address+
                            "hana"))))

(define-test of-two-last-administrators-who-leave-at-once-one-stays
  ;; ADR 0012 AC 14
  (with-sign-in-world (world)
    (world-account! world :permissions '("admin"))
    (world-account! world :subject +store-other-subject+ :login-name "ada" :permissions '("admin"))
    (change-sessions-of-hana! world)
    (is equal '(:accepted :last-admin)
        (sort (mapcar #'first
                      (admission-at-once
                       (lambda () (values-list (own-deletion-attempt! world)))
                       (admission-pooled-request world +store-other-subject+ +store-other-subject+
                                                 60)))
              #'string<))
    (is = 1 (query-value (world-connection world)
                         "SELECT count(*) FROM accounts WHERE state = 'active'"))))

;;; The secrets

(define-test the-password-is-wiped-however-an-own-deletion-ends
  ;; WATCHED: never wiped. THE DEFECT TO PLANT: wiped on a return alone
  (own-deletion-call-with-row
   (lambda (row world)
     (destructuring-bind (what run outcome &rest more) row
       (declare (ignore more))
       (let ((made (sign-in-made 'make-password
                                 (lambda () (is eq outcome (funcall run world) "~A" what)))))
         (is = 1 (length made) "~A" what)
         (true (every #'change-wiped? made) "~A" what))))))

(define-test an-own-deletion-shows-no-argument-in-the-wrong-place-and-wipes-the-password
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (let* ((service (world-service world))
           (budget (koseki-attempt-budget service))
           (made '()))
      (flet ((password () (first (push (make-password *store-password*) made)))
             (reserved () (reserve-attempt! budget +sign-in-address+ :login-name "hana")))
        (flet ((delete! (&key (service service) (ticket (reserved)) (subject +store-subject+)
                           (session-id (invariant-uuid 1)) (current (password))
                           (request-id +store-request-id+))
                 (delete-own-account! service ticket :subject subject :session-id session-id
                                                     :current current :request-id request-id)))
          (redaction-each (delete! :service m) (delete! :ticket m) (delete! :subject m)
                          (delete! :session-id m) (delete! :current m) (delete! :request-id m))))
      (is = 5 (length made))
      (true (every #'change-wiped? made))
      ;; the unit of the call without a service is held, since no budget was named
      (is = 9 (attempts-room! budget +sign-in-address+ "hana"))
      (is equal '() (world-calls world)))))

(define-test nothing-an-own-deletion-leaves-behind-holds-a-secret-or-a-name
  ;; THE DEFECTS TO PLANT: the password in the event of a failure; the login name in the audit event
  (with-sign-in-world (world)
    (let ((connection (world-connection world))
          (search (make-canary-search (cons (make-canary "login-name" "canary~~~login-name")
                                            (koseki-canaries)))))
      (world-account! world :login-name "canary~~~login-name")
      (change-sessions-of-hana! world)
      (flet ((failing (around)
               (let ((condition (handler-case (funcall around
                                                       (lambda () (own-deletion-attempt! world)))
                                  (error (condition) condition))))
                 (true (typep condition 'error))
                 (is equal '() (search-condition search condition)))))
        (is eq :rejected
            (first (own-deletion-attempt! world :current "canary~~~password~~~ but another")))
        (failing (lambda (next) (sign-in-aborting 'append-audit-event! next)))
        (failing #'sign-in-uncommitted)
        (execute! connection "CREATE TRIGGER no_row BEFORE INSERT ON deletion_operations BEGIN SELECT RAISE(ABORT, 'no'); END")
        (failing #'funcall)
        (execute! connection "DROP TRIGGER no_row")
        (is eq :accepted (first (own-deletion-attempt! world))))
      (is = 1 (length (world-events world)))
      (is equal '() (search-log search (world-recorder world)))
      ;; the name stands in the account until the finalization, and nowhere else
      (is equal '("accounts")
          (mapcar #'first
                  (remove-if-not (lambda (table)
                                   (search "canary~~~login-name" (prin1-to-string (second table))))
                                 (admission-rows connection))))
      (close-connection! connection)
      (true (store-log-held? (world-path world)))
      (is equal '() (search-database (make-canary-search (koseki-canaries))
                                     (world-path world))))))

;;; The validator of the route

(define-test each-body-that-is-no-own-deletion-is-refused-with-its-issue-and-no-value
  ;; THE DEFECTS TO PLANT: the present password judged by the policy; its text in a detail
  (flet ((judged (text)
           (multiple-value-bind (outcome value)
               (funcall (own-deletion-validator) nil nil (parse-json (utf-8 text)))
             (if (eq :pass outcome)
                 value
                 (cons (konbini.lib.http:refusal-code value)
                       (mapcar (lambda (issue)
                                 (is eq :body (konbini.lib.http:issue-location issue))
                                 (false (search "canary" (konbini.lib.http:issue-detail issue)))
                                 (list (konbini.lib.http:issue-code issue)
                                       (konbini.lib.http:issue-pointer issue)))
                               (konbini.lib.http:refusal-issues value)))))))
    (dolist (row '(("[]" ("not_an_object" ""))
                   ("7" ("not_an_object" ""))
                   ("{}" ("required" "/current_password"))
                   ("{\"current_password\":null}" ("not_a_string" "/current_password"))
                   ("{\"current_password\":[\"canary\"]}" ("not_a_string" "/current_password"))
                   ("{\"current_password\":\"canary\",\"new_password\":\"canary\"}"
                    ("unknown_member" "/new_password"))))
      (is equal (cons "validation_error" (rest row)) (judged (first row)) "~A" (first row)))
    ;; the present one is anything, and passes as the string it was
    (dolist (current (list "" "short" *blocklist-line* (make-string 2000 :initial-element #\x)))
      (is equal current
          (judged (write-json (json-object-from-alist (list (cons "current_password" current)))))))))
