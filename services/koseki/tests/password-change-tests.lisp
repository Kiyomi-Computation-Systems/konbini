(in-package #:konbini.service.koseki.tests)

;;;; The owner's change of a password (PWD-07, PWD-05). The helpers are prefixed CHANGE-; the world
;;;; and its helpers are of store-support.lisp and sign-in-tests.lisp.

(defun change-attempt! (world session-id &key (current *store-password*)
                                           (new "another password~~~"))
  "CHANGE-PASSWORD! of +STORE-SUBJECT+ with a ticket for \"hana\"."
  (let ((service (world-service world)))
    (change-password! service
                      (reserve-attempt! (koseki-attempt-budget service) +sign-in-address+
                                        :login-name "hana")
                      :subject +store-subject+ :session-id session-id
                      :current (make-password current) :new (make-password new)
                      :request-id +store-request-id+)))

(define-test a-changed-password-ends-every-session-of-the-account-and-of-no-other
  ;; ADR 0014, "every session is revoked and none is issued"; ADR 0012 AC 7.
  ;; WATCH IT FAIL: (b) the clearing of the sessions left out of INSTALL-PASSWORD!. The builder
  ;; writes and watches also (c), the unit of a wrong current password refunded
  (with-sign-in-world (world)
    (world-account! world)
    (world-account! world :subject +store-other-subject+ :login-name "ren")
    (let ((connection (world-connection world))
          (keys (koseki-verifier-keys (world-service world))))
      (change-sessions! connection keys)
      (is eq :changed (change-attempt! world (invariant-uuid 1)))
      (is equal (list (list (invariant-uuid 1) +store-now+) (list (invariant-uuid 2) +store-now+)
                      (list (invariant-uuid 3) nil))
          (query-rows connection "SELECT id, revoked_at_ms FROM sessions ORDER BY id"))
      (is = 2 (query-value connection "SELECT version FROM password_credentials WHERE subject = ?"
                           +store-subject+))
      (is equal (list (list "password_changed" "succeeded" +store-subject+ nil +store-subject+
                            +store-request-id+ +store-now+))
          (store-audit-rows connection))
      (is equal '() (world-events world)))))

(defun change-sessions! (connection keys)
  "Two sessions of +STORE-SUBJECT+ and one of +STORE-OTHER-SUBJECT+."
  (mapc (lambda (number subject)
          (store-session! connection keys (store-credential (invariant-uuid number))
                          :subject subject))
        '(1 2 3)
        (list +store-subject+ +store-subject+ +store-other-subject+)))

;;; The settlement table

(defparameter *change-new-password* "canary~~~new-password~~~")

(defun change-outcome (function)
  "What FUNCTION answers, or the type of the condition it signals."
  (handler-case (funcall function)
    (error (condition) (type-of condition))))

(defun change-run (world &key (session (invariant-uuid 1)) (current *store-password*)
                           (around #'funcall))
  "The outcome of one change as SESSION, made inside AROUND, a function of a function."
  (change-outcome (lambda ()
                    (funcall around
                             (lambda ()
                               (change-attempt! world session :current current
                                                              :new *change-new-password*))))))

(defparameter *change-rows*
  (flet ((plain (&rest options)
           (lambda (world) (apply #'change-run world options)))
         (before (statement)
           (lambda (world)
             (execute! (world-connection world) statement)
             (change-run world)))
         (between (&rest statements)
           (lambda (world)
             (change-run world
                         :around (lambda (next)
                                   (sessions-interposed
                                    (lambda ()
                                      (dolist (statement statements)
                                        (execute! (world-connection world) statement)))
                                    next)))))
         (aborting (name)
           (lambda (world)
             (change-run world :around (lambda (next) (sign-in-aborting name next))))))
    (let ((revoke "UPDATE sessions SET revoked_at_ms = 1")
          (replace "UPDATE password_credentials SET version = version + 1"))
      (list
       ;; the row, the attempt, what it answers, its hashing, and whether its units are :KEPT or
       ;; :REFUNDED
       (list "it succeeds" (plain) :changed '(:verify :hash) :refunded)
       (list "a wrong password" (plain :current "another password~~~") :rejected '(:verify) :kept)
       (list "a wrong password that the policy refuses" (plain :current "short") :rejected
             '(:verify) :kept)
       (list "a password too long to be normalized"
             (plain :current (make-string 2000 :initial-element #\x)) :rejected '(:verify) :kept)
       (list "no password" (before "DELETE FROM password_credentials") :unauthorized '() :kept)
       (list "a disabled account" (before "UPDATE accounts SET state = 'disabled'") :unauthorized
             '() :kept)
       (list "an account being deleted" (before "UPDATE accounts SET state = 'deletion-pending'")
             :unauthorized '() :kept)
       (list "another subject's session" (plain :session (invariant-uuid 3)) :unauthorized
             '(:verify :hash) :kept)
       (list "no such session" (plain :session (invariant-uuid 9)) :unauthorized '(:verify :hash)
             :kept)
       ;; MD-KOS-11: what the final transaction finds
       (list "its session revoked after the verification" (between revoke) :unauthorized
             '(:verify :hash) :kept)
       (list "its session expired after the verification"
             (between "UPDATE sessions SET last_used_at_ms = 1") :unauthorized '(:verify :hash) :kept)
       (list "disabled after the verification" (between "UPDATE accounts SET state = 'disabled'")
             :unauthorized '(:verify :hash) :kept)
       (list "its deletion admitted after the verification"
             (between "UPDATE accounts SET state = 'deletion-pending'") :unauthorized
             '(:verify :hash) :kept)
       (list "its password replaced after the verification" (between replace) :rejected
             '(:verify :hash) :kept)
       (list "its password gone after the verification"
             (between "DELETE FROM password_credentials") :rejected '(:verify :hash) :kept)
       ;; the session is asked before the version
       (list "both after the verification" (between replace revoke) :unauthorized
             '(:verify :hash) :kept)
       (list "disabled and replaced after the verification"
             (between replace "UPDATE accounts SET state = 'disabled'") :unauthorized
             '(:verify :hash) :kept)
       (list "no read" (aborting 'find-password-candidate) 'operation-aborted '() :refunded)
       (list "no connection"
             (lambda (world)
               (with-pooled-connection (connection (koseki-pool (world-service world)))
                 (true connection)
                 (change-run world)))
             'database-pool-exhausted '() :refunded)
       (list "no slot"
             (lambda (world)
               (with-hash-slot (slot (koseki-password-hasher (world-service world)))
                 (true slot)
                 (change-run world)))
             'hash-capacity-unavailable '() :refunded)
       (list "no hash of the new password" (aborting 'hash-password) 'operation-aborted
             '(:verify) :refunded)
       (list "no transaction" (aborting 'konbini.lib.sqlite:call-with-write-transaction)
             'operation-aborted '(:verify :hash) :refunded)
       (list "no event" (aborting 'append-audit-event!) 'operation-aborted '(:verify :hash)
             :refunded)
       (list "no commit"
             (lambda (world) (change-run world :around #'sign-in-uncommitted))
             'operation-aborted '(:verify :hash) :refunded)
       ;; "no later error ... refunds a failed guess"
       (list "an error after a wrong password"
             (lambda (world)
               (change-run world :current "another password~~~"
                                 :around (lambda (next)
                                           (sign-in-aborting 'log-service-event! next))))
             'operation-aborted '(:verify) :kept)))))

(defun change-call-with-row (function)
  "Call FUNCTION with each row of *CHANGE-ROWS* and a new world for it: an account with a password,
CHANGE-SESSIONS!, one hash slot and one pooled connection."
  (dolist (row *change-rows*)
    (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50
                                        :settings (("auth.max-concurrent-hashes" . 1)
                                                   ("auth.hash-wait-ms" . 100))))
      (world-account! world)
      (world-account! world :subject +store-other-subject+ :login-name "ren")
      (change-sessions! (world-connection world) (koseki-verifier-keys (world-service world)))
      (funcall function row world))))

(alexandria:define-constant +change-failed-event+
    (list :warn "password_change_failed" (cons "request_id" +store-request-id+)) :test #'equal)

(define-test each-end-of-a-password-change-keeps-or-refunds-its-units
  ;; ADR 0014 AC 50 and "Authentication budget"; MD-KOS-11. WATCH IT FAIL: (c) a wrong current
  ;; password refunded; the success settled :SIGNED-IN; the versions asked before the session; the
  ;; session not asked again; the event of a failure left out, or written for a condition
  (change-call-with-row
   (lambda (row world)
     (destructuring-bind (what run outcome calls units) row
       (let ((phcs (query-rows (world-connection world) "SELECT phc FROM password_credentials")))
         ;; a success leaves the one failure that was kept: 9 and not 10
         (is equal (cons outcome (ecase units (:kept '(8 97 9)) (:refunded '(9 98 9))))
             (world-rooms-after world "hana" (lambda () (funcall run world))) "~A" what)
         (is equal calls (world-calls world) "~A" what)
         (is equal (if (member outcome '(:unauthorized :rejected)) (list +change-failed-event+) '())
             (world-events world) "~A" what)
         (unless (eq :changed outcome)
           (is equal '() (store-audit-rows (world-connection world)) "~A" what)
           (true (subsetp (query-rows (world-connection world)
                                      "SELECT phc FROM password_credentials")
                          phcs :test #'equal)
                 "~A" what)
           (is = 0 (query-value (world-connection world)
                                "SELECT count(*) FROM sessions WHERE revoked_at_ms = ?"
                                +store-now+)
               "~A" what)))))))

(define-test a-session-of-a-sign-in-that-commits-during-a-change-ends-too
  ;; a sign-in that verified the old password and commits after the change's verification, before
  ;; its transaction. ADR 0014, "every session is revoked and none is issued".
  ;; WATCH IT FAIL: only the sessions read before the hash are ended
  (with-sign-in-world (world)
    (world-account! world)
    (world-account! world :subject +store-other-subject+ :login-name "ren")
    (let ((connection (world-connection world))
          (keys (koseki-verifier-keys (world-service world))))
      (change-sessions! connection keys)
      (is eq :changed
          (sessions-interposed
           (lambda ()
             (store-session! connection keys (store-credential (invariant-uuid 4))
                             :subject +store-subject+))
           (lambda () (change-attempt! world (invariant-uuid 1)))))
      (is equal (list (list (invariant-uuid 1) +store-now+) (list (invariant-uuid 2) +store-now+)
                      (list (invariant-uuid 3) nil) (list (invariant-uuid 4) +store-now+))
          (query-rows connection "SELECT id, revoked_at_ms FROM sessions ORDER BY id")))))

(define-test an-account-that-is-gone-changes-no-password
  (with-sign-in-world (world)
    (is eq :unauthorized (change-attempt! world (invariant-uuid 1)))
    (is equal '() (world-calls world))
    (is equal (list +change-failed-event+) (world-events world))))

(define-test a-current-password-the-policy-refuses-is-verified-and-rejected
  ;; WATCH IT FAIL: the policy not asked; or asked before the verification
  (dolist (password (list *blocklist-line* "short"))
    (with-sign-in-world (world)
      (world-account! world)
      (change-sessions-of-hana! world)
      (setf (gethash (first (world-credential-row world)) (fake-argon2-hashes (world-fake world)))
            (utf-8 password))
      (is eq :rejected (change-attempt! world (invariant-uuid 1) :current password))
      (is equal '(:verify) (world-calls world))
      (is = 1 (second (world-credential-row world))))))

(defun change-sessions-of-hana! (world)
  (store-session! (world-connection world) (koseki-verifier-keys (world-service world))
                  (store-credential (invariant-uuid 1))))

(define-test the-new-password-signs-in-and-the-old-one-does-not
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (let ((accounts (query-rows (world-connection world) "SELECT * FROM accounts")))
      (is eq :changed (change-attempt! world (invariant-uuid 1) :new *change-new-password*))
      ;; neither the revision nor the time of the account moves
      (is equal accounts (query-rows (world-connection world) "SELECT * FROM accounts")))
    (is eq :current (phc-standing (first (world-credential-row world))))
    ;; none was issued
    (is = 1 (query-value (world-connection world) "SELECT count(*) FROM sessions"))
    (is eq nil (world-attempt! world "hana" *store-password*))
    (is eq :signed-in
        (sign-in-outcome (lambda () (world-attempt! world "hana" *change-new-password*))))))

(define-test of-two-password-changes-at-once-one-succeeds
  ;; the second finds its session revoked: :UNAUTHORIZED, and the first one's password stands
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (is eq :unauthorized
        (sessions-interposed
         (lambda ()
           (is eq :changed (change-attempt! world (invariant-uuid 1) :new *change-new-password*)))
         (lambda () (change-attempt! world (invariant-uuid 1)))))
    (is = 2 (second (world-credential-row world)))
    (is = 1 (length (store-audit-rows (world-connection world))))
    (is eq :signed-in
        (sign-in-outcome (lambda () (world-attempt! world "hana" *change-new-password*))))))

(define-test no-connection-is-held-while-a-password-change-hashes
  ;; WATCH IT FAIL: the lease of the first read kept over the hashes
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
      (is eq :changed (change-attempt! world (invariant-uuid 1)))
      (is equal '((:hash . 1) (:verify . 1)) reads))))

(define-test a-password-change-takes-one-hash-slot
  ;; WATCHED: a second slot taken for the hash of the new password
  (with-sign-in-world (world)
    (let ((taken 0))
      (world-account! world)
      (change-sessions-of-hana! world)
      (sb-int:encapsulate 'call-with-hash-slot 'change-slots
                          (lambda (next &rest arguments)
                            (incf taken)
                            (apply next arguments)))
      (unwind-protect
           (is eq :changed (change-attempt! world (invariant-uuid 1)))
        (sb-int:unencapsulate 'call-with-hash-slot 'change-slots))
      (is = 1 taken))))

;;; What a password is installed by

(define-test a-password-is-installed-over-the-one-that-was-verified-alone
  ;; WATCH IT FAIL: the second CANDIDATE-CURRENT? left out; the version set and not advanced
  (with-sign-in-world (world)
    (world-account! world)
    (world-account! world :subject +store-other-subject+ :login-name "ren")
    (let* ((connection (world-connection world))
           (candidate (find-password-candidate connection +store-subject+))
           (phc (store-phc (world-fake world))))
      (change-sessions! connection (koseki-verifier-keys (world-service world)))
      (execute! connection "UPDATE password_credentials SET version = 4")
      (flet ((install! (candidate phc &optional (now (+ 3 +store-now+)))
               (with-write-transaction (connection)
                 (install-password! connection candidate phc now))))
        (fail (install! candidate phc) 'type-error)
        (let ((candidate (find-password-candidate connection +store-subject+)))
          (redaction-each (install! candidate m) (install! m phc) (install! candidate phc m)
                          (install-password! m candidate phc 1))
          ;; a hash of an obsolete profile, and no transaction
          (fail (install! candidate *sign-in-obsolete-phc*) 'type-error)
          (fail (install-password! connection candidate phc 1) 'type-error)
          (is equal '((4)) (query-rows connection
                                       "SELECT DISTINCT version FROM password_credentials"))
          (is equal '() (multiple-value-list (install! candidate phc)))
          (is equal (list (list +store-subject+ 5) (list +store-other-subject+ 4))
              (query-rows connection
                          "SELECT subject, version FROM password_credentials ORDER BY subject"))
          (is equal phc (query-value connection
                                     "SELECT phc FROM password_credentials WHERE subject = ?"
                                     +store-subject+))
          (is equal (list (+ 3 +store-now+) (+ 3 +store-now+) nil)
              (mapcar (lambda (number)
                        (third (store-session-times connection (invariant-uuid number))))
                      '(1 2 3)))
          ;; its callers append theirs
          (is equal '() (store-audit-rows connection)))))))

(define-test a-candidate-is-found-by-its-subject
  (with-sign-in-world (world)
    (let ((connection (world-connection world)))
      (is eq nil (find-password-candidate connection +store-subject+))
      (world-account! world :state "disabled")
      (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                 :state "deletion-pending")
      (flet ((slots (subject)
               (let ((candidate (find-password-candidate connection subject)))
                 (list (candidate-subject candidate) (candidate-state candidate)
                       (candidate-phc candidate) (candidate-version candidate)))))
        (is equal (list* +store-subject+ :disabled (world-credential-row world))
            (slots +store-subject+))
        (is equal (list +store-other-subject+ :deletion-pending nil nil)
            (slots +store-other-subject+)))
      (redaction-each (find-password-candidate m +store-subject+)
                      (find-password-candidate connection m)))))

;;; The secrets

(defun change-wiped? (password)
  (redaction-wiped? (lambda () (password-problem password (make-blocklist "")))))

(define-test both-passwords-are-wiped-however-a-change-ends
  ;; WATCH IT FAIL: wiped on a return alone; the current one alone
  (change-call-with-row
   (lambda (row world)
     (destructuring-bind (what run outcome &rest more) row
       (declare (ignore more))
       (let ((made (sign-in-made 'make-password
                                 (lambda () (is eq outcome (funcall run world) "~A" what)))))
         (is = 2 (length made) "~A" what)
         (true (every #'change-wiped? made) "~A" what))))))

(define-test a-change-shows-no-argument-in-the-wrong-place-and-wipes-the-others
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (let* ((service (world-service world))
           (budget (koseki-attempt-budget service))
           (made '()))
      (flet ((password ()
               (first (push (make-password *store-password*) made)))
             (reserved ()
               (reserve-attempt! budget +sign-in-address+ :login-name "hana")))
        (flet ((change! (&key (service service) (ticket (reserved)) (subject +store-subject+)
                           (session-id (invariant-uuid 1)) (current (password)) (new (password))
                           (request-id +store-request-id+))
                 (change-password! service ticket :subject subject :session-id session-id
                                                  :current current :new new
                                                  :request-id request-id)))
          (redaction-each (change! :service m) (change! :ticket m) (change! :subject m)
                          (change! :session-id m) (change! :current m) (change! :new m)
                          (change! :request-id m))))
      (is = 12 (length made))
      (true (every #'change-wiped? made))
      ;; the unit of the call without a service is held, since no budget was named
      (is = 9 (attempts-room! budget +sign-in-address+ "hana"))
      (is equal '() (world-calls world)))))

(define-test a-stored-hash-nobody-can-verify-is-an-error-of-a-change-too
  (with-sign-in-world (world)
    (world-account! world :phc "canary~~~phc")
    (change-sessions-of-hana! world)
    (sign-in-silent-condition 'password-hash-unacceptable
                              (lambda () (change-attempt! world (invariant-uuid 1))))
    (is = 10 (attempts-room! (koseki-attempt-budget (world-service world)) +sign-in-address+
                             "hana"))))

(define-test nothing-a-password-change-leaves-behind-holds-a-secret
  ;; WATCH IT FAIL: either password in the event of a failure
  (with-sign-in-world (world)
    (world-account! world)
    (change-sessions-of-hana! world)
    (let ((search (make-canary-search (cons (make-canary "new-password" *change-new-password*)
                                            (koseki-canaries)))))
      (flet ((change! (current)
               (change-attempt! world (invariant-uuid 1) :current current
                                                         :new *change-new-password*)))
        (is eq :rejected (change! "canary~~~password~~~ but another"))
        (dolist (failing (list (lambda (next) (sign-in-aborting 'append-audit-event! next))
                               #'sign-in-uncommitted
                               (lambda (next)
                                 (execute! (world-connection world) "CREATE TRIGGER no_row BEFORE UPDATE ON password_credentials BEGIN SELECT RAISE(ABORT, 'no'); END")
                                 (funcall next))))
          (let ((condition (handler-case (funcall failing (lambda () (change! *store-password*)))
                             (error (condition) condition))))
            (true (typep condition 'error))
            (is equal '() (search-condition search condition))
            (dolist (phc (alexandria:hash-table-keys (fake-argon2-hashes (world-fake world))))
              (false (search phc (princ-to-string condition))))))
        (execute! (world-connection world) "DROP TRIGGER no_row")
        (is eq :changed (change! *store-password*)))
      (is = 1 (length (world-events world)))
      (is equal '() (search-log search (world-recorder world)))
      (close-connection! (world-connection world))
      (true (store-log-held? (world-path world)))
      (is equal '() (search-database search (world-path world))))))

;;; The validator of the route

(defun change-judged (service text)
  "What the validator of SERVICE makes of the body TEXT: its value, or the code of the refusal and
each issue as (CODE POINTER)."
  (multiple-value-bind (outcome value)
      (funcall (password-change-validator service) nil nil (parse-json (utf-8 text)))
    (if (eq :pass outcome)
        value
        (cons (konbini.lib.http:refusal-code value)
              (mapcar (lambda (issue)
                        (is eq :body (konbini.lib.http:issue-location issue))
                        (list (konbini.lib.http:issue-code issue)
                              (konbini.lib.http:issue-pointer issue)))
                      (konbini.lib.http:refusal-issues value))))))

(defun change-body (current new)
  (write-json (json-object-from-alist (list (cons "current_password" current)
                                            (cons "new_password" new)))))

(define-test a-body-that-is-no-password-change-is-refused-member-by-member
  ;; the owner, MD-KOS-19. WATCH IT FAIL: the current password judged by the policy; one code for
  ;; the length and the list; the length counted before NFC
  (with-sign-in-world (world)
    (let ((service (world-service world)))
      (flet ((text (count &optional (character #\x))
               (make-string count :initial-element character))
             (accents (count)
               (with-output-to-string (out)
                 (dotimes (index count) (format out "e~C" (code-char #x301))))))
        (dolist (row (list (list "[]" '("validation_error" ("not_an_object" "")))
                           (list "7" '("validation_error" ("not_an_object" "")))
                           (list "{}" '("validation_error" ("required" "/current_password")
                                        ("required" "/new_password")))
                           (list "{\"current_password\":null,\"new_password\":[\"x\"]}"
                                 '("validation_error" ("not_a_string" "/current_password")
                                   ("not_a_string" "/new_password")))
                           (list (format nil "{\"current_password\":\"x\",\"new_password\":\"~A\",\"login_name\":\"hana\"}"
                                         (text 20))
                                 '("validation_error" ("unknown_member" "/login_name")))
                           (list (change-body "x" (text 14))
                                 '("validation_error" ("out_of_range" "/new_password")))
                           (list (change-body "x" (text 257))
                                 '("validation_error" ("out_of_range" "/new_password")))
                           (list (change-body "x" (text 2000))
                                 '("validation_error" ("out_of_range" "/new_password")))
                           (list (change-body "x" (accents 14))
                                 '("validation_error" ("out_of_range" "/new_password")))
                           (list (change-body "x" (string-upcase *blocklist-line*))
                                 '("validation_error" ("password_blocked" "/new_password")))
                           (list "{\"new_password\":\"short\"}"
                                 '("validation_error" ("required" "/current_password")
                                   ("out_of_range" "/new_password")))))
          (is equal (second row) (change-judged service (first row)) "~A" (first row)))
        ;; the current one is anything, and both pass as the strings they were
        (dolist (current (list "" "short" *blocklist-line* (text 2000)))
          (dolist (new (list (text 15) (text 256) (accents 15)))
            (is equal (list current new) (change-judged service (change-body current new)))))))))

(define-test the-password-that-the-validator-makes-is-wiped-and-not-shown
  ;; WATCH IT FAIL: the PASSWORD made to ask left; the value put into a detail
  (with-sign-in-world (world)
    (let ((validate (password-change-validator (world-service world))))
      (dolist (new (list "canary~~~short" *blocklist-line* *store-password*))
        (let* ((refusal nil)
               (made (sign-in-made 'make-password
                                   (lambda ()
                                     (setf refusal
                                           (nth-value 1 (funcall validate nil nil
                                                                 (parse-json
                                                                  (utf-8 (change-body "canary~~~" new))))))))))
          (is = 1 (length made))
          (true (every #'change-wiped? made))
          (when (typep refusal 'konbini.lib.http:refusal)
            (dolist (issue (konbini.lib.http:refusal-issues refusal))
              (false (search "canary" (konbini.lib.http:issue-detail issue))))))))))

;;; The admission

(defun change-admitted (service &optional (subject +store-subject+))
  "ADMIT-PASSWORD-CHANGE! with interrupts held off, as the library calls it."
  (sb-sys:without-interrupts (admit-password-change! service subject +sign-in-address+)))

(define-test a-password-change-counts-against-the-two-keys-of-a-sign-in
  ;; ADR 0014, "Authentication budget". WATCH IT FAIL: the subject taken for the login name
  (with-sign-in-world (world :slice '(:settings (("auth.max-failures-per-login-and-client" . 3))))
    (world-account! world)
    (let* ((service (world-service world))
           (budget (koseki-attempt-budget service)))
      (multiple-value-bind (outcome ticket) (change-admitted service)
        (is eq :pass outcome)
        (is = 2 (attempts-room! budget +sign-in-address+ "hana"))
        (is = 99 (attempts-room! budget +sign-in-address+))
        (is = 3 (attempts-room! budget "198.51.100.1" "hana"))
        (true (settle-attempt! budget ticket :failed)))
      ;; two failed sign-ins more, and the change is refused with nothing reserved
      (attempts-fail! budget 2 +sign-in-address+ "hana")
      (multiple-value-bind (outcome refusal) (change-admitted service)
        (is eq :refuse outcome)
        (is equal '("rate_limited" 900)
            (list (konbini.lib.http:refusal-code refusal)
                  (konbini.lib.http:refusal-retry-after refusal))))
      (is = 97 (attempts-room! budget +sign-in-address+)))))

(define-test a-change-for-an-account-that-is-gone-counts-against-the-client-alone
  (with-sign-in-world (world)
    (let ((budget (koseki-attempt-budget (world-service world))))
      (is eq :pass (change-admitted (world-service world)))
      (is = 1 (tracked-entry-count budget))
      (is = 99 (attempts-room! budget +sign-in-address+)))))

(define-test an-admission-that-gets-no-connection-ends-and-reserves-nothing
  ;; a pool of one that is leased, with interrupts held off: the wait is the pool's own and ends.
  ;; WATCH IT FAIL: the unit reserved before the read
  (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 200))
    (world-account! world)
    (let* ((service (world-service world))
           (pool (koseki-pool service))
           (budget (koseki-attempt-budget service)))
      (with-pooled-connection (connection pool)
        (true connection)
        (multiple-value-bind (outcome milliseconds)
            (milliseconds-of
             (lambda ()
               (fake-argon2-finish (fake-argon2-spawn (lambda () (change-admitted service))))))
          (is equal '(:signalled database-pool-exhausted) outcome)
          (true (>= milliseconds 200) "~D ms" milliseconds)))
      (is = 0 (tracked-entry-count budget))
      ;; and the one connection serves the next, and is back after it
      (is eq :pass (change-admitted service))
      (is = 1 (with-pooled-connection (connection pool) (query-value connection "SELECT 1"))))))

(define-test no-connection-is-held-while-a-password-change-reserves
  ;; a pool of one, which the reservation asks for itself. WATCH IT FAIL: the connection kept while
  ;; the unit is reserved
  (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50))
    (world-account! world)
    (let* ((service (world-service world))
           (pool (koseki-pool service))
           (reads '()))
      (sb-int:encapsulate 'reserve-attempt! 'change-reserves
                          (lambda (next &rest arguments)
                            (with-pooled-connection (connection pool)
                              (push (query-value connection "SELECT 1") reads))
                            (apply next arguments)))
      (unwind-protect (is eq :pass (change-admitted service))
        (sb-int:unencapsulate 'reserve-attempt! 'change-reserves))
      (is equal '(1) reads))))

(define-test an-admission-that-waits-for-the-one-connection-goes-on-when-it-is-back
  ;; WATCH IT FAIL: the budget's lock taken before the connection
  (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 20000))
    (world-account! world)
    (let* ((service (world-service world))
           (pool (koseki-pool service))
           (thread nil))
      (with-pooled-connection (connection pool)
        (true connection)
        (setf thread (fake-argon2-spawn (lambda () (values (change-admitted service)))))
        (true (change-until (lambda () (plusp (konbini.lib.sqlite:pool-waiter-count pool)))))
        ;; another client's sign-in is admitted meanwhile
        (is = 10 (attempts-room! (koseki-attempt-budget service) "198.51.100.1" "ren")))
      (is equal '(:pass) (fake-argon2-finish thread)))))

(defun change-until (function)
  "True once FUNCTION is, NIL when it is not within *FAKE-ARGON2-LIMIT-SECONDS*."
  (let ((end (+ (get-internal-real-time)
                (* *fake-argon2-limit-seconds* internal-time-units-per-second))))
    (nlet next ()
      (cond ((funcall function) t)
            ((> (get-internal-real-time) end) nil)
            (t (sb-thread:thread-yield) (next))))))
