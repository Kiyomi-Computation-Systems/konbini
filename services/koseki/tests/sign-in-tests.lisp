(in-package #:konbini.service.koseki.tests)

;;;; Signing in, without HTTP.

(define-test every-failed-sign-in-costs-one-verification-and-says-nothing
  ;; WATCHED: no dummy verification for an unknown name (the plan's first watched failure of WP24)
  (with-database (path)
    (let ((fake (make-fake-argon2)))
      (call-with-opening
       (lambda (open) (declare (ignore open)) (fake-argon2-value fake))
       (lambda ()
         (let ((service (service-at path))
               (ledger (make-handle-ledger)))
           (unwind-protect
                (progn
                  (start-service! service (open-context) ledger)
                  (with-connection (connection path)
                    (store-account! connection :phc (store-phc fake))
                    (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                               :state "disabled" :phc (store-phc fake)))
                  (flet ((attempt! (login-name password)
                           (let ((calls (length (fake-argon2-calls fake)))
                                 (ticket (reserve-attempt! (koseki-attempt-budget service)
                                                           "192.0.2.1" :login-name login-name)))
                             (list (sign-in! service ticket login-name (make-password password)
                                             +store-request-id+)
                                   (- (length (fake-argon2-calls fake)) calls)))))
                    (is equal '(nil 1) (attempt! "nobody" *store-password*))
                    (is equal '(nil 1) (attempt! "hana" "another password~~~"))
                    (is equal '(nil 1) (attempt! "ren" *store-password*))
                    (destructuring-bind (session calls) (attempt! "hana" *store-password*)
                      (is = 1 calls)
                      (is equal +store-subject+ (session-subject session)))))
             (stop-and-release! service ledger))))))))

;;; A started service, and one attempt with everything that could be asked of it afterwards. The
;;; helpers are prefixed SIGN-IN-.

(alexandria:define-constant +sign-in-address+ "192.0.2.1" :test #'string=)

(defparameter *sign-in-obsolete-phc*
  "$argon2id$v=19$m=32768,t=3,p=4$MDEyMzQ1Njc4OWFiY2RlZg$001AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"
  "A hash of an obsolete profile that is accepted.")

(defun world-account! (world &rest options &key (obsolete? nil) &allow-other-keys)
  "STORE-ACCOUNT! with the password *STORE-PASSWORD*, unless OPTIONS give :PHC, hashed under an
obsolete profile when OBSOLETE?."
  (let ((phc (if obsolete? *sign-in-obsolete-phc* (store-phc (world-fake world)))))
    (setf (gethash phc (fake-argon2-hashes (world-fake world))) (utf-8 *store-password*)
          (fake-argon2-calls (world-fake world)) '())
    (apply #'store-account! (world-connection world)
           (append (alexandria:remove-from-plist options :obsolete?) (list :phc phc)))))

(defun world-attempt! (world login-name password &key (request-id +store-request-id+))
  "The values of one admitted sign-in from +SIGN-IN-ADDRESS+."
  (let* ((service (world-service world))
         (ticket (reserve-attempt! (koseki-attempt-budget service) +sign-in-address+
                                   :login-name login-name)))
    (true ticket "~A was not admitted" login-name)
    (sign-in! service ticket login-name (make-password password) request-id)))

(defun world-calls (world)
  "What was hashed, in order."
  (reverse (fake-argon2-calls (world-fake world))))

(defun world-events (world)
  (authentication-events (world-recorder world)))

(alexandria:define-constant +sign-in-failed-event+
    (list :warn "sign_in_failed" (cons "request_id" +store-request-id+)) :test #'equal)

(defun sign-in-outcome (function)
  ":SIGNED-IN, :FAILED for the one value NIL, or the type of the condition FUNCTION signals."
  (handler-case (multiple-value-list (funcall function))
    (:no-error (values)
      (cond ((equal '(nil) values) :failed)
            ((and (= 2 (length values)) (typep (first values) 'session)) :signed-in)
            (t :neither)))
    (error (condition) (type-of condition))))

(defun sign-in-interposed (between function)
  "SESSIONS-INTERPOSED: BETWEEN runs after the hash and before the transaction."
  (sessions-interposed between function))

(defun sign-in-aborting (name function &key (after 0))
  "Call FUNCTION while the function NAME, once it was called AFTER times, signals OPERATION-ABORTED."
  (let ((calls 0))
    (sb-int:encapsulate name 'sign-in-aborting
                        (lambda (next &rest arguments)
                          (if (> (incf calls) after)
                              (error 'operation-aborted)
                              (apply next arguments))))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate name 'sign-in-aborting))))

(defun sign-in-uncommitted (function)
  "Call FUNCTION while a write transaction fails once its body is done, as at a commit."
  (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'sign-in-commit
                      (lambda (next connection body)
                        (funcall next connection
                                 (lambda (&rest arguments)
                                   (apply body arguments)
                                   (error 'operation-aborted)))))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'sign-in-commit)))

;;; The settlement table

(defun world-rooms-after (world login-name function)
  "What FUNCTION answers, with the rooms it leaves for LOGIN-NAME, for the client, and for LOGIN-NAME
at another address, each of which had one failure, and the client one more under another name. The
limits are 10 and 100, so that they were 9, 98 and 9."
  (let ((budget (koseki-attempt-budget (world-service world))))
    (attempts-fail! budget 1 +sign-in-address+ login-name)
    (attempts-fail! budget 1 +sign-in-address+ "someone")
    (attempts-fail! budget 1 "198.51.100.1" login-name)
    (let ((outcome (funcall function)))
      (list outcome (attempts-room! budget +sign-in-address+ login-name)
            (attempts-room! budget +sign-in-address+)
            (attempts-room! budget "198.51.100.1" login-name)))))

(defparameter *sign-in-rows*
  (flet ((attempt (login-name &optional (password *store-password*))
           (lambda (world)
             (sign-in-outcome (lambda () (world-attempt! world login-name password)))))
         (between (statement)
           (lambda (world)
             (sign-in-outcome
              (lambda ()
                (sign-in-interposed (lambda () (execute! (world-connection world) statement))
                                    (lambda () (world-attempt! world "hana" *store-password*)))))))
         (around (wrapper)
           (lambda (world)
             (sign-in-outcome
              (lambda ()
                (funcall wrapper
                         (lambda () (world-attempt! world "hana" *store-password*))))))))
    (list
     ;; the row, the name, the account's options or :NONE, the attempt, what it answers, its
     ;; hashing, and whether its units are :CLEARED, :KEPT or :REFUNDED
     (list "it succeeds" "hana" '() (attempt "hana") :signed-in '(:verify) :cleared)
     (list "a wrong password" "hana" '() (attempt "hana" "another password~~~") :failed
           '(:verify) :kept)
     (list "an unknown name" "nobody" '() (attempt "nobody") :failed '(:verify) :kept)
     (list "an account without a password" "hana" '(:phc nil) (attempt "hana") :failed
           '(:verify) :kept)
     (list "a disabled account" "hana" '(:state "disabled") (attempt "hana") :failed
           '(:verify) :kept)
     (list "a disabled account, a wrong password" "hana" '(:state "disabled")
           (attempt "hana" "another password~~~") :failed '(:verify) :kept)
     (list "an account being deleted" "hana" '(:state "deletion-pending") (attempt "hana") :failed
           '(:verify) :kept)
     (list "a password too long to be normalized" "hana" '()
           (attempt "hana" (make-string 2000 :initial-element #\x)) :failed '(:verify) :kept)
     (list "disabled after the verification" "hana" '()
           (between "UPDATE accounts SET state = 'disabled'") :failed '(:verify) :kept)
     (list "its deletion admitted after the verification" "hana" '()
           (between "UPDATE accounts SET state = 'deletion-pending'") :failed '(:verify) :kept)
     (list "its password replaced after the verification" "hana" '()
           (between "UPDATE password_credentials SET version = version + 1") :failed '(:verify)
           :kept)
     (list "its password gone after the verification" "hana" '()
           (between "DELETE FROM password_credentials") :failed '(:verify) :kept)
     (list "no read" "hana" '()
           (around (lambda (next) (sign-in-aborting 'find-sign-in-candidate next)))
           'operation-aborted '() :refunded)
     (list "no slot" "hana" '()
           (lambda (world)
             (with-hash-slot (slot (koseki-password-hasher (world-service world)))
               (true slot)
               (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*)))))
           'hash-capacity-unavailable '() :refunded)
     (list "no slot, an unknown name" "nobody" '()
           (lambda (world)
             (with-hash-slot (slot (koseki-password-hasher (world-service world)))
               (true slot)
               (sign-in-outcome (lambda () (world-attempt! world "nobody" *store-password*)))))
           'hash-capacity-unavailable '() :refunded)
     (list "no transaction after a match" "hana" '()
           (around (lambda (next)
                     (sign-in-aborting 'konbini.lib.sqlite:call-with-write-transaction next)))
           'operation-aborted '(:verify) :refunded)
     (list "no commit after a match" "hana" '() (around #'sign-in-uncommitted)
           'operation-aborted '(:verify) :refunded)
     ;; "no later error ... refunds a failed guess"
     (list "an error after a wrong password" "hana" '()
           (lambda (world)
             (sign-in-outcome
              (lambda ()
                (sign-in-aborting 'log-service-event!
                                  (lambda ()
                                    (world-attempt! world "hana" "another password~~~"))))))
           'operation-aborted '(:verify) :kept))))

(define-test each-row-of-the-settlement-table-keeps-or-refunds-its-units
  ;; ADR 0014 AC 21, AC 33, AC 37; "Counting at admission". WATCHED: each outcome exchanged with
  ;; its neighbour, one at a time; the dummy skipped; the dummy verified outside a slot; the
  ;; success settled before the commit
  (dolist (row *sign-in-rows*)
    (destructuring-bind (what login-name account run outcome calls units) row
      (with-sign-in-world (world :slice '(:settings (("auth.max-concurrent-hashes" . 1)
                                                     ("auth.hash-wait-ms" . 100))))
        (apply #'world-account! world account)
        (is equal
            (cons outcome (ecase units
                            (:cleared '(10 98 9))
                            (:kept '(8 97 9))
                            (:refunded '(9 98 9))))
            (world-rooms-after world login-name (lambda () (funcall run world)))
            "~A" what)
        (is equal calls (world-calls world) "~A" what)
        ;; an event for each failed attempt and for nothing else, with no reason; an audit event and
        ;; a session for the one that succeeds and for nothing else
        (is equal (if (eq :failed outcome) (list +sign-in-failed-event+) '())
            (world-events world) "~A" what)
        (is equal (if (eq :signed-in outcome) '((1 1)) '((0 0)))
            (query-rows (world-connection world)
                        "SELECT (SELECT count(*) FROM sessions), (SELECT count(*) FROM audit_events)")
            "~A" what)))))

(define-test a-password-the-policy-refuses-now-is-a-failure-like-any-other
  ;; PWD-02, guard 2: judged after the verification, that matched. WATCHED: the policy not asked
  (dolist (password (list *blocklist-line* "short"))
    (with-sign-in-world (world)
      (world-account! world)
      (let ((phc (first (first (query-rows (world-connection world)
                                           "SELECT phc FROM password_credentials")))))
        (setf (gethash phc (fake-argon2-hashes (world-fake world))) (utf-8 password)))
      (is equal '(:failed 8 97 9)
          (world-rooms-after world "hana"
                             (lambda ()
                               (sign-in-outcome (lambda ()
                                                  (world-attempt! world "hana" password))))))
      (is equal '(:verify) (world-calls world))
      (is equal (list +sign-in-failed-event+) (world-events world)))))

;;; What a success writes

(defun world-credential-row (world)
  "(PHC VERSION) of the one password."
  (first (query-rows (world-connection world) "SELECT phc, version FROM password_credentials")))

(define-test a-sign-in-stores-one-session-and-its-event-and-returns-the-credential
  ;; SES-01; ADR 0012 AC 5
  (with-sign-in-world (world)
    (world-account! world :permissions '("admin"))
    (let ((before (world-credential-row world)))
      (multiple-value-bind (session credential) (world-attempt! world "hana" *store-password*)
        (is equal (credential-id credential) (session-id session))
        (is equal (list +store-subject+ '(:admin) "s2" +store-now+ +store-now+)
            (list (session-subject session) (session-permissions session)
                  (session-generation session) (session-issued-at session)
                  (session-last-used-at session)))
        ;; the subject is the actor, the session the resource
        (is equal (list (list "session_issued" "succeeded" +store-subject+ (session-id session)
                              +store-subject+ +store-request-id+ +store-now+))
            (store-audit-rows (world-connection world)))
        (is eq :pass (sessions-ask (world-connection world)
                                   (koseki-verifier-keys (world-service world)) credential 0))
        ;; the event has an identifier of its own
        (is = 3 (length (remove-duplicates
                         (list* (session-id session) +store-subject+
                                (first (query-rows (world-connection world)
                                                   "SELECT id FROM audit_events")))
                         :test #'equal)))
        ;; a current hash stays as it is
        (is equal before (world-credential-row world))
        (is equal '() (world-events world))
        ;; and another sign-in is another session
        (false (equal (session-id session)
                      (session-id (world-attempt! world "hana" *store-password*))))))))

(define-test an-obsolete-hash-is-replaced-once-by-the-sign-in-that-verified-it
  ;; ADR 0004 AC 6; PWD-03. WATCHED: a rehash of a current hash; two of one sign-in; the event
  ;; without its actor
  (with-sign-in-world (world :slice '(:settings (("auth.max-concurrent-hashes" . 1)
                                                 ("auth.hash-wait-ms" . 100))))
    (world-account! world :obsolete? t)
    (is eq :obsolete (phc-standing (first (world-credential-row world))))
    ;; who does not know the password changes nothing
    (is eq nil (world-attempt! world "hana" "another password~~~"))
    (is equal '(:verify) (world-calls world))
    (is equal (list *sign-in-obsolete-phc* 1) (world-credential-row world))
    (let ((session (world-attempt! world "hana" *store-password*)))
      (is equal '(:verify :verify :hash) (world-calls world))
      (destructuring-bind (phc version) (world-credential-row world)
        (is eq :current (phc-standing phc))
        (is = 2 version))
      (is equal (list (list "password_rehashed" "succeeded" +store-subject+ nil +store-subject+
                            +store-request-id+ +store-now+)
                      (list "session_issued" "succeeded" +store-subject+ (session-id session)
                            +store-subject+ +store-request-id+ +store-now+))
          (store-audit-rows (world-connection world))))
    (let ((stored (world-credential-row world)))
      (is eq :signed-in (sign-in-outcome (lambda ()
                                           (world-attempt! world "hana" *store-password*))))
      (is equal '(:verify :verify :hash :verify) (world-calls world))
      (is equal stored (world-credential-row world)))))

(define-test an-obsolete-hash-of-an-account-that-cannot-sign-in-stays
  ;; WATCHED: either state let through to the second look, which refuses it after a hash for nothing
  (dolist (state '("disabled" "deletion-pending"))
    (with-sign-in-world (world)
      (world-account! world :obsolete? t :state state)
      (is eq nil (world-attempt! world "hana" *store-password*))
      (is equal '(:verify) (world-calls world) "~A" state)
      (is equal (list *sign-in-obsolete-phc* 1) (world-credential-row world)))))

(define-test the-replacement-the-session-and-their-events-commit-together-or-not-at-all
  ;; ADR 0012 AC 5; SES-01. WATCHED: the replacement written in a transaction of its own
  (dolist (failing (list (lambda (next) (sign-in-aborting 'append-audit-event! next))
                         ;; the first event is written, the second is not
                         (lambda (next) (sign-in-aborting 'append-audit-event! next :after 1))
                         #'sign-in-uncommitted))
    (with-sign-in-world (world)
      (world-account! world :obsolete? t)
      (let ((before (account-store-rows (world-connection world))))
        (is eq 'operation-aborted
            (sign-in-outcome (lambda ()
                               (funcall failing
                                        (lambda ()
                                          (world-attempt! world "hana" *store-password*))))))
        (is equal before (account-store-rows (world-connection world)))
        (is equal '() (world-events world))))))

(define-test of-two-sign-ins-at-once-one-replaces-the-hash-and-the-other-fails-quietly
  ;; the model, PWD-05: a "stale candidate" is a failed verification, and no condition. WATCHED: the
  ;; second look left out
  (with-sign-in-world (world)
    (world-account! world :obsolete? t)
    (is eq :failed
        (sign-in-outcome
         (lambda ()
           (sign-in-interposed
            (lambda ()
              (is eq :signed-in
                  (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*)))))
            (lambda () (world-attempt! world "hana" *store-password*))))))
    (is = 2 (second (world-credential-row world)))
    (is equal '("password_rehashed" "session_issued")
        (mapcar #'first (store-audit-rows (world-connection world))))
    (is equal (list +sign-in-failed-event+) (world-events world))
    ;; and the password is good for the next
    (is eq :signed-in (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*))))))

(define-test a-stored-hash-nobody-can-verify-is-an-error-and-no-guess
  (with-sign-in-world (world)
    (world-account! world :phc "canary~~~phc")
    (sign-in-silent-condition 'password-hash-unacceptable
                                     (lambda () (world-attempt! world "hana" *store-password*)))
    (is equal '() (world-events world))
    (is = 10 (attempts-room! (koseki-attempt-budget (world-service world)) +sign-in-address+
                             "hana"))))

(defun sign-in-silent-condition (type function)
  "FUNCTION signals a condition of TYPE that shows no canary."
  (let ((condition (handler-case (progn (funcall function) nil)
                     (error (condition) condition))))
    (is eq type (type-of condition))
    (when condition
      (false (search "canary" (princ-to-string condition)))
      (false (search "canary" (prin1-to-string condition))))))

;;; The connection and the slot

(define-test no-connection-is-held-while-a-sign-in-hashes
  ;; the state model, "Password verification and hashing": "No connection-pool lease ... spans
  ;; Argon2id work". WATCHED: the lease kept over the verification
  (let ((pool nil)
        (reads '()))
    (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50)
                               :before (lambda (call)
                                         (when pool
                                           (push (cons call
                                                       (with-pooled-connection (connection pool)
                                                         (query-value connection "SELECT 1")))
                                                 reads))))
      (world-account! world :obsolete? t)
      (setf pool (koseki-pool (world-service world)))
      (is eq :signed-in (sign-in-outcome (lambda ()
                                           (world-attempt! world "hana" *store-password*))))
      (is equal '((:hash . 1) (:verify . 1)) reads))))

(define-test no-connection-is-held-while-a-sign-in-waits-for-a-slot
  (with-sign-in-world (world :slice '(:pool-size 1 :checkout-timeout-ms 50
                                      :settings (("auth.max-concurrent-hashes" . 1)
                                                 ("auth.hash-wait-ms" . 10000))))
    (world-account! world)
    (let ((waiting (sb-thread:make-semaphore))
          (service (world-service world)))
      (is equal '(:signed-in)
          (fake-argon2-finish
           (with-hash-slot (slot (koseki-password-hasher service))
             (true slot)
             (sb-int:encapsulate 'call-with-hash-slot 'sign-in-waiting
                                 (lambda (next &rest arguments)
                                   (sb-thread:signal-semaphore waiting)
                                   (apply next arguments)))
             (unwind-protect
                  (prog1 (fake-argon2-spawn
                          (lambda ()
                            (sign-in-outcome
                             (lambda () (world-attempt! world "hana" *store-password*)))))
                    (true (fake-argon2-reached? waiting))
                    ;; the only connection is there for another request
                    (is = 1 (with-pooled-connection (connection (koseki-pool service))
                              (query-value connection "SELECT 1")))
                    (is equal '() (world-calls world)))
               (sb-int:unencapsulate 'call-with-hash-slot 'sign-in-waiting))))))))

;;; The secrets

(defun sign-in-made (name function)
  "What the function NAME answered while FUNCTION ran, the latest first, and what FUNCTION did."
  (let ((made '()))
    (sb-int:encapsulate name 'sign-in-made
                        (lambda (next &rest arguments)
                          (let ((value (apply next arguments)))
                            (push value made)
                            value)))
    (unwind-protect (let ((outcome (funcall function))) (values made outcome))
      (sb-int:unencapsulate name 'sign-in-made))))

(define-test the-password-is-wiped-however-a-sign-in-ends-and-the-credential-unless-returned
  ;; WATCHED: either wiped on a return alone
  (dolist (row (append *sign-in-rows*
                       (list (list "a ticket that is none" "hana" '()
                                   (lambda (world)
                                     (sign-in-outcome
                                      (lambda ()
                                        (sign-in! (world-service world) (redaction-opaque nil)
                                                  "hana" (make-password *store-password*)
                                                  +store-request-id+))))
                                   'type-error '() nil))))
    (destructuring-bind (what login-name account run outcome &rest more) row
      (declare (ignore login-name more))
      (with-sign-in-world (world :slice '(:settings (("auth.max-concurrent-hashes" . 1)
                                                     ("auth.hash-wait-ms" . 100))))
        (apply #'world-account! world account)
        (let ((credentials '())
              (passwords '()))
          (setf passwords
                (sign-in-made 'make-password
                              (lambda ()
                                (setf credentials
                                      (sign-in-made 'make-credential
                                                    (lambda ()
                                                      (is eq outcome (funcall run world)
                                                          "~A" what)))))))
          (is = 1 (length passwords) "~A" what)
          (dolist (password passwords)
            (true (redaction-wiped? (lambda () (password-problem password (make-blocklist ""))))
                  "~A" what))
          (when (eq :signed-in outcome)
            (is = 1 (length credentials) "~A" what))
          (dolist (credential credentials)
            (is eq (not (eq :signed-in outcome))
                (redaction-wiped? (lambda () (credential-text credential))) "~A" what)))))))

(define-test the-credential-of-a-commit-that-fails-was-made-and-is-wiped
  ;; SES-01: "rollback ... exposes no raw value"
  (with-sign-in-world (world)
    (world-account! world)
    (let ((made (sign-in-made 'make-credential
                              (lambda ()
                                (sign-in-outcome
                                 (lambda ()
                                   (sign-in-uncommitted
                                    (lambda ()
                                      (world-attempt! world "hana" *store-password*)))))))))
      (is = 1 (length made))
      (true (redaction-wiped? (lambda () (credential-text (first made))))))))

(define-test the-octets-of-a-new-secret-are-zeros-once-the-credential-has-them
  (with-sign-in-world (world)
    (world-account! world)
    (let ((given '()))
      (sb-int:encapsulate 'make-credential 'sign-in-secret
                          (lambda (next kind id secret)
                            (is = 32 (length secret))
                            (true (notevery #'zerop secret))
                            (push secret given)
                            (funcall next kind id secret)))
      (unwind-protect (world-attempt! world "hana" *store-password*)
        (sb-int:unencapsulate 'make-credential 'sign-in-secret))
      (is = 1 (length given))
      (true (every #'zerop (first given))))))

(define-test nothing-a-sign-in-leaves-behind-holds-a-secret
  ;; WATCHED: the password in the event of a failure
  (with-sign-in-world (world)
    (world-account! world :obsolete? t)
    (let* ((credential (nth-value 1 (world-attempt! world "hana" *store-password*)))
           (issued (list (make-canary "issued-text" (credential-text credential))
                         (make-canary "issued-csrf" (csrf-token credential))))
           (search (make-canary-search (append issued (koseki-canaries))))
           (unshown (make-canary-search
                     (list* (make-canary "login-name" "hana")
                            (mapcar (lambda (phc) (make-canary "phc" phc))
                                    (alexandria:hash-table-keys
                                     (fake-argon2-hashes (world-fake world))))))))
      (world-attempt! world "hana" "canary~~~password~~~ but another")
      (world-attempt! world "nobody" *store-password*)
      (dolist (failing (list (lambda (next) (sign-in-aborting 'append-audit-event! next))
                             #'sign-in-uncommitted
                             (lambda (next)
                               (execute! (world-connection world) "CREATE TRIGGER no_row BEFORE INSERT ON sessions BEGIN SELECT RAISE(ABORT, 'no'); END")
                               (funcall next))))
        (let ((condition (handler-case
                             (funcall failing
                                      (lambda () (world-attempt! world "hana" *store-password*)))
                           (error (condition) condition))))
          (true (typep condition 'error))
          (is equal '() (search-condition search condition))
          (is equal '() (search-condition unshown condition))))
      (is = 2 (length (world-events world)))
      (is equal '() (search-log search (world-recorder world)))
      (is equal '() (search-log unshown (world-recorder world)))
      (execute! (world-connection world) "DROP TRIGGER no_row")
      (close-connection! (world-connection world))
      ;; the pool of the service keeps the log
      (true (store-log-held? (world-path world)))
      (is equal '() (search-database search (world-path world))))))

(define-test sign-in-shows-no-argument-in-the-wrong-place
  (with-sign-in-world (world)
    (let* ((service (world-service world))
           (budget (koseki-attempt-budget service)))
      (flet ((attempt! (&key (service service) (login-name "hana") request-id
                          (password (make-password *store-password*))
                          (ticket (reserve-attempt! budget +sign-in-address+ :login-name "hana")))
               (sign-in! service ticket login-name password (or request-id +store-request-id+))))
        (redaction-each (attempt! :service m) (attempt! :ticket m) (attempt! :login-name w)
                        (attempt! :password m) (attempt! :request-id m))
        ;; the unit of the call without a service is held, since no budget was named
        (is = 9 (attempts-room! budget +sign-in-address+ "hana"))
        (is equal '() (world-calls world))))))
