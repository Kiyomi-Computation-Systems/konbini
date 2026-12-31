(in-package #:konbini.service.koseki.tests)

;;;; Disabling and enabling an account (KAC-04 to KAC-06). The helpers are prefixed STATE-.

(define-test a-disabled-account-has-nothing-left-that-was-good
  ;; KAC-05, KAC-06; FL-KOS-LIFE-01. FAILS on the stub: KOSEKI-NOT-BUILT. WATCHED: each of the
  ;; three revocations left out in turn; a revocation cleared by the enabling
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection :phc "a hash")
        (store-session! connection keys (store-credential))
        (store-api-token! connection keys (store-token-credential :api-token))
        (store-setup-token! connection keys (store-token-credential :setup-token))
        (flet ((put! (target now event)
                 (multiple-value-bind (outcome account)
                     (with-write-transaction (connection)
                       (set-account-state! connection
                                           :subject +store-subject+ :target target
                                           :current? (constantly t) :actor +store-other-subject+
                                           :event-id (invariant-uuid event)
                                           :request-id +store-request-id+ :now now))
                   (list outcome (konbini.service.koseki:account-state account)
                         (konbini.service.koseki:account-revision account)
                         (konbini.service.koseki:account-updated-at account))))
               (ended ()
                 (mapcar (lambda (table)
                           (query-value connection (format nil "SELECT revoked_at_ms FROM ~A" table)))
                         '("sessions" "api_tokens" "password_setup_tokens"))))
          (is equal '(:disabled :disabled 2 7) (put! :disabled 7 1))
          (is equal '(7 7 7) (ended))
          (is equal '(:unchanged :disabled 2 7) (put! :disabled 8 2))
          (is equal '(:enabled :active 3 9) (put! :active 9 3))
          (is equal '(7 7 7) (ended)))
        (is equal "a hash" (query-value connection "SELECT phc FROM password_credentials"))
        (is equal (list (list "account_disabled" "succeeded" +store-subject+ nil
                              +store-other-subject+ +store-request-id+ 7)
                        (list "account_enabled" "succeeded" +store-subject+ nil
                              +store-other-subject+ +store-request-id+ 9))
            (store-audit-rows connection))))))

;;; The judge

(define-test a-change-of-the-state-is-judged-by-the-first-reason-that-holds
  ;; The docstring of JUDGE-STATE-CHANGE, over every combination of its facts. WATCHED: the guard
  ;; asked before :UNCHANGED; the entity tag judged after the state; a deletion-pending account
  ;; enabled
  (flet ((judged (state current? target last?)
           (judge-state-change :account (and state (store-make-account :state state))
                               :current? current? :target target :last-administrator? last?)))
    (dolist (target '(:active :disabled))
      (dolist (last? '(nil t))
        (dolist (current? '(nil t))
          (is eq :not-found (judged nil current? target last?)))
        (dolist (state '(:active :disabled :deletion-pending))
          (is eq :stale (judged state nil target last?) "~S ~S" state target))
        (is eq :state-conflict (judged :deletion-pending t target last?))
        (is eq :unchanged (judged target t target last?) "~S" target))
      (is eq :enabled (judged :disabled t :active nil))
      (is eq :enabled (judged :disabled t :active t)))
    (is eq :disabled (judged :active t :disabled nil))
    (is eq :last-admin (judged :active t :disabled t))
    ;; a generalized boolean
    (is eq :last-admin (judged :active 7 :disabled 7))))

(define-test the-judge-of-a-state-takes-every-argument-and-shows-none
  ;; WATCHED: CHECK-TYPE on the account and the target
  (let ((given (list :account nil :current? t :target :active :last-administrator? nil)))
    (dolist (name '(:account :current? :target :last-administrator?))
      (fail (apply #'judge-state-change (alexandria:remove-from-plist given name)) 'error
            "~S left out" name)))
  (flet ((judged (account target)
           (judge-state-change :account account :current? t :target target
                               :last-administrator? nil)))
    (redaction-each (judged m :active) (judged nil m) (judged nil :deletion-pending)
      (judged nil nil))))

;;; The transition

(defun state-put! (connection target &rest options)
  "SET-ACCOUNT-STATE! of Hana to TARGET by +STORE-OTHER-SUBJECT+ in a transaction of its own, with
OPTIONS to its arguments."
  (with-write-transaction (connection)
    (apply #'set-account-state! connection :target target
           (append options
                   (list :subject +store-subject+ :current? (constantly t)
                         :actor +store-other-subject+ :event-id +store-event-id+
                         :request-id +store-request-id+ :now +store-now+)))))

(defun state-rows (connection)
  "Every row of the tables that a change of the state may write or must leave."
  (append (account-store-rows connection)
          (mapcar (lambda (table)
                    (query-rows connection (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
                  '("api_tokens" "api_token_permissions" "password_setup_tokens"))))

(defun state-credentials! (connection keys subject first)
  "For SUBJECT, with identifiers from the number FIRST on: a session, an API token and a setup token
that are good; those three expired; the three revoked at 5; and a setup token consumed at 5."
  (let ((number first)
        (old (- +store-now+ 90000000000)))
    (flet ((next (kind)
             (make-credential kind (invariant-uuid (1- (incf number)))
                              (utf-8 (format nil "~32,'0D" number)))))
      (store-session! connection keys (next :session) :subject subject)
      (store-session! connection keys (next :session) :subject subject :issued-at old)
      (store-session! connection keys (next :session) :subject subject :revoked-at 5)
      (store-api-token! connection keys (next :api-token) :subject subject :permissions '("admin"))
      (store-api-token! connection keys (next :api-token) :subject subject :issued-at old
                                                          :expires-at (1+ old))
      (store-api-token! connection keys (next :api-token) :subject subject :revoked-at 5)
      (store-setup-token! connection keys (next :setup-token) :subject subject)
      (store-setup-token! connection keys (next :setup-token) :subject subject :issued-at old)
      (store-setup-token! connection keys (next :setup-token) :subject subject :revoked-at 5)
      (store-setup-token! connection keys (next :setup-token) :subject subject :consumed-at 5))))

(defun state-ends (connection subject)
  "The revocation times of SUBJECT's sessions, API tokens and setup tokens, by identifier, and the
times at which its setup tokens were consumed."
  (mapcar (lambda (column table)
            (mapcar #'first
                    (query-rows connection
                                (format nil "SELECT ~A FROM ~A WHERE subject = ? ORDER BY id"
                                        column table)
                                subject)))
          '("revoked_at_ms" "revoked_at_ms" "revoked_at_ms" "consumed_at_ms")
          '("sessions" "api_tokens" "password_setup_tokens" "password_setup_tokens")))

(define-test a-disablement-ends-what-has-not-ended-of-one-account-and-keeps-the-rest
  ;; KAC-05: "apply SES-05, TOK-05, and PST-04"; "retain password hash and login claim". WATCHED: a
  ;; time that stood overwritten; the permissions deleted; each revocation left out
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection :permissions '("admin") :phc (history-phc 1))
        (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                   :permissions '("admin") :phc (history-phc 2))
        (state-credentials! connection keys +store-subject+ 100)
        (state-credentials! connection keys +store-other-subject+ 200))
      (let ((others (state-ends connection +store-other-subject+))
            (kept (list (second (account-store-rows connection))
                        (third (account-store-rows connection))))
            (now +store-now+))
        (is equal '((nil nil 5) (nil nil 5) (nil nil 5 nil) (nil nil nil 5)) others)
        (multiple-value-bind (outcome account) (state-put! connection :disabled)
          (is eq :disabled outcome)
          (is equal (list +store-subject+ "hana" "hana" '(:admin) :disabled 2 1 now)
              (store-account-slots account)))
        (is equal (list (list now now 5) (list now now 5) (list now now 5 nil) '(nil nil nil 5))
            (state-ends connection +store-subject+))
        (is equal others (state-ends connection +store-other-subject+))
        (is equal kept (list (second (account-store-rows connection))
                             (third (account-store-rows connection))))
        ;; the login name is claimed still
        (is eq :login-name-conflict
            (with-write-transaction (connection)
              (provision-account! connection :subject (invariant-uuid 1) :login-name "hana"
                                             :display-name "Hana" :permissions '() :phc nil
                                             :event-id (invariant-uuid 2) :now now)))))))

(define-test an-enabling-writes-the-account-and-one-event-and-nothing-else
  ;; KAC-06: "do not un-revoke a session, API token, or setup token, restore permission
  ;; membership". WATCHED: the revocation times of the sessions, or of the setup tokens, cleared
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1))
      (state-credentials! connection (store-keys) +store-subject+ 100)
      (state-put! connection :disabled)
      (let ((before (state-rows connection)))
        (multiple-value-bind (outcome account)
            (state-put! connection :active :event-id (invariant-uuid 1) :now (1+ +store-now+))
          (is eq :enabled outcome)
          (is equal (list +store-subject+ "hana" "hana" '() :active 3 1 (1+ +store-now+))
              (store-account-slots account)))
        (let ((after (state-rows connection)))
          (is equalp (append (subseq before 1 4) (subseq before 5))
              (append (subseq after 1 4) (subseq after 5)))
          (is equal '("account_disabled" "account_enabled")
              (mapcar #'first (store-audit-rows connection))))))))

(define-test a-request-that-changes-no-state-writes-nothing
  ;; KAC-04, and every refusal. WATCHED: an event for the state that the account has; no guard
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :permissions '("admin") :phc (history-phc 1))
      (replacement-accounts! connection '((1 "a" "active") (2 "b" "disabled")
                                          (3 "c" "deletion-pending")))
      (state-credentials! connection (store-keys) (invariant-uuid 2) 100)
      (state-credentials! connection (store-keys) (invariant-uuid 3) 200)
      (let ((before (state-rows connection)))
        (flet ((check! (outcome subject target &rest options)
                 (multiple-value-bind (answered account)
                     (apply #'state-put! connection target :subject subject options)
                   (is eq outcome answered "~A ~S" subject target)
                   (is equal (store-account-slots (find-account connection subject))
                       (store-account-slots account))
                   (is equalp before (state-rows connection) "~A ~S" subject target))))
          (check! :unchanged (invariant-uuid 1) :active)
          (check! :unchanged (invariant-uuid 2) :disabled)
          (check! :last-admin +store-subject+ :disabled)
          (check! :unchanged +store-subject+ :active)
          (dolist (target '(:active :disabled))
            (check! :not-found (invariant-uuid 9) target)
            (check! :state-conflict (invariant-uuid 3) target)
            (dolist (number '(1 2 3))
              (check! :stale (invariant-uuid number) target :current? (constantly nil)))
            (check! :stale +store-subject+ target :current? (constantly nil))))))))

;;; The guard

(define-test the-last-administrator-who-can-sign-in-is-not-disabled-and-another-is
  ;; ADR 0014 AC 17; ADR 0012 AC 14: the guard of REPLACE-ACCOUNT!. WATCHED: no guard; every
  ;; account changed
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :permissions '("admin") :phc (history-phc 1))
      ;; Ren has no password: not counted, and disabled without the guard
      (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                 :permissions '("admin"))
      (is eq :last-admin (state-put! connection :disabled))
      (is eq :disabled (state-put! connection :disabled :subject +store-other-subject+
                                                        :actor +store-subject+))
      ;; nor is Ren counted with a password while disabled
      (execute! connection "INSERT INTO password_credentials VALUES (?, ?, 1)"
                +store-other-subject+ (history-phc 2))
      (is eq :last-admin (state-put! connection :disabled))
      (is eq :enabled (state-put! connection :active :subject +store-other-subject+
                                                     :event-id (invariant-uuid 1)))
      (is eq :disabled (state-put! connection :disabled :event-id (invariant-uuid 2)))
      (is eq :last-admin (state-put! connection :disabled :subject +store-other-subject+
                                                          :event-id (invariant-uuid 3)))
      ;; the one that is enabled is counted again
      (is eq :enabled (state-put! connection :active :event-id (invariant-uuid 4)))
      (is eq :disabled (state-put! connection :disabled :subject +store-other-subject+
                                                        :event-id (invariant-uuid 5))))))

(define-test the-entity-tag-is-asked-once-of-the-account-of-the-transaction
  ;; WATCHED: CURRENT? asked of an account that is not there
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let ((asked '())
            (before (store-account-slots (find-account connection +store-subject+))))
        (flet ((current? (account)
                 (push (list (store-account-slots account)
                             (konbini.lib.sqlite:connection-in-write-transaction? connection))
                       asked)
                 t))
          (is eq :not-found (state-put! connection :disabled :subject (invariant-uuid 9)
                                                             :current? #'current?))
          (is equal '() asked)
          (is eq :disabled (state-put! connection :disabled :current? #'current?))
          (is equal (list (list before t)) asked))))))

;;; Together or not at all, and what is refused

(define-test a-state-its-revocations-and-its-event-commit-together-or-not-at-all
  ;; ADR 0012 AC 1 and AC 5: a failpoint before every statement, and at the event. WATCHED: a
  ;; failing audit insert passed over
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1))
      (state-credentials! connection (store-keys) +store-subject+ 100)
      (flet ((check! (target statements)
               (flet ((put! () (state-put! connection target :event-id (invariant-uuid statements))))
                 (let ((before (state-rows connection)))
                   (is = statements
                       (let ((sent 0))
                         (sb-int:encapsulate 'execute! 'state-count
                                             (lambda (next &rest arguments)
                                               (incf sent)
                                               (apply next arguments)))
                         (unwind-protect
                              (fail (sign-in-uncommitted #'put!) 'operation-aborted)
                           (sb-int:unencapsulate 'execute! 'state-count))
                         sent))
                   (is equalp before (state-rows connection) "~S, at the commit" target)
                   (dotimes (count statements)
                     (fail (replacement-failing-after count #'put!) 'operation-aborted)
                     (is equalp before (state-rows connection) "~S, after ~D" target count))
                   (fail (account-store-call-at-failpoint #'put!) 'operation-aborted)
                   (is equalp before (state-rows connection)))
                 (put!))))
        ;; the account, the three revocations and the event; the account and the event
        (is eq :disabled (check! :disabled 5))
        (is eq :enabled (check! :active 2))))))

(define-test a-change-of-the-state-refuses-what-is-wrong-before-it-reads-and-shows-none-of-it
  ;; WATCHED: the event's identifier judged by APPEND-AUDIT-EVENT! alone; the write transaction
  ;; asked for by OTHER-COUNTED-ADMINISTRATORS alone
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let ((before (state-rows connection)))
        (flet ((attempt! (&rest options) (apply #'state-put! connection :active options)))
          (redaction-each
            (set-account-state! m :subject +store-subject+)
            (state-put! connection m)
            (state-put! connection :deletion-pending)
            (attempt! :subject m)
            (attempt! :current? m)
            (attempt! :actor m)
            (attempt! :actor nil)
            (attempt! :event-id m)
            (attempt! :request-id m)
            (attempt! :now m)))
        ;; outside a transaction, and in one that reads; also for an account that is not there, of
        ;; which nothing else asks for the transaction
        (dolist (subject (list +store-subject+ (invariant-uuid 99)))
          (flet ((bare! ()
                   (set-account-state! connection :subject subject :target :active
                                                  :current? (constantly t)
                                                  :actor +store-other-subject+
                                                  :event-id +store-event-id+ :request-id nil
                                                  :now 1)))
            (true (replacement-silent-type-error? #'bare!) "~A" subject)
            (true (replacement-silent-type-error?
                   (lambda () (with-read-transaction (connection) (bare!))))
                  "~A" subject)))
        (is equalp before (state-rows connection))))))

;;; Against a sign-in

(define-test no-session-of-a-sign-in-outlives-a-disablement-in-either-order
  ;; ADR 0012 AC 1. WATCHED: REVOKE-SESSIONS! left out
  (flet ((live (world)
           (query-value (world-connection world)
                        "SELECT count(*) FROM sessions WHERE revoked_at_ms IS NULL"))
         (disable! (world)
           (is eq :disabled (state-put! (world-connection world) :disabled))))
    ;; the disablement between the verification and the session
    (with-sign-in-world (world)
      (world-account! world)
      (is eq :failed (sign-in-outcome
                      (lambda ()
                        (sign-in-interposed (lambda () (disable! world))
                                            (lambda ()
                                              (world-attempt! world "hana" *store-password*))))))
      (is = 0 (query-value (world-connection world) "SELECT count(*) FROM sessions")))
    ;; the session between the judgement of the request and the disablement
    (with-sign-in-world (world)
      (world-account! world)
      (sign-in-interposed (lambda ()
                            (is eq :signed-in
                                (sign-in-outcome
                                 (lambda () (world-attempt! world "hana" *store-password*)))))
                          (lambda () (disable! world)))
      (is = 1 (query-value (world-connection world) "SELECT count(*) FROM sessions"))
      (is = 0 (live world))
      ;; and the password is good again once the account is enabled
      (is eq :enabled (state-put! (world-connection world) :active :event-id (invariant-uuid 1)))
      (is = 0 (live world))
      (is eq :signed-in (sign-in-outcome
                         (lambda () (world-attempt! world "hana" *store-password*)))))))

;;; Secrets

(define-test no-secret-is-left-by-a-change-of-the-state
  ;; the canary search over every column, the log and what the account shows
  (with-sign-in-world (world)
    (let* ((connection (world-connection world))
           (keys (koseki-verifier-keys (world-service world)))
           (search (make-canary-search (koseki-canaries))))
      (world-account! world)
      (store-session! connection keys (store-credential))
      (store-api-token! connection keys (store-token-credential :api-token))
      (store-setup-token! connection keys (store-token-credential :setup-token))
      (dolist (step '((:disabled 1) (:active 2)))
        (multiple-value-bind (outcome account)
            (state-put! connection (first step) :event-id (invariant-uuid (second step)))
          (declare (ignore outcome))
          (is equal '() (search-answer search "account"
                                       (list 200 (list :etag (account-entity-tag account))
                                             (write-json (account-body account))))))
        (true (store-log-held? (world-path world)))
        (is equal '() (search-database search (world-path world))))
      (is equal '() (search-log search (world-recorder world))))))
