(in-package #:konbini.service.koseki.tests)

;;;; Reading and replacing accounts (KAC-02, KAC-03, KAC-04). The helpers are prefixed REPLACEMENT-;
;;;; ACCOUNT-STORE-ROWS is of account-store-tests.lisp.

(defun replacement-attempt! (connection subject changes &rest options)
  "REPLACE-ACCOUNT! by the account +STORE-OTHER-SUBJECT+ in a transaction of its own, with OPTIONS to
its arguments."
  (with-write-transaction (connection)
    (apply #'replace-account! connection
           :subject subject :changes changes
           (append options
                   (list :current? (constantly t) :actor +store-other-subject+
                         :event-id +store-event-id+ :request-id +store-request-id+
                         :now (1+ +store-now+))))))

(define-test removing-admin-from-the-only-administrator-with-a-password-is-last-admin
  ;; The starting test of WP26; ADR 0014 AC 17. Ben is an active administrator without a password.
  ;; WATCH IT FAIL: (a) the count includes administrators without a password. The builder writes and
  ;; watches also (b), IF-MATCH? asked before the transaction, over HTTP
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :login-name "ada" :permissions '("admin") :phc (history-phc 1))
      (store-account! connection :subject +store-other-subject+ :login-name "ben"
                                 :permissions '("admin"))
      (let ((before (account-store-rows connection)))
        (is eq :last-admin (replacement-attempt! connection +store-subject+ '(:permissions ())))
        (is equal before (account-store-rows connection)))
      (is eq :updated (replacement-attempt! connection +store-other-subject+ '(:permissions ())))
      (is equal (list (list +store-subject+ "admin"))
          (query-rows connection "SELECT subject, permission FROM account_permissions")))))

;;; Reading (KAC-02)

(defun replacement-accounts! (connection rows)
  "An account for each of ROWS, (NUMBER LOGIN-NAME STATE . PERMISSIONS), its subject the
INVARIANT-UUID of NUMBER."
  (dolist (row rows)
    (destructuring-bind (number login-name state &rest permissions) row
      (store-account! connection :subject (invariant-uuid number) :login-name login-name
                                 :state state :permissions permissions))))

(defun replacement-silent-type-error? (function)
  "True when FUNCTION signals a TYPE-ERROR that holds nothing of what was wrong."
  (handler-case (progn (funcall function) nil)
    (type-error (condition) (eq :redacted (type-error-datum condition)))))

(define-test an-account-is-found-by-its-subject-in-any-state
  ;; WATCHED: only active accounts found; a column read into another's slot
  (with-database (path)
    (with-connection (connection path)
      (execute! connection "INSERT INTO accounts VALUES (?, 'hana', 'Hana S.', 'active', 7, 11, 13)"
                +store-subject+)
      (execute! connection "INSERT INTO account_permissions VALUES (?, 'admin')" +store-subject+)
      (store-account! connection :subject +store-other-subject+ :login-name "ren")
      (dolist (row '(("active" :active) ("disabled" :disabled)
                     ("deletion-pending" :deletion-pending)))
        (execute! connection "UPDATE accounts SET state = ?" (first row))
        (is equal (list +store-subject+ "hana" "Hana S." '(:admin) (second row) 7 11 13)
            (store-account-slots (find-account connection +store-subject+)))
        (is equal (list +store-other-subject+ "ren" "ren" '() (second row) 1 1 1)
            (store-account-slots (find-account connection +store-other-subject+))))
      (is eq nil (find-account connection (invariant-uuid 5)))
      (false (konbini.lib.sqlite:connection-in-transaction? connection)))))

(define-test an-account-prints-its-subject-and-no-name
  (let ((shown (list (prin1-to-string (store-make-account))
                     (with-output-to-string (out) (describe (store-make-account) out)))))
    (is equal (format nil "#<ACCOUNT ~A>" +store-subject+) (first shown))
    (dolist (text shown)
      (false (search "hana" text :test #'char-equal)))))

(define-test a-stored-word-outside-the-vocabulary-is-an-error-and-never-dropped
  ;; WATCHED: an unknown permission passed over; an unknown state read as NIL;
  ;; the limit outside, where it counts permissions
  (dolist (change '("INSERT INTO account_permissions SELECT subject, 'canary-word' FROM accounts"
                    "UPDATE accounts SET state = 'canary-word'"))
    (with-database (path)
      (with-connection (connection path)
        (store-account! connection :permissions '("admin"))
        (execute! connection "ALTER TABLE accounts DROP CONSTRAINT accounts_state_known")
        (execute! connection change)
        (true (replacement-silent-type-error?
               (lambda () (find-account connection +store-subject+)))
              "~A" change)
        ;; one account with two permissions: the limit counts accounts, so both rows are seen
        (true (replacement-silent-type-error? (lambda () (list-accounts connection :limit 1)))
              "~A" change)))))

(defun replacement-listed (connection &rest options)
  "The login names LIST-ACCOUNTS answers."
  (mapcar #'konbini.service.koseki:account-login-name
          (apply #'list-accounts connection (append options '(:limit 100)))))

(define-test accounts-are-listed-newest-first-in-every-state
  ;; the owner's answer 1A; ADR 0014, "Accounts in every state".
  ;; WATCHED: the order ascending, or by the time of creation; AFTER taken with its own row
  (with-database (path)
    (with-connection (connection path)
      (is equal '() (replacement-listed connection))
      (replacement-accounts! connection '((3 "c" "disabled" "admin") (1 "a" "active" "admin")
                                          (4 "d" "active") (2 "b" "deletion-pending")))
      ;; the oldest identifier was created last
      (execute! connection "UPDATE accounts SET created_at_ms = 99 WHERE login_name = 'a'")
      (is equal '("d" "c" "b" "a") (replacement-listed connection))
      (is equal '(() (:admin) () (:admin))
          (mapcar #'konbini.service.koseki:account-permissions
                  (list-accounts connection :limit 100)))
      ;; each is the account that FIND-ACCOUNT reads
      (dolist (account (list-accounts connection :limit 100))
        (is equal (store-account-slots
                   (find-account connection (konbini.service.koseki:account-subject account)))
            (store-account-slots account)))
      (is equal '("b" "a") (replacement-listed connection :after (invariant-uuid 3)))
      (is equal '() (replacement-listed connection :after (invariant-uuid 1)))
      ;; a position whose row is gone, or never was, is a position still
      (execute! connection "DELETE FROM account_permissions")
      (execute! connection "DELETE FROM accounts WHERE login_name = 'c'")
      (is equal '("b" "a") (replacement-listed connection :after (invariant-uuid 3)))
      (is equal '("d" "b" "a") (replacement-listed connection :after (invariant-uuid 9))))))

(define-test the-order-of-a-list-is-asked-of-sqlite-and-not-left-to-its-plan
  ;; The join keeps the order of the inner select by SQLite's present plan, so no rows show the
  ;; outer ORDER BY left out, and the library refuses the pragma that turns unasked orders round.
  ;; So the statement's text is held. WATCH IT FAIL: the outer ORDER BY of the list left out
  (with-database (path)
    (with-connection (connection path)
      (dolist (options (list '() (list :state :active :after (invariant-uuid 9))))
        (let ((statements (plan-statements
                           (lambda () (apply #'list-accounts connection :limit 2 options)))))
          (true (alexandria:ends-with-subseq "ORDER BY a.subject DESC" (first statements))
                "~S" statements))))))

(define-test the-limit-counts-accounts-and-each-filter-narrows
  ;; WATCHED: each filter left out; the limit taken before a filter
  (with-database (path)
    (with-connection (connection path)
      (replacement-accounts! connection '((1 "a" "active" "admin") (2 "b" "disabled" "admin")
                                          (3 "c" "active" "admin") (4 "d" "disabled")
                                          (5 "e" "deletion-pending")))
      (is equal '("e") (replacement-listed connection :limit 1))
      (is equal '("e" "d" "c" "b") (replacement-listed connection :limit 4))
      (is equal '("e" "d" "c" "b" "a") (replacement-listed connection :limit 5))
      (is equal '("e" "d" "c" "b" "a") (replacement-listed connection :limit 6))
      (is equal '("c" "a") (replacement-listed connection :state :active))
      (is equal '("d" "b") (replacement-listed connection :state :disabled))
      (is equal '("e") (replacement-listed connection :state :deletion-pending))
      (is equal '("d") (replacement-listed connection :state :disabled :limit 1))
      (is equal '("b") (replacement-listed connection :state :disabled :after (invariant-uuid 4)))
      (is equal '("b") (replacement-listed connection :login-name "b"))
      ;; whole, and as it is stored
      (is equal '() (replacement-listed connection :login-name "B"))
      (is equal '() (replacement-listed connection :login-name "%"))
      (is equal '() (replacement-listed connection :login-name "b" :state :active))
      (is equal '() (replacement-listed connection :login-name "b" :after (invariant-uuid 2))))))

(defun replacement-statements (function)
  "How many statements FUNCTION sends."
  (let ((count 0))
    (dolist (name '(query-rows query-value execute!))
      (sb-int:encapsulate name 'replacement-count
                          (lambda (next &rest arguments)
                            (incf count)
                            (apply next arguments))))
    (unwind-protect (funcall function)
      (dolist (name '(query-rows query-value execute!))
        (sb-int:unencapsulate name 'replacement-count)))
    count))

(define-test a-page-costs-the-same-statements-however-long-it-is
  ;; "never one statement for each account". WATCHED: the permissions read account by account
  (with-database (path)
    (with-connection (connection path)
      (replacement-accounts! connection '((1 "a" "active" "admin")))
      (is = 1 (replacement-statements
               (lambda () (find-account connection (invariant-uuid 1)))))
      (let ((one (replacement-statements (lambda () (list-accounts connection :limit 9)))))
        (true (<= 1 one 2))
        (replacement-accounts! connection '((2 "b" "active" "admin") (3 "c" "active")
                                            (4 "d" "active" "admin")))
        (is = one (replacement-statements (lambda () (list-accounts connection :limit 9))))))))

(define-test accounts-are-found-and-listed-by-an-index
  ;; as query-plan-tests.lisp. WATCHED: "? IS NULL OR subject < ?" for the position, and the login
  ;; name compared after lower(): each scans the table
  (with-database (path)
    (with-connection (connection path)
      (replacement-accounts! connection '((1 "a" "active" "admin") (2 "b" "active" "admin")))
      (flet ((steps (&rest options)
               (plan-of path (lambda () (apply #'list-accounts connection :limit 2 options))))
             (check! (steps wanted)
               (true (member wanted steps :test #'string=) "~S is not in ~S" wanted steps)
               ;; the first page alone walks the accounts, and it walks the key and stops at its limit
               (dolist (step steps)
                 (false (and (search "SCAN accounts" step) (not (search "USING INDEX" step)))
                        "~A" step)
                 (false (search "SCAN account_permissions" step) "~A" step)
                 (false (search "SCAN p" step) "~A" step))))
        (check! (steps) "SCAN accounts USING INDEX sqlite_autoindex_accounts_1")
        (check! (steps :state :active) "SCAN accounts USING INDEX sqlite_autoindex_accounts_1")
        (check! (steps :after (invariant-uuid 2))
                "SEARCH accounts USING INDEX sqlite_autoindex_accounts_1 (subject<?)")
        (check! (steps :state :active :after (invariant-uuid 2))
                "SEARCH accounts USING INDEX sqlite_autoindex_accounts_1 (subject<?)")
        (check! (steps :login-name "a")
                "SEARCH accounts USING INDEX sqlite_autoindex_accounts_2 (login_name=?)")
        (dolist (step (plan-of path (lambda () (find-account connection (invariant-uuid 1)))))
          (is eql 0 (search "SEARCH " step) "~A" step))))))

;;; The guard's count

(defun replacement-guard-accounts! (connection)
  "Two counted administrators, 1 and 2, and four accounts that lack one condition each."
  (mapc (lambda (row)
          (destructuring-bind (number state permissions password?) row
            (store-account! connection :subject (invariant-uuid number)
                                       :login-name (format nil "n~D" number)
                                       :state state :permissions permissions
                                       :phc (and password? (history-phc number)))))
        '((1 "active" ("admin") t) (2 "active" ("admin") t) (3 "disabled" ("admin") t)
          (4 "deletion-pending" ("admin") t) (5 "active" ("admin") nil)
          (6 "active" ("reader") t))))

(define-test an-administrator-is-counted-when-active-with-admin-and-a-password
  ;; "It counts only counted administrators: accounts that are active, hold admin, and have a
  ;; password credential". WATCHED: each of the three left out; the target counted among the others
  (with-database (path)
    (with-connection (connection path)
      (replacement-guard-accounts! connection)
      (flet ((others (number)
               (with-write-transaction (connection)
                 (other-counted-administrators connection (invariant-uuid number)))))
        (is = 1 (others 1))
        (is = 1 (others 2))
        (dolist (number '(3 4 5 6 9))
          (is = 2 (others number) "~D" number)))
      ;; the guard is true in a write transaction only
      (true (replacement-silent-type-error?
             (lambda () (other-counted-administrators connection (invariant-uuid 1)))))
      (true (replacement-silent-type-error?
             (lambda ()
               (with-read-transaction (connection)
                 (other-counted-administrators connection (invariant-uuid 1)))))))))

;;; Replacing (KAC-03, KAC-04)

(define-test a-replacement-writes-the-account-its-permissions-and-one-event
  ;; KAC-03: "release any old login claim, advance revision once, and append one audit event"; the
  ;; password and the sessions stay. WATCHED: the revision left; updated_at_ms left; every account
  ;; changed; the actor taken for the subject; the resource given
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1))
      (store-account! connection :subject +store-other-subject+ :login-name "ben"
                                 :permissions '("admin") :phc (history-phc 2))
      (store-session! connection (store-keys) (store-credential))
      (destructuring-bind (accounts permissions passwords sessions events)
          (account-store-rows connection)
        (declare (ignore events))
        (multiple-value-bind (outcome account)
            (replacement-attempt! connection +store-subject+
                                  '(:login-name "ren" :display-name "Ren" :permissions (:admin)))
          (is eq :updated outcome)
          (is equal (list +store-subject+ "ren" "Ren" '(:admin) :active 2 1 (1+ +store-now+))
              (store-account-slots account))
          (is equal (store-account-slots (find-account connection +store-subject+))
              (store-account-slots account)))
        (is equalp (list (list (list +store-subject+ "ren" "Ren" "active" 2 1 (1+ +store-now+))
                               (second accounts))
                         (cons (list +store-subject+ "admin") permissions)
                         passwords
                         sessions
                         (list (list +store-event-id+ "account_changed" "succeeded"
                                     +store-subject+ nil +store-other-subject+ +store-request-id+
                                     (1+ +store-now+))))
            (account-store-rows connection)))
      ;; the old name is free from then on, and one member alone leaves the others
      (is eq :updated (replacement-attempt! connection +store-other-subject+ '(:login-name "hana")
                                            :event-id (invariant-uuid 1)))
      (is equal (list +store-other-subject+ "hana" "ben" '(:admin) :active 2 1 (1+ +store-now+))
          (store-account-slots (find-account connection +store-other-subject+)))
      (is eq :updated (replacement-attempt! connection +store-subject+ '(:permissions ())
                                            :event-id (invariant-uuid 2)))
      (is equal (list +store-subject+ "ren" "Ren" '() :active 3 1 (1+ +store-now+))
          (store-account-slots (find-account connection +store-subject+))))))

(define-test a-replacement-that-writes-nothing-writes-nothing
  ;; KAC-04: "no write, revision advance, login-claim change, or audit mutation"; the refusals too.
  ;; WATCHED: the event appended whatever the outcome; the held name looked for among active accounts
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :permissions '("admin") :phc (history-phc 1))
      (replacement-accounts! connection '((1 "a" "active") (2 "b" "disabled")
                                          (3 "c" "deletion-pending")))
      (let ((before (account-store-rows connection)))
        (flet ((check! (outcome subject changes &rest options)
                 (multiple-value-bind (answered account)
                     (apply #'replacement-attempt! connection subject changes options)
                   (is eq outcome answered "~S" changes)
                   (is equal (store-account-slots (find-account connection subject))
                       (store-account-slots account) "~S" changes)
                   (is equal before (account-store-rows connection) "~S" changes))))
          (check! :unchanged +store-subject+ '())
          (check! :unchanged +store-subject+ '(:login-name "hana" :display-name "hana"
                                               :permissions (:admin :admin)))
          (check! :not-found (invariant-uuid 9) '(:display-name "Ren"))
          (check! :stale +store-subject+ '(:display-name "Ren") :current? (constantly nil))
          (check! :stale +store-subject+ '() :current? (constantly nil))
          (check! :state-conflict (invariant-uuid 3) '(:display-name "Ren"))
          (check! :state-conflict (invariant-uuid 3) '())
          (dolist (name '("a" "b" "c"))
            (check! :login-name-conflict +store-subject+ (list :login-name name)))
          ;; "The claim is checked before the last-administrator guard"
          (check! :login-name-conflict +store-subject+ '(:login-name "a" :permissions ()))
          (check! :last-admin +store-subject+ '(:login-name "free" :permissions ()))))
      ;; an account's own name is held by no other
      (is eq :updated (replacement-attempt! connection +store-subject+
                                            '(:login-name "hana" :display-name "Ren"))))))

(define-test a-disabled-account-is-replaced-and-its-admin-is-taken-without-the-guard
  ;; "Such an account can be ... demoted without the guard". WATCHED: the state of the target left
  ;; out of the guard
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :state "disabled" :permissions '("admin") :phc (history-phc 1))
      (is eq :updated (replacement-attempt! connection +store-subject+ '(:permissions ())))
      (is equal (list +store-subject+ "hana" "hana" '() :disabled 2 1 (1+ +store-now+))
          (store-account-slots (find-account connection +store-subject+))))))

(define-test of-two-administrators-one-can-be-demoted-and-then-the-other-cannot
  ;; WATCHED: a password of the target not asked for, or that of the others
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :permissions '("admin") :phc (history-phc 1))
      (store-account! connection :subject +store-other-subject+ :login-name "ben"
                                 :permissions '("admin") :phc (history-phc 2))
      (is eq :updated (replacement-attempt! connection +store-subject+ '(:permissions ())))
      (is eq :last-admin (replacement-attempt! connection +store-other-subject+
                                               '(:permissions ())))
      ;; what does not take admin away is not the guard's
      (is eq :updated (replacement-attempt! connection +store-other-subject+
                                            '(:display-name "Ben" :permissions (:admin))
                                            :event-id (invariant-uuid 1)))
      ;; Hana holds admin again and has no password: she is not one that could take Ben's place
      (execute! connection "INSERT INTO account_permissions VALUES (?, 'admin')" +store-subject+)
      (execute! connection "DELETE FROM password_credentials WHERE subject = ?" +store-subject+)
      (is eq :last-admin (replacement-attempt! connection +store-other-subject+
                                               '(:permissions ())))
      ;; nor does the guard keep Ben once Ben has none
      (execute! connection "DELETE FROM password_credentials")
      (is eq :updated (replacement-attempt! connection +store-other-subject+ '(:permissions ())
                                            :event-id (invariant-uuid 2))))))

(define-test the-client-is-asked-once-about-the-account-of-the-transaction
  ;; ADR 0012 AC 6. WATCHED: CURRENT? asked for an account that is not there; asked twice.
  ;; That the route asks inside the transaction is held by OF-TWO-PATCHES-WITH-ONE-TAG-ONE-SUCCEEDS
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let ((asked '()))
        (flet ((current? (account)
                 (push (list (store-account-slots account)
                             (konbini.lib.sqlite:connection-in-write-transaction? connection))
                       asked)
                 t))
          (is eq :not-found (replacement-attempt! connection (invariant-uuid 9) '()
                                                  :current? #'current?))
          (is equal '() asked)
          (let ((before (store-account-slots (find-account connection +store-subject+))))
            (is eq :updated (replacement-attempt! connection +store-subject+ '(:display-name "Ren")
                                                  :current? #'current?))
            (is equal (list (list before t)) asked)))))))

(defun replacement-failing-after (count function)
  "Call FUNCTION while EXECUTE! signals OPERATION-ABORTED once COUNT of its statements have run."
  (let ((ran 0))
    (sb-int:encapsulate 'execute! 'replacement-failpoint
                        (lambda (next &rest arguments)
                          (when (= ran count) (error 'operation-aborted))
                          (incf ran)
                          (apply next arguments)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'execute! 'replacement-failpoint))))

(defun replacement-event! (connection)
  "The row of an event that has the identifier of REPLACEMENT-ATTEMPT!'s."
  (with-write-transaction (connection)
    (append-audit-event! connection :id +store-event-id+ :kind :account-changed
                                    :subject +store-subject+ :actor +store-subject+
                                    :now +store-now+)))

(define-test a-replacement-and-its-event-commit-together-or-not-at-all
  ;; ADR 0012 AC 5. WATCHED: the event in a transaction of its own; a failure of it passed over
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :permissions '("admin"))
      (let ((before (account-store-rows connection))
            (changes '(:login-name "ren" :display-name "Ren" :permissions ())))
        (flet ((replace! () (replacement-attempt! connection +store-subject+ changes)))
          ;; the account, its permissions and the event: at least three statements
          (dotimes (count 3)
            (fail (replacement-failing-after count #'replace!) 'operation-aborted)
            (is equal before (account-store-rows connection) "after ~D" count))
          (fail (account-store-call-at-failpoint #'replace!) 'operation-aborted)
          (is equal before (account-store-rows connection))
          ;; the event's identifier is taken: the table refuses it, and the condition passes
          (replacement-event! connection)
          (let ((before (account-store-rows connection)))
            (fail (replace!) 'database-constraint-violation)
            (is equal before (account-store-rows connection))))))))

(define-test a-replacement-refuses-what-is-wrong-before-it-reads-and-shows-none-of-it
  ;; WATCHED: the event's identifier judged by APPEND-AUDIT-EVENT! alone, so that a patch without a
  ;; change passes with any; the write transaction not asked for
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (let ((before (account-store-rows connection)))
        (flet ((attempt! (&rest options)
                 (apply #'replacement-attempt! connection +store-subject+ '() options)))
          (redaction-each
            (find-account m +store-subject+)
            (find-account connection m)
            (list-accounts m :limit 1)
            (list-accounts connection :limit m)
            (list-accounts connection :limit 1 :after m)
            (list-accounts connection :limit 1 :state m)
            (list-accounts connection :limit 1 :login-name w)
            (other-counted-administrators m +store-subject+)
            (with-write-transaction (connection) (other-counted-administrators connection m))
            (replace-account! m :subject +store-subject+)
            (replacement-attempt! connection m '())
            (replacement-attempt! connection +store-subject+ m)
            (replacement-attempt! connection +store-subject+ (list :login-name w))
            (replacement-attempt! connection +store-subject+ (list :permissions (list m)))
            (replacement-attempt! connection +store-subject+ (list :permissions '(:reader)))
            (attempt! :current? m)
            (attempt! :actor m)
            (attempt! :actor nil)
            (attempt! :event-id m)
            (attempt! :request-id m)
            (attempt! :now m))
          (true (replacement-silent-type-error? (lambda () (list-accounts connection :limit 0))))
          ;; for an account that is not there too, where nothing after it would ask
          (dolist (subject (list +store-subject+ (invariant-uuid 9)))
            (true (replacement-silent-type-error?
                   (lambda ()
                     (replace-account! connection :subject subject :changes '()
                                                  :current? (constantly t)
                                                  :actor +store-other-subject+
                                                  :event-id +store-event-id+
                                                  :request-id +store-request-id+ :now 1))))))
        (is equal before (account-store-rows connection))))))

(define-test nothing-of-a-password-or-a-session-is-in-what-an-account-shows
  ;; ADR 0014 AC 56; the canary search. WATCHED: the hash, or the verifier of a session, put into the
  ;; representation
  (with-sign-in-world (world)
    (let ((connection (world-connection world))
          (service (world-service world))
          (search (make-canary-search (koseki-canaries))))
      (store-account! connection :permissions '("admin") :phc (store-phc (world-fake world)))
      (store-session! connection (koseki-verifier-keys service) (store-credential))
      (replacement-attempt! connection +store-subject+ '(:display-name "Ren"))
      (let ((account (find-account connection +store-subject+))
            (stored (cons (query-value connection "SELECT phc FROM password_credentials")
                          (first (query-rows connection
                                             "SELECT id, hex(verifier) FROM sessions")))))
        (is = 3 (length stored))
        (dolist (account (cons account (list-accounts connection :limit 5)))
          (let* ((written (write-json (account-body account)))
                 (text (if (stringp written)
                           written
                           (sb-ext:octets-to-string written :external-format :utf-8))))
            (is equal '() (search-answer search "account"
                                         (list 200 (list :etag (account-entity-tag account)) text)))
            (dolist (value stored)
              (false (search value text :test #'char-equal)))))
        (dolist (value stored)
          (false (search value (account-entity-tag account) :test #'char-equal))))
      (is equal '() (search-log search (world-recorder world)))
      (true (store-log-held? (world-path world)))
      (is equal '() (search-database search (world-path world))))))
