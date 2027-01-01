(in-package #:konbini.service.koseki.tests)

;;;; The store of accounts (KAC-01, PWD-01, PWD-03). Helpers are prefixed ACCOUNT-STORE-.

(defun account-store-provision! (connection &rest changes)
  "PROVISION-ACCOUNT! of an administrator Hana with a password, with CHANGES to its arguments."
  (apply #'provision-account! connection
         (append changes
                 (list :subject +store-subject+ :login-name "hana" :display-name "Hana"
                       :permissions '(:admin) :phc (history-phc 1) :event-id +store-event-id+
                       :now +store-now+))))

(defun account-store-rows (connection)
  "Every row of the tables that a transition of this store may write, in a fixed order."
  (mapcar (lambda (table)
            (query-rows connection (format nil "SELECT * FROM ~A ORDER BY 1, 2" table)))
          '("accounts" "account_permissions" "password_credentials" "sessions" "audit_events")))

(defun account-store-call-at-failpoint (function)
  "Call FUNCTION while APPEND-AUDIT-EVENT! signals OPERATION-ABORTED in place of appending."
  (sb-int:encapsulate 'append-audit-event! 'store-failpoint
                      (lambda (function &rest arguments)
                        (declare (ignore function arguments))
                        (error 'operation-aborted)))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'append-audit-event! 'store-failpoint)))

(define-test an-account-its-password-and-its-event-commit-together-or-not-at-all
  ;; WATCHED: append the event in a second transaction; the failpoint is before the append
  (with-database (path)
    (with-connection (connection path)
      (flet ((provision! () (account-store-provision! connection))
             (counts () (mapcar #'length (account-store-rows connection))))
        (fail (account-store-call-at-failpoint #'provision!) 'operation-aborted)
        (is equal '(0 0 0 0 0) (counts))
        (is eq :created (provision!))
        (is equal '(1 1 1 0 1) (counts))
        ;; ADR 0014, AC 2
        (is eq :login-name-conflict (provision!))
        (is equal '(1 1 1 0 1) (counts))))))

(define-test a-provisioned-account-is-active-at-revision-one-with-what-it-was-given
  ;; WATCHED: the permission's row left out; the password's version from 0
  (with-database (path)
    (with-connection (connection path)
      (is eq :created (account-store-provision! connection :permissions '(:admin :admin)
                                                           :actor +store-other-subject+
                                                           :request-id +store-request-id+))
      (is equal (list (list (list +store-subject+ "hana" "Hana" "active" 1 +store-now+ +store-now+))
                      (list (list +store-subject+ "admin"))
                      (list (list +store-subject+ (history-phc 1) 1))
                      '()
                      (list (list +store-event-id+ "account_provisioned" "succeeded"
                                  +store-subject+ nil +store-other-subject+ +store-request-id+
                                  +store-now+)))
          (account-store-rows connection)))))

(define-test an-account-without-a-password-or-a-permission-has-no-row-of-either
  (with-database (path)
    (with-connection (connection path)
      (is eq :created (account-store-provision! connection :phc nil :permissions '()))
      (is equal '(1 0 0 0 1) (mapcar #'length (account-store-rows connection))))))

(define-test every-permission-of-the-vocabulary-has-a-stored-text
  ;; the store names them itself: Koseki's own system does not depend on konbini.lib.identity
  (is equal (mapcar (lambda (permission) (string-downcase (redaction-opaque permission)))
                    konbini.lib.identity:+permissions+)
      (mapcar (lambda (permission)
                (with-database (path)
                  (with-connection (connection path)
                    (account-store-provision! connection :permissions (list permission))
                    (query-value connection "SELECT permission FROM account_permissions"))))
              konbini.lib.identity:+permissions+)))

(define-test a-login-name-is-held-by-an-account-in-any-state
  ;; WATCHED: the claim looked for among active accounts, or after the insert
  (dolist (state '("active" "disabled" "deletion-pending"))
    (with-database (path)
      (with-connection (connection path)
        (store-account! connection :subject +store-other-subject+ :state state)
        (let ((before (account-store-rows connection)))
          (is eq :login-name-conflict (account-store-provision! connection) "~A" state)
          (is equal before (account-store-rows connection) "~A" state))))))

(define-test a-provision-inside-a-transaction-is-undone-with-it
  (with-database (path)
    (with-connection (connection path)
      (fail (with-write-transaction (connection)
              (account-store-provision! connection)
              (error 'operation-aborted))
          'operation-aborted)
      (is equal '(0 0 0 0 0) (mapcar #'length (account-store-rows connection))))))

(define-test a-provision-refuses-what-may-not-be-stored-and-shows-none-of-it
  ;; WATCHED: the check of the PHC string left out: a password would be stored as it was typed
  (with-database (path)
    (with-connection (connection path)
      (redaction-each
        (provision-account! m)
        (account-store-provision! connection :subject m)
        (account-store-provision! connection :login-name w)
        (account-store-provision! connection :display-name w)
        (account-store-provision! connection :permissions m)
        (account-store-provision! connection :permissions w)
        (account-store-provision! connection :phc m)
        (account-store-provision! connection :event-id m)
        (account-store-provision! connection :actor m)
        (account-store-provision! connection :request-id m)
        (account-store-provision! connection :now m))
      ;; an obsolete profile is accepted from a row, and never written
      (fail (account-store-provision!
             connection :phc "$argon2id$v=19$m=32768,t=3,p=4$MDEyMzQ1Njc4OWFiY2RlZg$MDEyMzQ1Njc4OWFiY2RlZg")
          'type-error)
      (is equal '(0 0 0 0 0) (mapcar #'length (account-store-rows connection))))))

;;; The administrators at a start

(define-test the-check-of-the-administrators-counts-only-one-who-can-sign-in
  ;; ADR 0014: "at least one account in any state ... and no account that is active, holds admin,
  ;; and has a password credential". WATCHED: each of the three conditions left out
  (dolist (row (list '(:no-accounts)
                     (list :present '("active" ("admin") t))
                     (list :no-active-admin '("active" ("admin") nil))
                     (list :no-active-admin '("active" () t))
                     ;; a permission that is not admin, as a later vocabulary may have
                     (list :no-active-admin '("active" ("reader") t))
                     (list :no-active-admin '("disabled" ("admin") t))
                     (list :no-active-admin '("deletion-pending" ("admin") t))
                     ;; the three conditions hold, and of no one account
                     (list :no-active-admin '("active" ("admin") nil) '("active" () t))
                     (list :present '("disabled" ("admin") t) '("active" ("admin") t))))
    (with-database (path)
      (with-connection (connection path)
        (mapc (lambda (account subject login-name)
                (destructuring-bind (state permissions password?) account
                  (store-account! connection :subject subject :login-name login-name :state state
                                             :permissions permissions
                                             :phc (and password? (history-phc 1)))))
              (rest row) (list +store-subject+ +store-other-subject+) '("hana" "ren")))
      ;; a start asks through a connection that it only reads with
      (with-connection (connection path :verifier)
        (is eq (first row) (active-administrator-check connection) "~S" row)))))

(define-test a-tombstone-alone-is-an-instance-that-has-had-accounts
  ;; ADR 0014: "at least one account in any state, deleted included". An instance whose every account was
  ;; deleted is no new one. WATCHED: the tombstones left out
  (with-database (path)
    (with-connection (connection path)
      (is eq :no-accounts (active-administrator-check connection))
      (deletion-add! connection :state "completed" :participants '())
      (execute! connection "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 5)"
                +store-subject+ +deletion-id+)
      (is eq :no-active-admin (active-administrator-check connection)))))

;;; What a sign-in reads

(defun account-store-candidate (connection &optional (login-name "hana"))
  "What a sign-in reads of LOGIN-NAME, as a list, or NIL."
  (let ((candidate (find-sign-in-candidate connection login-name)))
    (and candidate (list (candidate-subject candidate) (candidate-state candidate)
                         (candidate-phc candidate) (candidate-version candidate)))))

(define-test a-candidate-is-the-account-of-the-name-in-any-state
  ;; WATCHED: only accounts with a password found, so that one without is an unknown name
  (dolist (row '(("active" :active) ("disabled" :disabled) ("deletion-pending" :deletion-pending)))
    (destructuring-bind (state key) row
      (with-database (path)
        (with-connection (connection path)
          (is eq nil (account-store-candidate connection))
          (store-account! connection :state state :phc (history-phc 1))
          (store-account! connection :subject +store-other-subject+ :login-name "ren" :state state)
          (is equal (list +store-subject+ key (history-phc 1) 1)
              (account-store-candidate connection))
          (is equal (list +store-other-subject+ key nil nil)
              (account-store-candidate connection "ren"))
          (is eq nil (account-store-candidate connection "Hana"))
          (false (konbini.lib.sqlite:connection-in-transaction? connection)))))))

(define-test a-candidate-shows-its-type-only
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1))
      (let ((candidate (find-sign-in-candidate connection "hana")))
        (is equal "#<SIGN-IN-CANDIDATE>" (prin1-to-string candidate))
        (is equal (format nil "#<SIGN-IN-CANDIDATE>~%")
            (string-left-trim '(#\Newline)
                              (with-output-to-string (stream) (describe candidate stream))))
        (redaction-each
          (find-sign-in-candidate m "hana")
          (find-sign-in-candidate connection w)
          (candidate-current? m candidate)
          (candidate-current? connection m)
          (replace-password-hash! m candidate (history-phc 2))
          (replace-password-hash! connection m (history-phc 2)))))))

(define-test a-candidate-is-current-until-its-account-or-its-password-changes
  ;; PWD-02, guards 3 and 4. WATCHED: the state, the string and the version left out, each alone
  (dolist (row (list '(t "UPDATE accounts SET display_name = 'Ren'")
                     '(nil "UPDATE accounts SET state = 'disabled'")
                     '(nil "UPDATE accounts SET state = 'deletion-pending'")
                     '(nil "UPDATE password_credentials SET version = 2")
                     (list nil (format nil "UPDATE password_credentials SET phc = '~A'"
                                       (history-phc 2)))
                     '(nil "DELETE FROM password_credentials")))
    (destructuring-bind (current? change) row
      (with-database (path)
        (with-connection (connection path)
          (store-account! connection :phc (history-phc 1))
          (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                     :phc (history-phc 1))
          (let ((candidate (find-sign-in-candidate connection "hana")))
            (execute! connection change)
            (is eq current? (with-write-transaction (connection)
                              (candidate-current? connection candidate))
                "~A" change)))))))

(define-test a-candidate-without-a-password-is-never-current
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (is eq nil (candidate-current? connection (find-sign-in-candidate connection "hana"))))))

;;; PWD-03

(defun account-store-rehash! (connection candidate &rest changes)
  (with-write-transaction (connection)
    (apply #'replace-password-hash! connection candidate (history-phc 2)
           (append changes (list :event-id +store-event-id+ :request-id +store-request-id+
                                 :now +store-now+)))))

(define-test a-rehash-changes-the-stored-string-and-its-version-and-nothing-else
  ;; PWD-03: "do not advance account revision ... or revoke unrelated artifacts"
  ;; WATCHED: the revision or updated_at_ms moved; every password replaced; the actor left out
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1) :permissions '("admin"))
      (store-account! connection :subject +store-other-subject+ :login-name "ren"
                                 :phc (history-phc 3))
      (store-session! connection (store-keys) (store-credential))
      (destructuring-bind (accounts permissions passwords sessions events)
          (account-store-rows connection)
        (declare (ignore passwords events))
        (is equal '() (multiple-value-list
                       (account-store-rehash! connection
                                              (find-sign-in-candidate connection "hana"))))
        (is equalp (list accounts permissions
                         (list (list +store-subject+ (history-phc 2) 2)
                               (list +store-other-subject+ (history-phc 3) 1))
                         sessions
                         (list (list +store-event-id+ "password_rehashed" "succeeded"
                                     +store-subject+ nil +store-subject+ +store-request-id+
                                     +store-now+)))
            (account-store-rows connection))))))

(define-test a-rehash-and-its-event-commit-together-or-not-at-all
  ;; ADR 0012, AC 5
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1))
      (let ((candidate (find-sign-in-candidate connection "hana"))
            (before (account-store-rows connection)))
        (fail (account-store-call-at-failpoint
               (lambda () (account-store-rehash! connection candidate)))
            'operation-aborted)
        (is equal before (account-store-rows connection))
        ;; and in no transaction it writes nothing at all
        (fail (replace-password-hash! connection candidate (history-phc 2)
                                      :event-id +store-event-id+ :now +store-now+)
            'type-error)
        (is equal before (account-store-rows connection))))))

(define-test a-rehash-never-replaces-a-password-set-since
  ;; WATCHED: the look at the candidate left out
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1))
      (let ((candidate (find-sign-in-candidate connection "hana")))
        (execute! connection "UPDATE password_credentials SET phc = ?, version = 2" (history-phc 3))
        (let ((before (account-store-rows connection)))
          (fail (account-store-rehash! connection candidate) 'type-error)
          (is equal before (account-store-rows connection)))))))

(define-test a-rehash-stores-only-a-hash-of-the-current-profile-and-shows-none
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :phc (history-phc 1))
      (let ((candidate (find-sign-in-candidate connection "hana"))
            (before (account-store-rows connection)))
        (redaction-each
          (with-write-transaction (connection)
            (replace-password-hash! connection candidate m :event-id +store-event-id+
                                                           :now +store-now+)))
        (is equal before (account-store-rows connection))))))
