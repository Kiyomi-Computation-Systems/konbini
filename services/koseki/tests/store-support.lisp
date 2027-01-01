(in-package #:konbini.service.koseki.tests)

;;;; Rows of accounts and sessions for the tests of WP22 to WP24, written by the tests' own SQL, so
;;;; that a test of one store needs no other store to be built. Every helper is prefixed STORE-.

(alexandria:define-constant +store-subject+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c01" :test #'string=)
(alexandria:define-constant +store-other-subject+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c02"
  :test #'string=)
(alexandria:define-constant +store-event-id+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c03" :test #'string=)
(alexandria:define-constant +store-request-id+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c04"
  :test #'string=)

(defconstant +store-now+ 1789309531482 "The wall clock of a test's service (SERVICE-OF).")

(defparameter *store-password* "canary~~~password~~~"
  "The password of the accounts below: the canary of KOSEKI-CANARIES.")

(defun store-phc (fake)
  "The hash of *STORE-PASSWORD* by FAKE, a FAKE-ARGON2, which then verifies it."
  (with-hash-slot (slot (make-password-hasher (fake-argon2-value fake)
                                              :random-octets (make-fake-entropy 7)
                                              :slots 1 :wait-ms 1000))
    (hash-password slot (make-password *store-password*))))

(defun store-account! (connection &key (subject +store-subject+) (login-name "hana")
                                    (state "active") (permissions '()) phc)
  "One account, with the password PHC unless that is NIL."
  (execute! connection
            "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, ?, ?, ?, 1, 1, 1)"
            subject login-name login-name state)
  (dolist (permission permissions)
    (execute! connection "INSERT INTO account_permissions (subject, permission) VALUES (?, ?)"
              subject permission))
  (when phc
    (execute! connection "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
              subject phc)))

(defun store-keys (&key previous?)
  "Verifier keys whose session generation is s2, with s1 before it when PREVIOUS?."
  (flet ((key (label octet)
           (make-verifier-key label (make-array 32 :element-type '(unsigned-byte 8)
                                                   :initial-element octet))))
    (apply #'make-verifier-keys :session (key "s2" 2) :token (key "t2" 3)
           (and previous? (list :previous-session (key "s1" 1))))))

(defun store-credential (&optional (id *canary-credential-id*))
  "The session credential whose secret is the canary session-secret."
  (make-credential :session id
                   (utf-8 (subseq "canary~~~session-secret~~~~~~~~~~~~~~~~~" 0 32))))

(defun store-session! (connection keys credential &key (subject +store-subject+)
                                                    (issued-at +store-now+)
                                                    (last-used-at issued-at) revoked-at)
  "The row of CREDENTIAL, with its verifier under the current key of KEYS."
  (multiple-value-bind (verifier generation) (make-verifier keys credential)
    (execute! connection
              "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms, revoked_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?)"
              (credential-id credential) subject verifier generation issued-at last-used-at
              revoked-at)))

(defun store-session-times (connection &optional (id *canary-credential-id*))
  "(ISSUED LAST-USED REVOKED) of the session ID, or NIL."
  (first (query-rows connection
                     "SELECT issued_at_ms, last_used_at_ms, revoked_at_ms FROM sessions WHERE id = ?"
                     id)))

(defun store-audit-rows (connection)
  "(KIND OUTCOME SUBJECT RESOURCE ACTOR REQUEST-ID TIME) of every event, in the order appended."
  (query-rows connection
              "SELECT kind, outcome, subject, resource, actor, request_id, occurred_at_ms FROM audit_events ORDER BY rowid"))

(defun store-log-held? (path)
  "True when the write-ahead log of the database at PATH stands and holds something, so that
SEARCH-DATABASE reads it too. It is gone once the last connection is closed."
  (let ((log (concatenate 'string path "-wal")))
    (and (probe-file log)
         (with-open-file (stream log :element-type '(unsigned-byte 8))
           (plusp (file-length stream))))))

;;; A started service, for the tests of a sign-in

(defstruct (sign-in-world (:conc-name world-) (:copier nil))
  "What a test of a sign-in holds: a started SERVICE, the FAKE that hashes for it, a CONNECTION of
its own to its database at PATH, and the RECORDER of its log."
  (service nil :read-only t)
  (fake nil :read-only t)
  (connection nil :read-only t)
  (path nil :read-only t)
  (recorder nil :read-only t))

(defun call-with-sign-in-world (function &key slice before)
  "Call FUNCTION with a SIGN-IN-WORLD whose database holds no account and whose fake has no call.
SLICE is given to SLICE-FOR and BEFORE to the fake."
  (with-database (path)
    (let ((fake (make-fake-argon2 :before before))
          (recorder (make-log-recorder)))
      (call-with-opening
       (lambda (open) (declare (ignore open)) (fake-argon2-value fake))
       (lambda ()
         (let ((service (service-of (apply #'slice-for path slice)
                                    :log-event (recorder-function recorder)))
               (ledger (make-handle-ledger)))
           (unwind-protect
                (progn
                  (start-service! service (open-context) ledger)
                  (setf (fake-argon2-calls fake) '()
                        (log-recorder-events recorder) '())
                  (with-connection (connection path)
                    (funcall function
                             (make-sign-in-world :service service :fake fake :path path
                                                 :connection connection :recorder recorder))))
             (stop-and-release! service ledger))))))))

(defmacro with-sign-in-world ((world &rest options) &body body)
  `(call-with-sign-in-world (lambda (,world) ,@body) ,@options))

;;; Accounts and sessions as values, for the tests of WP25 and WP26

(defun store-make-account (&rest changes)
  "Hana's ACCOUNT, an active one at revision 1 without a permission, with CHANGES to its slots."
  (apply #'make-account
         (append changes (list :subject +store-subject+ :login-name "hana" :display-name "Hana"
                               :permissions '() :state :active :revision 1
                               :created-at +store-now+ :updated-at +store-now+))))

(defun store-account-slots (account)
  "Every slot of ACCOUNT as a list, or NIL for NIL: (SUBJECT LOGIN-NAME DISPLAY-NAME PERMISSIONS STATE
REVISION CREATED-AT UPDATED-AT). The model has accessors of the same names, so those of
KONBINI.SERVICE.KOSEKI are not imported here."
  (and account
       (list (konbini.service.koseki:account-subject account)
             (konbini.service.koseki:account-login-name account)
             (konbini.service.koseki:account-display-name account)
             (konbini.service.koseki:account-permissions account)
             (konbini.service.koseki:account-state account)
             (konbini.service.koseki:account-revision account)
             (konbini.service.koseki:account-created-at account)
             (konbini.service.koseki:account-updated-at account))))

;;; Tokens, for the tests of WP28 to WP30

(defun store-token-credential (kind &optional (id *canary-credential-id*))
  "A credential of KIND, :API-TOKEN or :SETUP-TOKEN, whose secret is the canary of
STORE-CREDENTIAL."
  (make-credential kind id (utf-8 (subseq "canary~~~session-secret~~~~~~~~~~~~~~~~~" 0 32))))

(defun store-setup-token! (connection keys credential
                           &key (subject +store-subject+) (issued-at +store-now+)
                             (expires-at (+ issued-at 86400000)) consumed-at revoked-at)
  "The row of CREDENTIAL, a :SETUP-TOKEN credential, with its verifier under the current key of
KEYS."
  (multiple-value-bind (verifier generation) (make-verifier keys credential)
    (execute! connection
              "INSERT INTO password_setup_tokens (id, subject, verifier, generation, issued_at_ms, expires_at_ms, consumed_at_ms, revoked_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
              (credential-id credential) subject verifier generation issued-at expires-at
              consumed-at revoked-at)))

(defun store-api-token! (connection keys credential
                         &key (subject +store-subject+) label (permissions '())
                           (issued-at +store-now+) last-used-at expires-at revoked-at)
  "The row of CREDENTIAL, an :API-TOKEN credential, and those of its grant, PERMISSIONS, which are
texts as they are stored."
  (multiple-value-bind (verifier generation) (make-verifier keys credential)
    (execute! connection
              "INSERT INTO api_tokens (id, subject, label, verifier, generation, issued_at_ms, last_used_at_ms, expires_at_ms, revoked_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)"
              (credential-id credential) subject label verifier generation issued-at last-used-at
              expires-at revoked-at)
    (dolist (permission permissions)
      (execute! connection "INSERT INTO api_token_permissions (token, permission) VALUES (?, ?)"
                (credential-id credential) permission))))

(defun store-setup-token-times (connection &optional (id *canary-credential-id*))
  "(ISSUED EXPIRES CONSUMED REVOKED) of the setup token ID, or NIL."
  (first (query-rows connection
                     "SELECT issued_at_ms, expires_at_ms, consumed_at_ms, revoked_at_ms FROM password_setup_tokens WHERE id = ?"
                     id)))

(defun store-api-token-times (connection &optional (id *canary-credential-id*))
  "(ISSUED LAST-USED EXPIRES REVOKED) of the API token ID, or NIL."
  (first (query-rows connection
                     "SELECT issued_at_ms, last_used_at_ms, expires_at_ms, revoked_at_ms FROM api_tokens WHERE id = ?"
                     id)))
