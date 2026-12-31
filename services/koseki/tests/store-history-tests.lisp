(in-package #:konbini.service.koseki.tests)

;;;; The generated histories of the model against Koseki's real store: the driver that the
;;;; docstring of REPLAY-HISTORY! asks for, and the property. The password hash is the fake's. The
;;;; helpers are prefixed STORE-HISTORY-.

(defparameter *store-history-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 4) (:provision-subject . 2) (:sign-in . 8)
                        (:authenticate . 10) (:advance-clock . 5)))
  "The commands that WP22 to WP24 built, each as often as its weight.")

(defparameter *store-history-owner-commands*
  (append *store-history-commands*
          (alexandria:mappend (lambda (entry)
                                (make-list (cdr entry) :initial-element (car entry)))
                              '((:rotate-session . 6) (:revoke-session . 3)
                                (:change-password . 3) (:read-subject . 1)
                                (:replace-subject . 5) (:advance-clock . 2))))
  "Those and the commands of WP25 and WP26: histories without a token or a disabled account.")

(defparameter *store-history-token-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 6) (:provision-subject . 4) (:read-subject . 1)
                        (:replace-subject . 6) (:disable-subject . 4) (:enable-subject . 5)
                        (:sign-in . 14) (:authenticate . 8) (:advance-clock . 9)
                        (:rotate-session . 2) (:revoke-session . 1) (:change-password . 4)
                        (:issue-setup-token . 7) (:redeem . 9) (:create-token . 16)
                        (:authenticate-token . 26) (:rotate-token . 10) (:revoke-token . 6)))
  "Those and the commands of WP28 to WP30: all that production has. A package that builds another adds it
here, with a method of STORE-HISTORY-APPLY!.")

(defconstant +store-history-length+ 40 "The most commands of a history without tokens.")

(defconstant +store-history-token-length+ 100 "The most commands of a history with tokens.")

(defun store-history-password (number)
  "The password of the account NUMBER of a history: no canary, since a mismatch may be printed."
  (format nil "the password of number ~D" number))

(defun store-history-blocklist ()
  "A blocklist that holds the password of every account a history can have."
  (format nil "~{~A~%~}" (mapcar #'store-history-password
                                 (alexandria:iota +store-history-token-length+ :start 1))))

(defstruct (store-history (:copier nil))
  "The driver: services on one database, the CONNECTION it reads and presents sessions with, and what
it keeps of the history that runs. SERVICE signs in, BLOCKING does so with every password on its
blocklist, and COMMAND, which is never started, is the operator command's, with its log in RECORDER.
CLOCK is the wall clock of all three. MODEL-IDS and REAL-IDS map the identifiers of accounts,
sessions and tokens, PHCS each stored hash to the model's. PASSWORDS is by the real subject, since a login name
moves, and CREDENTIALS by the real identifier of the session or token. ENROLLED counts the passwords of the history
that runs. OUTCOMES are of every history, the latest first. Its slots change, which is
the point of the type."
  (path "" :read-only t)
  (connection nil :read-only t)
  (service nil :read-only t)
  (blocking nil :read-only t)
  (command nil :read-only t)
  (fake nil :read-only t)
  (recorder nil :read-only t)
  (clock nil :read-only t)
  (model-ids (make-hash-table :test 'equal) :read-only t)
  (real-ids (make-hash-table :test 'equal) :read-only t)
  (phcs (make-hash-table :test 'equal) :read-only t)
  (passwords (make-hash-table :test 'equal) :read-only t)
  (credentials (make-hash-table :test 'equal) :read-only t)
  (enrolled 0)
  (attempts 0)
  (outcomes '()))

(defun call-with-store-history (function)
  "Call FUNCTION with a STORE-HISTORY over a new database."
  (with-database (path)
    (let* ((fake (make-fake-argon2))
           (recorder (make-log-recorder))
           (clock (make-fake-clock +history-start-ms+))
           (ledgers (list (make-handle-ledger) (make-handle-ledger)))
           (opening (lambda (open) (declare (ignore open)) (fake-argon2-value fake))))
      (flet ((service (seed &rest slice)
               (service-of (apply #'slice-for path slice)
                           :random-octets (make-fake-entropy seed)
                           :wall-clock (clock-function clock)
                           :log-event (if (= 3 seed) (recorder-function recorder) (constantly nil)))))
        (let ((service (service 1))
              (blocking (service 2 :settings
                                 (list (cons "password-blocklist-ref"
                                             (secret (store-history-blocklist)))))))
          (unwind-protect
               (progn
                 (mapc (lambda (service ledger)
                         (start! service (open-context) ledger :opening opening))
                       (list service blocking) ledgers)
                 (with-connection (connection path)
                   (call-with-opening
                    opening
                    (lambda ()
                      (funcall function
                               (make-store-history :path path :connection connection
                                                   :service service :blocking blocking
                                                   :command (service 3) :fake fake
                                                   :recorder recorder :clock clock))))))
            (mapc #'release-handles! ledgers)))))))

(defun store-history-reset! (driver)
  "Make DRIVER's database empty and its clock the model's at the start of a history."
  (with-write-transaction ((store-history-connection driver))
    (dolist (table *history-tables*)
      (execute! (store-history-connection driver) (format nil "DELETE FROM ~A" table))))
  (mapc #'clrhash (list (store-history-model-ids driver) (store-history-real-ids driver)
                        (store-history-phcs driver) (store-history-passwords driver)
                        (store-history-credentials driver)))
  (setf (fake-clock-now (store-history-clock driver)) +history-start-ms+
        (store-history-enrolled driver) 0)
  (values))

;;; The identifiers and the hashes

(defun store-history-pair! (driver model real)
  "MODEL and REAL name one account, session or token."
  (setf (gethash model (store-history-real-ids driver)) real
        (gethash real (store-history-model-ids driver)) model)
  (values))

(defun store-history-real (driver identifier)
  "Production's identifier for the model's; one that never was is given as it is."
  (values (gethash identifier (store-history-real-ids driver) identifier)))

(defun store-history-model (driver identifier)
  (values (gethash identifier (store-history-model-ids driver) identifier)))

(defun store-history-stored-phc (driver subject)
  "The stored hash of the real SUBJECT."
  (query-value (store-history-connection driver)
               "SELECT phc FROM password_credentials WHERE subject = ?" subject))

(defun store-history-pair-hashes! (driver model-phc)
  "Every stored hash without a pair stands for MODEL-PHC."
  (dolist (row (query-rows (store-history-connection driver) "SELECT phc FROM password_credentials"))
    (alexandria:ensure-gethash (first row) (store-history-phcs driver) model-phc))
  (values))

(defun store-history-make-obsolete! (driver subject password)
  "Put a hash of PASSWORD under an obsolete profile in the place of SUBJECT's: no write of
production makes one."
  (let* ((current (store-history-stored-phc driver subject))
         (profile "m=65536,t=3,p=4")
         (start (search profile current))
         (obsolete (concatenate 'string (subseq current 0 start) "m=65536,t=2,p=1"
                                (subseq current (+ start (length profile))))))
    (setf (gethash obsolete (fake-argon2-hashes (store-history-fake driver))) (utf-8 password))
    (execute! (store-history-connection driver)
              "UPDATE password_credentials SET phc = ? WHERE subject = ?" obsolete subject)
    (values)))

(defun store-history-next-password! (driver)
  "A password that no account of the history had, on the blocklist of the service BLOCKING."
  (store-history-password (incf (store-history-enrolled driver))))

(defun store-history-subject-named (driver login-name)
  "The real subject of the account that has LOGIN-NAME now, or NIL."
  (values (query-value (store-history-connection driver)
                       "SELECT subject FROM accounts WHERE login_name = ?" login-name)))

(defun store-history-presented-password (driver subject word)
  "The PASSWORD that WORD, of a command of the model, stands for: the own one of the real SUBJECT, or
another."
  (make-password (ecase word
                   ((:right :right-and-blocked)
                    (gethash subject (store-history-passwords driver)
                             "the password of nobody at all"))
                   (:wrong "another password than that"))))

(defun store-history-service-for (driver word)
  "The service in which the password that WORD stands for is what WORD says."
  (if (eq :right-and-blocked word)
      (store-history-blocking driver)
      (store-history-service driver)))

(defun store-history-permission-texts (permissions)
  "PERMISSIONS, keywords, as the model has them."
  (sort (mapcar #'string-downcase permissions) #'string<))

(defun store-history-permission-keywords (texts)
  "TEXTS of the model as production takes them."
  (mapcar (lambda (text) (alexandria:eswitch (text :test #'string=) ("admin" :admin))) texts))

;;; The commands

(defgeneric store-history-apply! (name driver arguments)
  (:documentation "Carry out the command NAME with ARGUMENTS through production and return its
outcome in the model's word. An answer that the model has no word for is returned as it is."))

(defun store-history-created-subject (driver)
  "The subject that the operator command wrote last to its log."
  (cdr (assoc "subject_id" (event-fields (first (log-recorder-events (store-history-recorder driver))))
              :test #'string=)))

(defmethod store-history-apply! ((name (eql :create-admin)) driver arguments)
  (destructuring-bind (&key subject login-name phc) arguments
    (let ((password (store-history-next-password! driver)))
      (multiple-value-bind (outcome reason)
          (create-admin! (store-history-command driver) (store-history-connection driver)
                         :login-name login-name :password-ref (secret password))
        (cond ((eq :done outcome)
               (let ((real (store-history-created-subject driver)))
                 (store-history-pair! driver subject real)
                 (setf (gethash real (store-history-passwords driver)) password)
                 (when (search "t=2,p=1" phc)
                   (store-history-make-obsolete! driver real password))
                 (store-history-pair-hashes! driver phc)
                 :created))
              ((equal "login_name_conflict" reason) :login-name-conflict)
              (t (list outcome reason)))))))

(defun store-history-json (octets)
  "The JSON value of OCTETS."
  (parse-json (coerce octets '(simple-array (unsigned-byte 8) (*)))))

(defun store-history-replayed (driver stored)
  "The outcome of a replay, from STORED, the STORED-RESPONSE that was found: the identifier in it is the
model's again."
  (let ((body (store-history-json (stored-response-body stored))))
    (flet ((model-id (object) (store-history-model driver (values (json-object-get object "id")))))
      (ecase (stored-response-status stored)
        (201 (list :replayed (model-id body)))
        (409 (list :credential-secret-not-replayable
                   (model-id (json-object-get body "credential"))))))))

(defun store-history-keyed! (driver name request function)
  "Run FUNCTION, a function of a connection and the time, as one keyed transaction of the service. NAME
is a list as the model names a record, the caller, the command, the target and the key, and REQUEST what
else the command asks. FUNCTION returns the outcome and, for a success, the response to store and the
subject it is about."
  (destructuring-bind (caller operation target key) name
    (let* ((service (store-history-service driver))
           (now (service-now service))
           (keyed (and key
                       (make-keyed-request
                        (make-record-name
                         :subject (store-history-real driver caller) :method "POST"
                         :path (history-record-path (and target (store-history-real driver target)))
                         :operation (history-record-operation operation) :key key)
                        :body (utf-8 (prin1-to-string request)) :query nil))))
      (multiple-value-bind (outcome stored)
          (call-with-keyed-transaction service keyed now
                                       (lambda (connection) (funcall function connection now)))
        (if (eq :replay outcome) (store-history-replayed driver stored) outcome)))))

(defmethod store-history-apply! ((name (eql :provision-subject)) driver arguments)
  (destructuring-bind (&key subject login-name display-name permissions actor key request) arguments
    (store-history-keyed!
     driver (list actor name nil key) (list login-name display-name permissions)
     (lambda (connection now)
       (let* ((service (store-history-service driver))
              (real (service-identifier service now))
              (outcome (provision-account! connection
                                           :subject real :login-name login-name
                                           :display-name display-name
                                           :permissions (store-history-permission-keywords
                                                         permissions)
                                           :event-id (service-identifier service now)
                                           :actor (store-history-real driver actor)
                                           :request-id request :now now)))
         (cond ((eq :created outcome)
                (store-history-pair! driver subject real)
                (values outcome
                        (make-stored-response 201 '()
                                              :media-type "application/json"
                                              :body (utf-8 (write-json (json-object-from-alist
                                                                        (list (cons "id" real))))))
                        real))
               (t outcome)))))))

(defun store-history-address (driver)
  "A client address that no sign-in had before: the model has no budget."
  (let ((number (incf (store-history-attempts driver))))
    (format nil "10.~D.~D.~D" (ldb (byte 8 16) number) (ldb (byte 8 8) number)
            (ldb (byte 8 0) number))))

(defmethod store-history-apply! ((name (eql :sign-in)) driver arguments)
  (destructuring-bind (&key login-name password session new-phc request) arguments
    (let* ((service (store-history-service-for driver password))
           (ticket (reserve-attempt! (koseki-attempt-budget service) (store-history-address driver)
                                     :login-name login-name)))
      (multiple-value-bind (issued credential)
          (sign-in! service ticket login-name
                    (store-history-presented-password
                     driver (store-history-subject-named driver login-name) password)
                    request)
        (store-history-pair-hashes! driver new-phc)
        (cond (issued
               (store-history-pair! driver session (session-id issued))
               (setf (gethash (session-id issued) (store-history-credentials driver)) credential)
               :signed-in)
              (t :authentication-failed))))))

(defun store-history-other-keys ()
  "Verifier keys that do not accept the generation s2."
  (make-verifier-keys :session (make-verifier-key "s9" (credential-secret-of 9))
                      :token (make-verifier-key "t9" (credential-secret-of 8))))

(defmethod store-history-apply! ((name (eql :authenticate)) driver arguments)
  (destructuring-bind (&key session evidence csrf-passes? absolute-ms idle-ms) arguments
    (let* ((id (store-history-real driver session))
           (service (store-history-service driver))
           (own (gethash id (store-history-credentials driver))))
      (multiple-value-bind (outcome found)
          (authenticate-session! (store-history-connection driver)
                                 (if (and own (not (eq :wrong-secret evidence)))
                                     own
                                     (make-credential :session id (credential-secret-of 5)))
                                 :keys (if (eq :unaccepted-key evidence)
                                           (store-history-other-keys)
                                           (koseki-verifier-keys service))
                                 :now (service-now service) :absolute-ms absolute-ms
                                 :idle-ms idle-ms :csrf-passes? csrf-passes?)
        (ecase outcome
          (:pass (list :authenticated
                       :subject (store-history-model driver (session-subject found))
                       :permissions (store-history-permission-texts
                                     (session-permissions found))))
          (:refuse :authentication-failed)
          (:forbid :forbidden))))))

(defmethod store-history-apply! ((name (eql :advance-clock)) driver arguments)
  "ADVANCE-CLOCK! goes forward only, and the model's clock is set back too."
  (destructuring-bind (&key by-ms) arguments
    (incf (fake-clock-now (store-history-clock driver)) by-ms)
    :advanced))

;;; The commands of WP25 and WP26

(defmethod store-history-apply! ((name (eql :rotate-session)) driver arguments)
  (destructuring-bind (&key session subject new-session absolute-ms idle-ms request) arguments
    (let* ((service (store-history-service driver))
           (connection (store-history-connection driver))
           (now (service-now service))
           (credential (%new-session-credential service now))
           (rotated (with-write-transaction (connection)
                      (rotate-session! connection credential
                                       :keys (koseki-verifier-keys service)
                                       :session-id (store-history-real driver session)
                                       :subject (store-history-real driver subject)
                                       :event-id (service-identifier service now)
                                       :request-id request :now now :absolute-ms absolute-ms
                                       :idle-ms idle-ms))))
      (cond (rotated
             (store-history-pair! driver new-session (session-id rotated))
             (setf (gethash (session-id rotated) (store-history-credentials driver)) credential)
             (list :rotated :permissions (store-history-permission-texts
                                          (session-permissions rotated))
                            :issued-at (session-issued-at rotated)))
            (t :authentication-failed)))))

(defmethod store-history-apply! ((name (eql :revoke-session)) driver arguments)
  (destructuring-bind (&key session subject actor absolute-ms idle-ms request) arguments
    (let* ((service (store-history-service driver))
           (connection (store-history-connection driver))
           (now (service-now service)))
      (with-write-transaction (connection)
        (revoke-session! connection (store-history-real driver session)
                         (store-history-real driver subject)
                         :actor (store-history-real driver actor)
                         :event-id (service-identifier service now)
                         :request-id request :now now :absolute-ms absolute-ms
                         :idle-ms idle-ms)))))

(defmethod store-history-apply! ((name (eql :change-password)) driver arguments)
  (destructuring-bind (&key subject session current new-phc absolute-ms idle-ms request) arguments
    (let* ((service (store-history-service-for driver current))
           (real (store-history-real driver subject))
           (login-name (query-value (store-history-connection driver)
                                    "SELECT login_name FROM accounts WHERE subject = ?" real))
           ;; the service BLOCKING refuses the password it is given, so no policy sees this one
           (new (store-history-next-password! driver))
           (ticket (if login-name
                       (reserve-attempt! (koseki-attempt-budget service)
                                         (store-history-address driver) :login-name login-name)
                       (reserve-attempt! (koseki-attempt-budget service)
                                         (store-history-address driver)))))
      (assert (equal (list absolute-ms idle-ms) (multiple-value-list (session-lifetimes service))))
      (let ((outcome (change-password! service ticket
                                       :subject real
                                       :session-id (store-history-real driver session)
                                       :current (store-history-presented-password driver real
                                                                                  current)
                                       :new (make-password new) :request-id request)))
        (store-history-pair-hashes! driver new-phc)
        (ecase outcome
          (:changed (setf (gethash real (store-history-passwords driver)) new)
           :password-changed)
          (:rejected :current-password-rejected)
          (:unauthorized :authentication-failed))))))

(defun store-history-representation (driver account)
  "ACCOUNT, an ACCOUNT of production or NIL, as the model represents one, or NIL."
  (when account
    (destructuring-bind (subject login-name display-name permissions state revision created-at
                         updated-at)
        (store-account-slots account)
      (list :subject (store-history-model driver subject) :login-name login-name
            :display-name display-name
            :permissions (store-history-permission-texts permissions)
            :state state :revision revision :created-at created-at :updated-at updated-at))))

(defmethod store-history-apply! ((name (eql :read-subject)) driver arguments)
  (destructuring-bind (&key subject) arguments
    (let ((found (store-history-representation
                  driver (find-account (store-history-connection driver)
                                       (store-history-real driver subject)))))
      (if found (cons :account found) :account-not-found))))

(defun store-history-production-changes (changes)
  "CHANGES of the model with the permissions as production takes them."
  (alexandria:mappend (lambda (entry)
                        (destructuring-bind (key . value) entry
                          (list key (if (eq :permissions key)
                                        (store-history-permission-keywords value)
                                        value))))
                      (alexandria:plist-alist changes)))

(defmethod store-history-apply! ((name (eql :replace-subject)) driver arguments)
  "The ACCOUNT that production returns must be the one that a reader finds afterwards: the answer to
the client is made of it."
  (destructuring-bind (&key subject expected-revision changes actor request) arguments
    (let* ((service (store-history-service driver))
           (connection (store-history-connection driver))
           (real (store-history-real driver subject))
           (now (service-now service)))
      (multiple-value-bind (outcome account)
          (with-write-transaction (connection)
            (replace-account! connection
                              :subject real
                              :changes (store-history-production-changes changes)
                              :current? (lambda (account)
                                          (= expected-revision
                                             (konbini.service.koseki:account-revision account)))
                              :actor (and actor (store-history-real driver actor))
                              :event-id (service-identifier service now)
                              :request-id request :now now))
        (cond ((not (equal (store-account-slots account)
                           (store-account-slots (find-account connection real))))
               (list outcome :returned-another-account-than-is-stored))
              ((eq :not-found outcome) :account-not-found)
              ((eq :stale outcome) :revision-precondition-failed)
              (t outcome))))))

;;; The commands of WP28 to WP30

(defun store-history-keep! (driver model credential)
  "CREDENTIAL, which production has just stored, is what the model calls MODEL."
  (let ((id (credential-id credential)))
    (store-history-pair! driver model id)
    (setf (gethash id (store-history-credentials driver)) credential)
    (values)))

(defun store-history-presented (driver kind id evidence)
  "The credential of KIND that EVIDENCE, of a command of the model, presents for the model's ID: its own,
or one with its identifier and another secret."
  (let* ((real (store-history-real driver id))
         (own (gethash real (store-history-credentials driver))))
    (if (and own (not (eq :wrong-secret evidence)))
        own
        (make-credential kind real (credential-secret-of 5)))))

(defmethod store-history-apply! ((name (eql :issue-setup-token)) driver arguments)
  (destructuring-bind (&key subject setup-token ttl-ms actor key request) arguments
    (store-history-keyed!
     driver (list actor name subject key) '()
     (lambda (connection now)
       (let* ((service (store-history-service driver))
              (credential (new-credential service :setup-token now))
              (issued (issue-setup-token! connection credential
                                          :keys (koseki-verifier-keys service)
                                          :subject (store-history-real driver subject)
                                          :actor (store-history-real driver actor)
                                          :event-id (service-identifier service now)
                                          :request-id request :now now :ttl-ms ttl-ms)))
         (case issued
           (:not-found :account-not-found)
           (:state-conflict :account-state-conflict)
           (t (store-history-keep! driver setup-token credential)
              (values (list :setup-token-issued
                            :id (store-history-model driver (setup-token-id issued))
                            :subject (store-history-model driver (setup-token-subject issued))
                            :generation (setup-token-generation issued)
                            :issued-at (setup-token-issued-at issued)
                            :expires-at (setup-token-expires-at issued))
                      (not-replayable-response (setup-token-metadata issued))))))))))

(defun store-history-redeem! (driver credential password request)
  "Redeem CREDENTIAL for the text PASSWORD, from a client address that had no attempt before."
  (let ((service (store-history-service driver)))
    (redeem-setup-token! service
                         (reserve-attempt! (koseki-attempt-budget service)
                                           (store-history-address driver))
                         (credential-text credential) (make-password password) request)))

(defmethod store-history-apply! ((name (eql :redeem)) driver arguments)
  "The policy is asked here, as the request's validation does before the redemption. A key that is not
accepted is shown to what looks for the token, since the service has its own keys."
  (destructuring-bind (&key setup-token evidence new-password new-phc request) arguments
    (let* ((service (ecase new-password
                      (:accepted (store-history-service driver))
                      (:blocked (store-history-blocking driver))))
           (connection (store-history-connection driver))
           (credential (store-history-presented driver :setup-token setup-token evidence))
           (new (store-history-next-password! driver)))
      (cond ((password-problem (make-password new) (koseki-blocklist service))
             :password-policy-rejected)
            ((eq :unaccepted-key evidence)
             (if (find-redemption-candidate connection credential (store-history-other-keys)
                                            (service-now service))
                 :found-under-a-key-that-is-not-accepted
                 :authentication-failed))
            ((store-history-redeem! driver credential new request)
             (store-history-pair-hashes! driver new-phc)
             (setf (gethash (query-value connection
                                         "SELECT subject FROM password_setup_tokens WHERE id = ?"
                                         (credential-id credential))
                            (store-history-passwords driver))
                   new)
             :redeemed)
            (t :authentication-failed)))))

(defun store-history-token (driver token)
  "TOKEN, an API-TOKEN of production, as the model shows one."
  (list :id (store-history-model driver (api-token-id token))
        :subject (store-history-model driver (api-token-subject token))
        :label (api-token-label token)
        :permissions (store-history-permission-texts (api-token-permissions token))
        :generation (api-token-generation token) :issued-at (api-token-issued-at token)
        :last-used-at (api-token-last-used-at token) :expires-at (api-token-expires-at token)
        :revoked-at (api-token-revoked-at token)))

(defun store-history-token-made (driver word model credential made)
  "The outcome WORD and the response to store when MADE, what production returned for CREDENTIAL, is an
API-TOKEN, which the model calls MODEL; else the model's word for the refusal that it is."
  (case made
    (:unauthorized :authentication-failed)
    (:limit-reached :api-token-limit-reached)
    (:not-effective :token-not-effective)
    ((:permission-not-held :expiry-not-in-future :not-found) made)
    (t (store-history-keep! driver model credential)
       (values (cons word (store-history-token driver made))
               (not-replayable-response (api-token-metadata made))))))

(defmethod store-history-apply! ((name (eql :create-token)) driver arguments)
  (destructuring-bind (&key token session subject label permissions expires-at maximum absolute-ms
                         idle-ms key request)
      arguments
    (store-history-keyed!
     driver (list subject name nil key) (list label permissions expires-at)
     (lambda (connection now)
       (let* ((service (store-history-service driver))
              (credential (new-credential service :api-token now)))
         (store-history-token-made
          driver :token-created token credential
          (create-api-token! connection credential
                             :keys (koseki-verifier-keys service)
                             :session-id (store-history-real driver session)
                             :subject (store-history-real driver subject) :label label
                             :permissions (store-history-permission-keywords permissions)
                             :expires-at expires-at :maximum maximum
                             :event-id (service-identifier service now) :request-id request
                             :now now :absolute-ms absolute-ms :idle-ms idle-ms)))))))

(defmethod store-history-apply! ((name (eql :rotate-token)) driver arguments)
  (destructuring-bind (&key token new-token session subject absolute-ms idle-ms key request) arguments
    (store-history-keyed!
     driver (list subject name token key) '()
     (lambda (connection now)
       (let* ((service (store-history-service driver))
              (credential (new-credential service :api-token now)))
         (store-history-token-made
          driver :token-rotated new-token credential
          (rotate-api-token! connection credential
                             :id (store-history-real driver token)
                             :keys (koseki-verifier-keys service)
                             :session-id (store-history-real driver session)
                             :subject (store-history-real driver subject)
                             :event-id (service-identifier service now) :request-id request
                             :now now :absolute-ms absolute-ms :idle-ms idle-ms)))))))

(defmethod store-history-apply! ((name (eql :revoke-token)) driver arguments)
  (destructuring-bind (&key token subject actor request) arguments
    (let* ((service (store-history-service driver))
           (connection (store-history-connection driver))
           (now (service-now service)))
      (with-write-transaction (connection)
        (revoke-api-token! connection (store-history-real driver token)
                           (store-history-real driver subject)
                           :actor (store-history-real driver actor)
                           :event-id (service-identifier service now)
                           :request-id request :now now)))))

(defmethod store-history-apply! ((name (eql :authenticate-token)) driver arguments)
  (destructuring-bind (&key token evidence) arguments
    (let ((service (store-history-service driver)))
      (multiple-value-bind (outcome found)
          (authenticate-api-token! (store-history-connection driver)
                                   (store-history-presented driver :api-token token evidence)
                                   :keys (if (eq :unaccepted-key evidence)
                                             (store-history-other-keys)
                                             (koseki-verifier-keys service))
                                   :now (service-now service))
        (ecase outcome
          (:pass (list :token-authenticated
                       :token (store-history-model driver (api-token-id found))
                       :subject (store-history-model driver (api-token-subject found))
                       :permissions (store-history-permission-texts
                                     (api-token-permissions found))))
          (:refuse :authentication-failed))))))

(defun store-history-set-state! (driver target arguments)
  "SET-ACCOUNT-STATE! to TARGET for ARGUMENTS of a command. As for :REPLACE-SUBJECT, the ACCOUNT that is
returned must be the one that a reader finds."
  (destructuring-bind (&key subject expected-revision actor request) arguments
    (let* ((service (store-history-service driver))
           (connection (store-history-connection driver))
           (real (store-history-real driver subject))
           (now (service-now service)))
      (multiple-value-bind (outcome account)
          (with-write-transaction (connection)
            (set-account-state! connection
                                :subject real :target target
                                :current? (lambda (account)
                                            (= expected-revision
                                               (konbini.service.koseki:account-revision account)))
                                :actor (store-history-real driver actor)
                                :event-id (service-identifier service now)
                                :request-id request :now now))
        (cond ((not (equal (store-account-slots account)
                           (store-account-slots (find-account connection real))))
               (list outcome :returned-another-account-than-is-stored))
              ((eq :not-found outcome) :account-not-found)
              ((eq :stale outcome) :revision-precondition-failed)
              (t outcome))))))

(defmethod store-history-apply! ((name (eql :disable-subject)) driver arguments)
  (store-history-set-state! driver :disabled arguments))

(defmethod store-history-apply! ((name (eql :enable-subject)) driver arguments)
  (store-history-set-state! driver :active arguments))

;;; What is observed

(defun store-history-in-model-words (driver row)
  "ROW, a property list of STATE-IN-DATABASE, with the model's identifiers and hashes."
  (alexandria:mappend
   (lambda (entry)
     (destructuring-bind (key . value) entry
       (list key
             (case key
               ((:id :subject :resource :actor :caller :target :about) (store-history-model driver value))
               (:password (and value
                               (list (gethash (first value) (store-history-phcs driver) (first value))
                                     (second value))))
               (t value)))))
   (alexandria:plist-alist row)))

(defun store-history-observed (driver)
  "The whole database as PROJECTION shows the model."
  (destructuring-bind (&key accounts sessions setup-tokens api-tokens records events)
      (state-in-database (store-history-connection driver))
    (flet ((words (rows) (mapcar (lambda (row) (store-history-in-model-words driver row)) rows))
           (sorted (rows key) (sort rows #'string< :key (lambda (row) (getf row key)))))
      (append (list :accounts (sorted (words accounts) :subject)
                    :sessions (sorted (words sessions) :id)
                    :setup-tokens (sorted (words setup-tokens) :id)
                    :api-tokens (sorted (words api-tokens) :id)
                    :records (sort (words records) #'string< :key #'history-record-order)
                    :events (words events))
              ;; The model's events have no identifier, so the replay can say only this of them:
              ;; each has one of its own. A key that the model lacks is a mismatch.
              (let ((shared (query-value
                             (store-history-connection driver)
                             "SELECT count(*) FROM audit_events AS e WHERE e.id IS e.resource OR (SELECT count(*) FROM audit_events WHERE id = e.id) <> 1")))
                (and (plusp shared) (list :events-without-own-id shared)))))))

(defun store-history-replay! (driver history)
  "The number of steps of HISTORY, each of which left the store as the model is; else
HISTORY-MISMATCH."
  (store-history-reset! driver)
  (replay-history! history
                   (lambda (command)
                     (let ((outcome (store-history-apply! (first command) driver (rest command))))
                       (push (list (first command) (if (consp outcome) (first outcome) outcome))
                             (store-history-outcomes driver))
                       outcome))
                   (lambda () (store-history-observed driver))))

;;; The property

(defun store-history-at-least (minimum keys cases)
  "Each of CASES is among KEYS at least MINIMUM times."
  (let ((tally (history-tally keys)))
    (dolist (case cases)
      (true (<= minimum (funcall tally case)) "~S came ~D times, not ~D" case (funcall tally case)
            minimum))))

(defun store-history-check (driver commands cases &optional (length +store-history-length+))
  "Assert that CASES histories of COMMANDS leave the store of DRIVER as they leave the model. Those
histories, the ones of the shrinking too."
  (let ((histories '()))
    (true (check-property
           "a history leaves the real store as it leaves the model, and sound"
           (gen-history commands length)
           (lambda (history)
             (push history histories)
             (and (= (length history) (store-history-replay! driver history))
                  (equal (if (no-active-admin? (history-end history)) '("no-active-admin") '())
                         (mapcar #'finding-name
                                 (verify-invariants (store-history-path driver))))))
           :cases cases))
    histories))

(define-test the-store-is-what-the-model-is-after-every-command
  (call-with-store-history
   (lambda (driver)
     (let ((histories (store-history-check driver *store-history-commands* 500)))
       ;; what production answered, not what the model did
       (let ((outcomes (store-history-outcomes driver))
             (steps (alexandria:mappend #'history-trail histories)))
         (is = (length steps) (length outcomes))
         (store-history-at-least
          100 outcomes
          '((:create-admin :created) (:create-admin :login-name-conflict) (:sign-in :signed-in)
            (:sign-in :authentication-failed) (:authenticate :authenticated)
            (:authenticate :authentication-failed) (:advance-clock :advanced)))
         (store-history-at-least
          40 outcomes '((:provision-subject :created) (:provision-subject :login-name-conflict)
                        (:authenticate :forbidden)))
         (flet ((of (name) (remove name steps :key #'caar :test-not #'eq)))
           (store-history-at-least
            30 (mapcar #'history-sign-in-case (of :sign-in))
            '(:pwd-02 :pwd-03 :unknown-name :no-password :wrong :right-and-blocked))
           (store-history-at-least
            5 (alexandria:mappend #'history-session-cases (of :authenticate))
            '(:absent :wrong-secret :unaccepted-key :revoked :idle-ends :idle-almost
              :absolute-ends :absolute-almost :not-yet-touched :just-touched
              :clock-set-back))))))))

;;; The commands of WP25 and WP26, each by a history of its own

(defparameter *store-history-uuids*
  (let ((source (make-random-source 11)))
    (coerce (mapcar (lambda (number) (declare (ignore number)) (funcall (gen-uuid) source))
                    (alexandria:iota 12))
            'simple-vector))
  "The model's identifiers in the histories below.")

(defun store-history-example (&rest commands)
  "A history in which two administrators, 0 \"ren\" and 1 \"sora\", sign in, with the sessions 2 and
3, and COMMANDS follow. A number after :SUBJECT, :SESSION, :NEW-SESSION, :SETUP-TOKEN, :TOKEN, :NEW-TOKEN
or :ACTOR is an identifier, and what a command lacks is added: the subject and actor 0, its session 2,
the right password and the default lifetimes; and for a token the number 5, the maximum 2 and no key."
  (let ((defaults '((:rotate-session :session 2 :subject 0 :new-session 4)
                    (:revoke-session :session 2 :subject 0 :actor 0)
                    (:change-password :session 2 :subject 0 :current :right)
                    (:replace-subject :subject 0 :expected-revision 1 :changes () :actor 0)
                    (:read-subject :subject 0)
                    (:authenticate :session 2 :evidence :right :csrf-passes? t)
                    (:sign-in :password :right)
                    (:provision-subject :actor 0 :display-name "One" :permissions ())
                    (:issue-setup-token :setup-token 5 :subject 1 :actor 0 :ttl-ms 60000)
                    (:redeem :setup-token 5 :evidence :right :new-password :accepted)
                    (:create-token :token 5 :session 2 :subject 0 :permissions ("admin") :maximum 2)
                    (:rotate-token :token 5 :new-token 6 :session 2 :subject 0)
                    (:revoke-token :token 5 :subject 0 :actor 0)
                    (:authenticate-token :token 5 :evidence :right)
                    (:disable-subject :subject 0 :expected-revision 1 :actor 1)
                    (:enable-subject :subject 0 :expected-revision 2 :actor 1)
                    (:create-admin) (:advance-clock)))
        (request (svref *store-history-uuids* 11)))
    (flet ((full (command)
             (destructuring-bind (name &rest given) command
               (let ((arguments
                                ;; the first of two is taken, by the model and by the driver
                                (append given (rest (assoc name defaults)))))
                 (cons name
                       (append
                        (alexandria:mappend
                         (lambda (entry)
                           (destructuring-bind (key . value) entry
                             (list key (if (and (integerp value)
                                                (member key '(:subject :session :new-session
                                                              :setup-token :token :new-token
                                                              :actor)))
                                           (svref *store-history-uuids* value)
                                           value))))
                         (alexandria:plist-alist arguments))
                        (when (member name '(:rotate-session :revoke-session :change-password
                                             :authenticate :create-token :rotate-token))
                          '(:absolute-ms 2592000000 :idle-ms 604800000))
                        (when (member name '(:sign-in :change-password :redeem))
                          (list :new-phc (history-phc 9)))
                        (unless (member name '(:create-admin :read-subject :authenticate
                                               :authenticate-token :advance-clock))
                          (list :request request))))))))
      (mapcar #'full
              (append `((:create-admin :subject 0 :login-name "ren" :phc ,(history-phc 1))
                        (:create-admin :subject 1 :login-name "sora" :phc ,(history-phc 2))
                        (:sign-in :login-name "ren" :session 2)
                        (:sign-in :login-name "sora" :session 3))
                      commands)))))

(defun store-history-outcomes-of (outcomes history)
  "Assert that HISTORY leaves the store as it leaves the model, and that its last commands, as many
as OUTCOMES, ended so, in the word of each."
  (call-with-store-history
   (lambda (driver)
     (is = (length history) (store-history-replay! driver history))
     (is equal outcomes
         (reverse (mapcar #'second (subseq (store-history-outcomes driver)
                                           0 (min (length outcomes)
                                                  (length (store-history-outcomes driver)))))))
     (is equal '() (mapcar #'finding-name (verify-invariants (store-history-path driver)))))))

(define-test the-store-rotates-a-session-as-the-model-does
  (store-history-outcomes-of
   '(:rotated :authentication-failed :authentication-failed :authenticated :rotated
     :authentication-failed)
   (store-history-example '(:advance-clock :by-ms 70000)
                          '(:rotate-session)
                          ;; the replaced session, used again
                          '(:authenticate) '(:rotate-session :new-session 5)
                          '(:authenticate :session 4)
                          '(:rotate-session :session 4 :new-session 6)
                          '(:rotate-session :session 3 :new-session 7))))

(define-test the-store-revokes-a-session-as-the-model-does
  (store-history-outcomes-of
   '(:not-found :not-found :revoked :unchanged :authentication-failed :authenticated)
   (store-history-example '(:revoke-session :session 8) '(:revoke-session :session 3)
                          '(:revoke-session :actor 1) '(:revoke-session)
                          '(:authenticate) '(:authenticate :session 3))))

(define-test the-store-changes-a-password-as-the-model-does
  (store-history-outcomes-of
   '(:current-password-rejected :current-password-rejected :authentication-failed
     :password-changed :authentication-failed :authentication-failed :signed-in :authenticated)
   (store-history-example '(:change-password :current :wrong)
                          '(:change-password :current :right-and-blocked)
                          '(:change-password :session 3)
                          '(:change-password) '(:change-password) '(:authenticate)
                          '(:sign-in :login-name "ren" :session 5)
                          '(:authenticate :session 5))))

(define-test the-store-reads-an-account-as-the-model-does
  (store-history-outcomes-of '(:account :account-not-found)
                             (store-history-example '(:read-subject)
                                                    '(:read-subject :subject 8))))

(define-test the-store-replaces-an-account-as-the-model-does
  (store-history-outcomes-of
   '(:account-not-found :revision-precondition-failed :unchanged :login-name-conflict :updated
     :revision-precondition-failed :updated :last-admin :login-name-conflict :signed-in)
   (store-history-example
    '(:replace-subject :subject 8)
    '(:replace-subject :expected-revision 2 :changes (:display-name "One"))
    '(:replace-subject :changes (:login-name "ren" :permissions ("admin")))
    '(:replace-subject :changes (:login-name "sora"))
    '(:replace-subject :changes (:login-name "aoi" :display-name "One"))
    '(:replace-subject :changes (:display-name "Two"))
    ;; each takes admin from the other; the second is the last
    '(:replace-subject :subject 1 :changes (:permissions ()))
    '(:replace-subject :expected-revision 2 :changes (:permissions ()) :actor 1)
    '(:replace-subject :expected-revision 2 :changes (:login-name "sora" :permissions ()))
    '(:sign-in :login-name "aoi" :session 5))))

(define-test the-store-is-what-the-model-is-with-the-commands-of-an-owner
  (call-with-store-history
   (lambda (driver)
     (let* ((histories (store-history-check driver *store-history-owner-commands* 800))
            (outcomes (store-history-outcomes driver))
            (steps (alexandria:mappend #'history-trail histories)))
       (store-history-at-least
        30 outcomes
        '((:rotate-session :rotated) (:rotate-session :authentication-failed)
          (:revoke-session :revoked) (:revoke-session :unchanged) (:revoke-session :not-found)
          (:change-password :password-changed) (:change-password :current-password-rejected)
          (:change-password :authentication-failed)
          (:read-subject :account)
          (:replace-subject :updated) (:replace-subject :unchanged)
          (:replace-subject :last-admin) (:replace-subject :revision-precondition-failed)
          (:replace-subject :account-not-found)))
       (store-history-at-least 10 outcomes '((:read-subject :account-not-found)
                                             (:replace-subject :login-name-conflict)))
       (store-history-at-least
        5 (alexandria:mappend #'history-owner-cases
                              (remove-if-not (lambda (step)
                                               (member (caar step)
                                                       '(:rotate-session :revoke-session
                                                         :change-password)))
                                             steps))
        '((:rotate-session :absolute-ended) (:rotate-session :idle-ended)
          (:rotate-session :foreign) (:rotate-session :used-since)
          (:revoke-session :idle-ended) (:revoke-session :foreign)
          (:change-password :idle-ended) (:change-password :foreign)
          (:change-password :right-and-blocked)))
       (true (<= 5 (history-mutual-demotions steps)))))))

;;; The commands of WP28 to WP30

(define-test the-store-issues-and-redeems-a-setup-token-as-the-model-does
  (store-history-outcomes-of
   '(:account-not-found :setup-token-issued :setup-token-issued :authentication-failed
     :authentication-failed :authentication-failed :password-policy-rejected :redeemed
     :authentication-failed :authentication-failed :signed-in)
   (store-history-example
    '(:issue-setup-token :subject 8)
    '(:issue-setup-token) '(:issue-setup-token :setup-token 6)
    ;; the older token, another secret, and a key that is not accepted
    '(:redeem) '(:redeem :setup-token 6 :evidence :wrong-secret)
    '(:redeem :setup-token 6 :evidence :unaccepted-key)
    '(:redeem :setup-token 6 :new-password :blocked) '(:redeem :setup-token 6)
    ;; once, and the sessions of before have ended
    '(:redeem :setup-token 6) '(:authenticate :session 3)
    '(:sign-in :login-name "sora" :session 7))))

(define-test the-store-gives-a-first-password-as-the-model-does
  (store-history-outcomes-of
   '(:created :authentication-failed :setup-token-issued :advanced :redeemed :signed-in
     :setup-token-issued :advanced :authentication-failed)
   (store-history-example
    '(:provision-subject :subject 4 :login-name "aoi") '(:sign-in :login-name "aoi" :session 7)
    '(:issue-setup-token :subject 4)
    ;; one millisecond before the expiry, and at it
    '(:advance-clock :by-ms 59999) '(:redeem) '(:sign-in :login-name "aoi" :session 7)
    '(:issue-setup-token :subject 4 :setup-token 6)
    '(:advance-clock :by-ms 60000) '(:redeem :setup-token 6))))

(define-test the-store-creates-and-uses-an-api-token-as-the-model-does
  (store-history-outcomes-of
   '(:authentication-failed :token-created :expiry-not-in-future
     :token-created :api-token-limit-reached :token-authenticated :advanced
     :authentication-failed :token-authenticated :token-created :authentication-failed
     :authentication-failed :updated :token-authenticated :permission-not-held)
   (store-history-example
    '(:create-token :session 3) '(:create-token :label "laptop")
    `(:create-token :token 6 :expires-at ,+history-start-ms+)
    `(:create-token :token 6 :expires-at ,(+ +history-start-ms+ 60001))
    '(:create-token :token 7) '(:authenticate-token) '(:advance-clock :by-ms 60001)
    ;; the token 6 has expired, which makes room, and the token 5 is touched
    '(:authenticate-token :token 6) '(:authenticate-token) '(:create-token :token 7)
    '(:authenticate-token :evidence :wrong-secret) '(:authenticate-token :evidence :unaccepted-key)
    ;; the grant stays, and gives nothing any more
    '(:replace-subject :changes (:permissions ())) '(:authenticate-token)
    '(:create-token :token 8))))

(define-test the-store-rotates-and-revokes-an-api-token-as-the-model-does
  (store-history-outcomes-of
   '(:token-created :not-found :authentication-failed :token-rotated :token-not-effective
     :authentication-failed :token-authenticated :not-found :unchanged :revoked :unchanged
     :authentication-failed)
   (store-history-example
    `(:create-token :label "laptop" :expires-at ,(+ +history-start-ms+ 60001))
    '(:rotate-token :subject 1 :session 3) '(:rotate-token :session 3)
    '(:rotate-token) '(:rotate-token :new-token 7) '(:authenticate-token)
    '(:authenticate-token :token 6) '(:revoke-token :token 6 :subject 1) '(:revoke-token)
    '(:revoke-token :token 6 :actor 1) '(:revoke-token :token 6)
    '(:authenticate-token :token 6))))

(define-test the-store-disables-and-enables-an-account-as-the-model-does
  ;; FL-KOS-LIFE-01: what was good before is tried while the account is disabled and afterwards
  (store-history-outcomes-of
   '(:token-created :setup-token-issued :account-not-found :revision-precondition-failed :disabled
     :unchanged :last-admin :authentication-failed :authentication-failed :authentication-failed
     :authentication-failed :authentication-failed :account-state-conflict :enabled :unchanged
     :authentication-failed :authentication-failed :authentication-failed :signed-in
     :token-created :token-authenticated)
   (store-history-example
    '(:create-token) '(:issue-setup-token :subject 0 :actor 1 :setup-token 7)
    '(:disable-subject :subject 8) '(:disable-subject :expected-revision 2) '(:disable-subject)
    '(:disable-subject :expected-revision 2) '(:disable-subject :subject 1 :actor 0)
    '(:authenticate) '(:authenticate-token) '(:redeem :setup-token 7)
    '(:sign-in :login-name "ren" :session 8)
    ;; the account is asked for before the password: a wrong one is not said to be wrong
    '(:change-password :current :wrong)
    '(:issue-setup-token :subject 0 :actor 1 :setup-token 8)
    '(:enable-subject) '(:enable-subject :expected-revision 3)
    '(:authenticate) '(:authenticate-token) '(:redeem :setup-token 7)
    '(:sign-in :login-name "ren" :session 9) '(:create-token :session 9 :token 6)
    '(:authenticate-token :token 6))))

(define-test the-store-replays-a-keyed-command-as-the-model-does
  (store-history-outcomes-of
   '(:created :replayed :idempotency-key-reused :login-name-conflict
     :setup-token-issued :credential-secret-not-replayable
     :token-created :credential-secret-not-replayable :idempotency-key-reused
     :token-rotated :credential-secret-not-replayable
     :advanced :token-not-effective :setup-token-issued)
   (store-history-example
    '(:provision-subject :subject 4 :login-name "aoi" :key "k-1")
    '(:provision-subject :subject 8 :login-name "aoi" :key "k-1")
    '(:provision-subject :subject 8 :login-name "ren" :key "k-1")
    '(:provision-subject :subject 8 :login-name "aoi" :key "k-2")
    '(:issue-setup-token :key "k-1") '(:issue-setup-token :key "k-1" :setup-token 8)
    '(:create-token :key "k-1" :token 6) '(:create-token :key "k-1" :token 8)
    '(:create-token :key "k-1" :token 8 :label "laptop")
    '(:rotate-token :key "k-1" :token 6 :new-token 7) '(:rotate-token :key "k-1" :token 6 :new-token 8)
    ;; outside the window the key is a new one
    '(:advance-clock :by-ms 86400000) '(:rotate-token :key "k-1" :token 6 :new-token 8)
    '(:issue-setup-token :key "k-1" :setup-token 9))))

(define-test the-store-is-what-the-model-is-with-every-command
  (call-with-store-history
   (lambda (driver)
     (let* ((histories (store-history-check driver *store-history-token-commands* 500
                                            +store-history-token-length+))
            (outcomes (store-history-outcomes driver))
            (steps (alexandria:mappend #'history-trail histories)))
       (store-history-at-least
        30 outcomes
        '((:provision-subject :created) (:issue-setup-token :setup-token-issued)
          (:issue-setup-token :account-not-found) (:issue-setup-token :account-state-conflict)
          (:redeem :redeemed) (:redeem :authentication-failed) (:redeem :password-policy-rejected)
          (:create-token :token-created) (:create-token :authentication-failed)
          (:create-token :expiry-not-in-future)
          (:rotate-token :token-rotated) (:rotate-token :authentication-failed)
          (:rotate-token :token-not-effective) (:rotate-token :not-found)
          (:revoke-token :revoked) (:revoke-token :unchanged) (:revoke-token :not-found)
          (:authenticate-token :token-authenticated) (:authenticate-token :authentication-failed)
          (:disable-subject :disabled) (:disable-subject :last-admin)
          (:enable-subject :enabled) (:enable-subject :unchanged)))
       (store-history-at-least
        10 outcomes '((:create-token :api-token-limit-reached) (:disable-subject :unchanged)))
       (store-history-at-least
        3 outcomes '((:provision-subject :replayed) (:provision-subject :idempotency-key-reused)
                     (:issue-setup-token :credential-secret-not-replayable)
                     (:create-token :credential-secret-not-replayable)
                     (:create-token :idempotency-key-reused) (:create-token :permission-not-held)
                     (:rotate-token :credential-secret-not-replayable)))
       (store-history-at-least 20 (mapcar #'history-redemption-kind steps) '(:first :another))
       (store-history-at-least
        5 (history-ended-by-disabling steps)
        (alexandria:map-product #'list '(:authenticate :authenticate-token :redeem)
                                '(:disabled :active)))
       (true (<= 5 (count-if #'history-cut-grant? steps)))
       (true (<= 5 (history-expired-keys steps)))))))

;;; The driver can fail

(defun store-history-call-changed (name change function)
  "Call FUNCTION while the function NAME answers what CHANGE, a function of the real one and its
arguments, does."
  (sb-int:encapsulate name 'store-history-change change)
  (unwind-protect (funcall function)
    (sb-int:unencapsulate name 'store-history-change)))

(defun store-history-first-mismatch (driver commands length)
  "The HISTORY-MISMATCH of the first of 400 histories of up to LENGTH of COMMANDS that has one, or NIL."
  (let ((source (make-random-source 1))
        (generator (gen-history commands length)))
    (some (lambda (number)
            (declare (ignore number))
            (handler-case (progn (store-history-replay! driver (funcall generator source)) nil)
              (history-mismatch (condition) condition)))
          (alexandria:iota 400))))

(defun store-history-trigger (text)
  "The fault that the trigger TEXT makes."
  (lambda (driver function)
    (execute! (store-history-connection driver) (concatenate 'string "CREATE TRIGGER fault " text))
    (funcall function)))

(defun store-history-changed (name change)
  "The fault of STORE-HISTORY-CALL-CHANGED."
  (lambda (driver function)
    (declare (ignore driver))
    (store-history-call-changed name change function)))

(defparameter *store-history-faults*
  (flet ((trigger (text) (store-history-trigger text))
         (changed (name change) (store-history-changed name change)))
    (list
     (cons "a session that moves its account's revision"
           (trigger "AFTER INSERT ON sessions BEGIN UPDATE accounts SET revision = revision + 1 WHERE subject = new.subject; END"))
     (cons "a rehash without its event"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'password_rehashed' BEGIN DELETE FROM audit_events WHERE id = new.id; END"))
     (cons "an event of another actor"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'session_issued' BEGIN UPDATE audit_events SET actor = NULL WHERE id = new.id; END"))
     (cons "an event that takes its session's identifier"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'session_issued' BEGIN UPDATE audit_events SET id = new.resource WHERE id = new.id; END"))
     (cons "an expiry that is not judged"
           (changed 'session-effective? (lambda (next &rest arguments)
                                          (declare (ignore next arguments))
                                          t)))
     (cons "a touch one millisecond early"
           (changed 'touch-due? (lambda (next last-used-at now)
                                  (funcall next last-used-at (1+ now)))))
     (cons "a policy that is not asked"
           (changed 'password-problem (constantly nil)))
     (cons "a hash that is never replaced"
           (changed 'phc-standing (lambda (next phc)
                                    (declare (ignore next phc))
                                    :current)))
     (cons "a permission that is lost"
           (trigger "AFTER INSERT ON account_permissions BEGIN DELETE FROM account_permissions WHERE subject = new.subject; END"))))
  "Defects of a store, each a name and a function that calls another while the defect is there.")

(defun store-history-finds (faults commands &optional (length +store-history-length+))
  "Assert that a replay of COMMANDS finds each of FAULTS."
  (dolist (fault faults)
    (call-with-store-history
     (lambda (driver)
       (funcall (cdr fault) driver
                (lambda ()
                  (true (store-history-first-mismatch driver commands length) "~A was not found"
                        (car fault))))))))

(define-test the-replay-over-the-store-finds-each-defect-planted-in-it
  ;; WATCHED: the driver that compares nothing
  (store-history-finds *store-history-faults* *store-history-commands*))

(defparameter *store-history-owner-faults*
  (flet ((trigger (text) (store-history-trigger text))
         (changed (name change) (store-history-changed name change)))
    (list
     (cons "a rotation that sets the issue time from the clock"
           (trigger "AFTER INSERT ON sessions WHEN new.issued_at_ms <> new.last_used_at_ms BEGIN UPDATE sessions SET issued_at_ms = last_used_at_ms WHERE id = new.id; END"))
     (cons "a rotation without its event"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'session_rotated' BEGIN DELETE FROM audit_events WHERE id = new.id; END"))
     (cons "a revocation by nobody"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'session_revoked' BEGIN UPDATE audit_events SET actor = NULL WHERE id = new.id; END"))
     (cons "a changed password that ends no session"
           (changed 'revoke-sessions! (constantly 0)))
     (cons "a changed password that moves the account's revision"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'password_changed' BEGIN UPDATE accounts SET revision = revision + 1 WHERE subject = new.subject; END"))
     (cons "a replacement that does not move the revision"
           (trigger "AFTER UPDATE OF revision ON accounts BEGIN UPDATE accounts SET revision = old.revision WHERE subject = new.subject; END"))
     (cons "a precondition that is not judged"
           (changed 'judge-replacement (lambda (next &rest arguments)
                                         (apply next :current? t arguments))))
     (cons "a guard that counts an administrator too many"
           (changed 'other-counted-administrators (lambda (next &rest arguments)
                                                    (1+ (apply next arguments)))))))
  "Defects of the commands of WP25 and WP26, as *STORE-HISTORY-FAULTS*. Those by a name are of
functions that the docstrings of the product say are called.")

(define-test the-replay-of-an-owners-commands-finds-each-defect-planted-in-it
  (store-history-finds *store-history-owner-faults* *store-history-owner-commands*))

(defparameter *store-history-token-faults*
  (flet ((trigger (text) (store-history-trigger text))
         (changed (name change) (store-history-changed name change)))
    (list
     (cons "a disabling that leaves the sessions" (changed 'revoke-sessions! (constantly 0)))
     (cons "a disabling that leaves the API tokens" (changed 'revoke-api-tokens! (constantly 0)))
     ;; without the index of 0005, which would refuse the second token before the replay could
     ;; compare
     (cons "a disabling and an issue that leave the setup tokens"
           (lambda (driver function)
             (execute! (store-history-connection driver)
                       "DROP INDEX password_setup_tokens_one_active")
             (funcall (changed 'revoke-setup-tokens! (constantly 0)) driver function)))
     (cons "a disabling without its event"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'account_disabled' BEGIN DELETE FROM audit_events WHERE id = new.id; END"))
     (cons "an enabling that brings the API tokens back"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'account_enabled' BEGIN UPDATE api_tokens SET revoked_at_ms = NULL WHERE subject = new.subject; END"))
     (cons "an enabling that brings the sessions back"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'account_enabled' BEGIN UPDATE sessions SET revoked_at_ms = NULL WHERE subject = new.subject; END"))
     ;; what the replay did not find while no account was ever disabled
     (cons "a password change that does not ask for the account's state"
           (changed 'find-password-candidate
                    (lambda (next connection subject)
                      (let ((found (funcall next connection subject)))
                        (and found
                             (make-sign-in-candidate :subject (candidate-subject found)
                                                     :phc (candidate-phc found)
                                                     :version (candidate-version found)))))))
     (cons "a setup token that is not consumed"
           (trigger "AFTER UPDATE OF consumed_at_ms ON password_setup_tokens BEGIN UPDATE password_setup_tokens SET consumed_at_ms = NULL WHERE id = new.id; END"))
     (cons "a redemption with an actor"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'password_changed' AND new.resource IS NOT NULL BEGIN UPDATE audit_events SET actor = subject WHERE id = new.id; END"))
     (cons "a grant that is not cut to the membership"
           (changed 'effective-permissions (lambda (next grant membership)
                                             (declare (ignore next membership))
                                             grant)))
     (cons "a token that forgets its expiry"
           (trigger "AFTER INSERT ON api_tokens BEGIN UPDATE api_tokens SET expires_at_ms = NULL WHERE id = new.id; END"))
     (cons "a rotated token that keeps its predecessor"
           (trigger "AFTER UPDATE OF revoked_at_ms ON api_tokens BEGIN UPDATE api_tokens SET revoked_at_ms = NULL WHERE id = new.id; END"))
     (cons "a rotation's event of the replaced token"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'api_token_rotated' BEGIN UPDATE audit_events SET resource = (SELECT max(id) FROM api_tokens WHERE id < new.resource) WHERE id = new.id; END"))
     (cons "a last use that is not written"
           (trigger "AFTER UPDATE OF last_used_at_ms ON api_tokens BEGIN UPDATE api_tokens SET last_used_at_ms = old.last_used_at_ms WHERE id = new.id; END"))
     (cons "a keyed success without its record"
           (trigger "AFTER INSERT ON idempotency_records BEGIN DELETE FROM idempotency_records WHERE idempotency_key = new.idempotency_key; END"))
     (cons "a created account that its record does not name"
           (trigger "AFTER INSERT ON idempotency_record_subjects BEGIN DELETE FROM idempotency_record_subjects WHERE about_subject = new.about_subject; END"))))
  "Defects of the commands of WP28 to WP30, as *STORE-HISTORY-OWNER-FAULTS*.")

(define-test the-replay-of-every-command-finds-each-defect-planted-in-it
  (store-history-finds *store-history-token-faults* *store-history-token-commands*
                       +store-history-token-length+))
