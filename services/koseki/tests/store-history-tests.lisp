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
  "Those and the commands of WP28 to WP30: all but maintenance, a start and the reading of the events,
which *HISTORY-MAINTENANCE-COMMANDS* has besides. A package that builds another adds it here or there,
with a method of STORE-HISTORY-APPLY!.")

(defconstant +store-history-length+ 40 "The most commands of a history without tokens.")

(defconstant +store-history-token-length+ 100 "The most commands of a history with tokens.")

(defun store-history-password (number)
  "The password of the account NUMBER of a history: no canary, since a mismatch may be printed."
  (format nil "the password of number ~D" number))

(defun store-history-blocklist ()
  "A blocklist that holds the password of every account a history can have."
  (format nil "~{~A~%~}" (mapcar #'store-history-password
                                 (alexandria:iota +store-history-token-length+ :start 1))))

;;; The verifier keys

(defun store-history-key-octets (key)
  "The 32 octets of KEY, a key of the model."
  (sha-256 (utf-8 key)))

(defun store-history-key-settings (purpose keys)
  "The settings that give KEYS of the model, the current one and at most one before it, to PURPOSE."
  (alexandria:mappend
   (lambda (key end)
     (flet ((name (word) (format nil "~(~A~)-verifier-~A~A" purpose end word)))
       (list (cons (name "key-label") (history-label key))
             (cons (name "key-ref") (secret (map 'string #'code-char
                                            (hex-text (store-history-key-octets key) nil)))))))
   keys '("" "previous-")))

(defun store-history-digest-table ()
  "What production stores of each key of a history: a table by the key and the purpose."
  (let ((digests (make-hash-table :test 'equal)))
    (dolist (key *history-keys* digests)
      (dolist (purpose '(:session :token))
        (setf (gethash (list key purpose) digests)
              (generation-digest (make-verifier-key (history-label key)
                                                    (store-history-key-octets key))
                                 purpose))))))

(defstruct (store-history (:copier nil))
  "The driver: services on one database, the CONNECTION it reads and presents sessions with, and what
it keeps of the history that runs. SERVICE signs in, BLOCKING does so with every password on its
blocklist, and COMMAND, which is never started, is the operator command's, with its log in RECORDER.
CLOCK is the wall clock of all three. MODEL-IDS and REAL-IDS map the identifiers of accounts,
sessions and tokens, PHCS each stored hash to the model's. PASSWORDS is by the real subject, since a login name
moves, and CREDENTIALS by the real identifier of the session or token. ENROLLED counts the passwords of the history
that runs. OUTCOMES are of every history, the latest first. SERVICE writes its log to NOTICES; FIRST-KEYS
are the verifier keys with which every history begins, and DIGESTS the stored digest of each key and
purpose. ARCHIVES is a connection to the database of the participant, and the rest is what the process that
runs the deletion worker knows: its GENERATION, a number, and HELD, NIL or the operation and the token of its
lease; TOKENS has the model's number of each token. Its slots change, which is the point of the type."
  (path "" :read-only t)
  (connection nil :read-only t)
  (service nil :read-only t)
  (blocking nil :read-only t)
  (command nil :read-only t)
  (fake nil :read-only t)
  (recorder nil :read-only t)
  (notices nil :read-only t)
  (clock nil :read-only t)
  (first-keys nil :read-only t)
  (digests (store-history-digest-table) :read-only t)
  (model-ids (make-hash-table :test 'equal) :read-only t)
  (real-ids (make-hash-table :test 'equal) :read-only t)
  (phcs (make-hash-table :test 'equal) :read-only t)
  (passwords (make-hash-table :test 'equal) :read-only t)
  (credentials (make-hash-table :test 'equal) :read-only t)
  (archives nil :read-only t)
  (tokens (make-hash-table :test 'equal) :read-only t)
  (generation 1)
  (held nil)
  (enrolled 0)
  (attempts 0)
  (outcomes '()))

(defun store-history-archives-registry ()
  "The history of the participant's database: what konbini.lib.deletion has in it and nothing else."
  (let ((statements (konbini.lib.sqlite:migration-fragment-statements
                     (konbini.lib.deletion:deletion-receipt-fragment) 1)))
    (make-registry "archives"
                   (list (make-migration "0001-receipts" statements
                                         (compute-migration-digest "0001-receipts" statements))))))

(defun call-with-store-history (function)
  "Call FUNCTION with a STORE-HISTORY over a new database."
  (with-database (path)
    (let* ((fake (make-fake-argon2))
           (recorder (make-log-recorder))
           (notices (make-log-recorder))
           (first-keys (append (store-history-key-settings :session '("s2"))
                               (store-history-key-settings :token '("t2"))))
           (clock (make-fake-clock +history-start-ms+))
           (ledgers (list (make-handle-ledger) (make-handle-ledger)))
           (opening (lambda (open) (declare (ignore open)) (fake-argon2-value fake)))
           (archives (concatenate 'string path "-archives")))
      (uiop:delete-file-if-exists archives)
      (migrate! archives (store-history-archives-registry))
      (flet ((service (seed &rest settings)
               (service-of (slice-for path :settings (append settings first-keys))
                           :random-octets (make-fake-entropy seed)
                           :wall-clock (clock-function clock)
                           :deletion-participants '("archives")
                           :log-event (ecase seed
                                        (1 (recorder-function notices))
                                        (2 (constantly nil))
                                        (3 (recorder-function recorder))))))
        (let ((service (service 1))
              (blocking (service 2 (cons "password-blocklist-ref"
                                         (secret (store-history-blocklist))))))
          (unwind-protect
               (progn
                 (mapc (lambda (service ledger)
                         (start! service (open-context) ledger :opening opening)
                         ;; its workers recover leases whatever the claim gate is: the one worker of a
                         ;; history is the driver
                         (konbini.lib.lifecycle:stop-supervisor!
                          (konbini.service.koseki::%supervisor service) (open-context)))
                       (list service blocking) ledgers)
                 (with-connection (connection path)
                   (with-connection (archives archives)
                     (call-with-opening
                      opening
                      (lambda ()
                        (funcall function
                                 (make-store-history :path path :connection connection
                                                     :archives archives
                                                     :service service :blocking blocking
                                                     :command (service 3) :fake fake
                                                     :recorder recorder :notices notices
                                                     :first-keys (koseki-verifier-keys service)
                                                     :clock clock)))))))
            (mapc #'stop-and-release! (list service blocking) ledgers)))))))

(defun store-history-accept! (driver keys)
  "The services of DRIVER accept KEYS, a VERIFIER-KEYS, from now on, as those of a new process would."
  (dolist (service (list (store-history-service driver) (store-history-blocking driver)) (values))
    (setf (slot-value service 'konbini.service.koseki::verifier-keys) keys)))

(defun store-history-reset! (driver)
  "Make DRIVER's database empty, and its clock and its keys the model's at the start of a history. No
generation is stored: a start with which a history begins is the first."
  (store-history-accept! driver (store-history-first-keys driver))
  (with-write-transaction ((store-history-connection driver))
    (dolist (table *history-tables*)
      (execute! (store-history-connection driver) (format nil "DELETE FROM ~A" table))))
  (mapc #'clrhash (list (store-history-model-ids driver) (store-history-real-ids driver)
                        (store-history-phcs driver) (store-history-passwords driver)
                        (store-history-credentials driver) (store-history-tokens driver)))
  (execute! (store-history-archives driver) "DELETE FROM deletion_receipts")
  (setf (store-history-generation driver) 1
        (store-history-held driver) nil)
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
        ((201 202) (list :replayed (model-id body)))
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
    (let* ((connection (store-history-connection driver))
           (real (store-history-real driver subject))
           (found (store-history-representation driver (find-account connection real)))
           (deleted-at (values (find-tombstone connection real))))
      (cond (found (cons :account found))
            (deleted-at (list :deleted-account :subject subject :deleted-at deleted-at))
            (t :account-not-found)))))

(defun store-history-change-outcome (driver subject outcome)
  "OUTCOME of a change of the account SUBJECT, production's identifier, in the model's word. As the HTTP layer
does, an account that is not there is looked for among the deleted ones, whose tag nobody has."
  (case outcome
    (:not-found (if (find-tombstone (store-history-connection driver) subject)
                    :revision-precondition-failed
                    :account-not-found))
    (:stale :revision-precondition-failed)
    (:state-conflict :account-state-conflict)
    (t outcome)))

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
              (t (store-history-change-outcome driver real outcome)))))))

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
           (:not-found (if (find-tombstone connection (store-history-real driver subject))
                           :account-state-conflict
                           :account-not-found))
           (:state-conflict :account-state-conflict)
           (t (store-history-keep! driver setup-token credential)
              (values (list :setup-token-issued
                            :id (store-history-model driver (setup-token-id issued))
                            :subject (store-history-model driver (setup-token-subject issued))
                            :generation (setup-token-generation issued)
                            :issued-at (setup-token-issued-at issued)
                            :expires-at (setup-token-expires-at issued))
                      (not-replayable-response (setup-token-metadata issued))
                      (setup-token-subject issued)))))))))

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
              (t (store-history-change-outcome driver real outcome)))))))

(defmethod store-history-apply! ((name (eql :disable-subject)) driver arguments)
  (store-history-set-state! driver :disabled arguments))

(defmethod store-history-apply! ((name (eql :enable-subject)) driver arguments)
  (store-history-set-state! driver :active arguments))

;;; The commands of maintenance, of a start and of the audit list

(defmethod store-history-apply! ((name (eql :let-days-pass)) driver arguments)
  (store-history-apply! :advance-clock driver arguments))

(defconstant +store-history-batch+ 3
  "The rows of one batch of a run: few, so that a generated history has runs of several.")

(defun store-history-step! (driver step arguments &optional (after-batch (constantly nil)))
  "One step of a run for ARGUMENTS of :MAINTAIN, in batches until one is not full, each a transaction of
its own, with a call of AFTER-BATCH after each. How many rows it changed, or :MORE-THAN-THE-LIMIT."
  (let ((connection (store-history-connection driver))
        (now (service-now (store-history-service driver))))
    (nlet next ((sum 0))
      (let ((count (with-write-transaction (connection)
                     (apply #'run-maintenance-batch! connection step
                            :now now :limit +store-history-batch+ arguments))))
        (funcall after-batch)
        (cond ((< count +store-history-batch+) (+ sum count))
              ((= count +store-history-batch+) (next (+ sum count)))
              (t :more-than-the-limit))))))

(defmethod store-history-apply! ((name (eql :maintain)) driver arguments)
  (cons :maintained
        (alexandria:mappend (lambda (step)
                              (list step (store-history-step! driver step arguments)))
                            +maintenance-steps+)))

(defun store-history-replaced-keys (driver)
  "The (PURPOSE LABEL) of each replaced key that the log of DRIVER's service warns of."
  (sort (mapcar (lambda (event)
                  (flet ((field (name) (cdr (assoc name (event-fields event) :test #'string=))))
                    (list (alexandria:eswitch ((field "purpose") :test #'string=)
                            ("session" :session) ("token" :token))
                          (field "generation"))))
                (remove "verifier_key_replaced" (recorded-events (store-history-notices driver))
                        :key #'event-code :test-not #'string=))
        #'string< :key (lambda (entry) (format nil "~{~A ~A~}" entry))))

(defmethod store-history-apply! ((name (eql :boot)) driver arguments)
  "The preflight is that of a service of its own with the new configuration. What a start then does with
the generations is done by the service that runs: a start of the whole, with its worker to stop, is a test
of key-boot-tests.lisp, and too slow for some hundred of them."
  (destructuring-bind (&key session-keys token-keys absolute-ms idle-ms) arguments
    (let* ((settings (append (store-history-key-settings :session session-keys)
                             (store-history-key-settings :token token-keys)
                             (list (cons "session.absolute-ttl-seconds" (/ absolute-ms 1000))
                                   (cons "session.idle-ttl-seconds" (/ idle-ms 1000)))))
           (slice (slice-for (store-history-path driver) :settings settings))
           (service (service-of slice
                                :wall-clock (clock-function (store-history-clock driver)))))
      (handler-case (preflight-service! service (open-context))
        (verifier-keys-invalid () :verifier-keys-invalid)
        (verifier-generation-in-use (condition)
          (cons :verifier-generation-in-use
                (mapcar (lambda (use)
                          (list (generation-use-purpose use) (generation-use-generation use)
                                (generation-use-sessions use) (generation-use-api-tokens use)
                                (generation-use-setup-tokens use)))
                        (verifier-generation-in-use-uses condition))))
        (:no-error (&rest values)
          (declare (ignore values))
          (let ((keys (configured-verifier-keys "koseki" slice)))
            (setf (log-recorder-events (store-history-notices driver)) '())
            (record-accepted-generations! (store-history-service driver) keys)
            (store-history-accept! driver keys)
            (store-history-next-process! driver)
            (cons :booted (store-history-replaced-keys driver))))))))

;;; The commands of a deletion

(defun store-history-next-process! (driver)
  "The process of DRIVER's worker is over and another runs: what it knew is gone."
  (incf (store-history-generation driver))
  (setf (store-history-held driver) nil)
  (values))

(defun store-history-policy ()
  "The limits with which every history of the model begins."
  (deletion-test-policy :limit 2 :free-recovery-limit 1))

(defun store-history-generation-text (driver)
  (format nil "generation-~D" (store-history-generation driver)))

(defun store-history-accepted-response (operation)
  "What a keyed request for OPERATION stores."
  (make-stored-response 202 '() :media-type "application/json"
                                :body (utf-8 (write-json (json-object-from-alist
                                                          (list (cons "id" operation)))))))

(defmethod store-history-apply! ((name (eql :request-deletion)) driver arguments)
  (destructuring-bind (&key subject operation actor key request) arguments
    (store-history-keyed!
     driver (list actor name subject key) '()
     (lambda (connection now)
       (let* ((service (store-history-service driver))
              (real (store-history-real driver subject)))
         (multiple-value-bind (outcome id)
             (request-deletion! connection
                                :subject real
                                :participants (service-deletion-participants service)
                                :actor (store-history-real driver actor) :operation operation
                                :event-id (service-identifier service now)
                                :request-id request :now now)
           (ecase outcome
             (:not-found :account-not-found)
             (:last-admin :last-admin)
             ((:accepted :existing-operation)
              (values (list (if (eq :accepted outcome) :deletion-accepted outcome) id)
                      (store-history-accepted-response id)
                      (and (find-account connection real) real))))))))))

(defun store-history-rename-operation! (driver real model)
  "The operation REAL, whose identifier production made, is MODEL from now on, in its event too."
  (let ((connection (store-history-connection driver)))
    (with-write-transaction (connection)
      (let ((participants (query-rows connection
                                      "SELECT participant, status, failures, settled_at_ms FROM deletion_participants WHERE operation = ?"
                                      real)))
        ;; the participants name the operation by a foreign key, so they are away while it changes
        (execute! connection "DELETE FROM deletion_participants WHERE operation = ?" real)
        (execute! connection "UPDATE deletion_operations SET id = ? WHERE id = ?" model real)
        (dolist (participant participants)
          (apply #'execute! connection
                 "INSERT INTO deletion_participants (operation, participant, status, failures, settled_at_ms) VALUES (?, ?, ?, ?, ?)"
                 model participant))
        (execute! connection "UPDATE audit_events SET resource = ? WHERE resource = ?" model real)))
    (values)))

(defmethod store-history-apply! ((name (eql :request-own-deletion)) driver arguments)
  (destructuring-bind (&key subject session operation current absolute-ms idle-ms request) arguments
    (let* ((service (store-history-service-for driver current))
           (real (store-history-real driver subject))
           (budget (koseki-attempt-budget service)))
      (assert (equal (list absolute-ms idle-ms) (multiple-value-list (session-lifetimes service))))
      (multiple-value-bind (outcome id)
          (delete-own-account! service
                               (reserve-attempt! budget (store-history-address driver))
                               :subject real :session-id (store-history-real driver session)
                               :current (store-history-presented-password driver real current)
                               :request-id request)
        (ecase outcome
          (:accepted (store-history-rename-operation! driver id operation)
           (list :deletion-accepted operation))
          (:rejected :current-password-rejected)
          (:unauthorized :authentication-failed)
          (:last-admin :last-admin))))))

(defmethod store-history-apply! ((name (eql :read-deletion)) driver arguments)
  "The row as the representation that an administrator gets is made of."
  (destructuring-bind (&key operation) arguments
    (let ((found (find-deletion-operation (store-history-connection driver) operation)))
      (if found
          (list :deletion
                :id (deletion-operation-id found)
                :subject (store-history-model driver (deletion-operation-subject found))
                :trigger (deletion-operation-trigger found)
                :created-at (deletion-operation-created-at found)
                :state (deletion-operation-state found)
                :attempts (deletion-operation-attempts found)
                :finalization-failures (deletion-operation-finalization-failures found)
                :process-recoveries (deletion-operation-process-recoveries found)
                :next-due (deletion-operation-next-due found)
                :reason (car (rassoc (deletion-operation-reason found) *history-deletion-reasons*
                                     :test #'equal))
                :completed-at (deletion-operation-completed-at found)
                :participants (enumeration-participant-rows
                               (deletion-operation-participants found)))
          :operation-not-found))))

(defmethod store-history-apply! ((name (eql :resume-deletion)) driver arguments)
  (destructuring-bind (&key operation actor key request) arguments
    (store-history-keyed!
     driver (list actor name operation key) '()
     (lambda (connection now)
       (ecase (resume-deletion! connection
                                :operation operation :actor (store-history-real driver actor)
                                :event-id (service-identifier (store-history-service driver) now)
                                :request-id request :now now)
         (:not-found :operation-not-found)
         (:not-blocked :operation-not-blocked)
         (:resumed (values (list :deletion-accepted operation)
                           (store-history-accepted-response operation)
                           (deletion-operation-subject
                            (find-deletion-operation connection operation)))))))))

(defun store-history-recover! (driver)
  "The leases that have expired, by the store: a list as the model has one."
  (let ((recovered (recover-deletions! (store-history-connection driver) (store-history-policy)
                                       :build '("archives")
                                       :generation (store-history-generation-text driver)
                                       :now (service-now (store-history-service driver)))))
    (sort (mapcar (lambda (entry) (list (first entry) (second entry))) recovered)
          #'string< :key #'first)))

(defmethod store-history-apply! ((name (eql :recover-deletions)) driver arguments)
  (declare (ignore arguments))
  (list :recovered (store-history-recover! driver)))

(defun store-history-held! (driver function &rest arguments)
  "FUNCTION of the store, which a holder of a lease calls, for the lease that DRIVER holds and ARGUMENTS, in
a transaction of its own."
  (let ((connection (store-history-connection driver)))
    (destructuring-bind (operation . token) (store-history-held driver)
      (with-write-transaction (connection)
        (values (apply function connection (store-history-policy)
                       :operation operation :token token
                       :now (service-now (store-history-service driver)) arguments))))))

(defun store-history-fail-held! (driver reason)
  (prog1 (store-history-held! driver 'fail-deletion! :build '("archives") :reason reason)
    (setf (store-history-held driver) nil)))

(defun store-history-purged! (driver subject operation answer)
  "What the port returns for ANSWER of the model, a list. The participant is called for :PURGED alone."
  (let ((archives (store-history-archives driver)))
    (ecase answer
      (:purged (multiple-value-list
                (with-write-transaction (archives)
                  (konbini.lib.deletion:purge-subject! archives (constantly nil)
                                                       :subject subject :operation operation))))
      (:no-data '(:acknowledged-no-data))
      (:receipt-of-another `(:purged ("0199d0c5-7a10-7c3e-9f10-00000000ffff" . ,operation)))
      (:unavailable '(:unavailable "database_unavailable")))))

(defun store-history-claim! (driver)
  "The claim of the store: the step as the model has one, or NIL."
  (let* ((connection (store-history-connection driver))
         (token (format nil "token-~D" (hash-table-count (store-history-tokens driver))))
         (id (with-write-transaction (connection)
               (claim-deletion! connection (store-history-policy)
                                :build '("archives") :token token
                                :generation (store-history-generation-text driver)
                                :now (service-now (store-history-service driver))
                                :claims-open? (constantly t)))))
    (when id
      (setf (gethash token (store-history-tokens driver))
            (deletion-operation-attempts (find-deletion-operation connection id))
            (store-history-held driver) (cons id token))
      (list :claim id :leased))))

(defun store-history-finalize! (driver commits?)
  "The finalization, or without COMMITS? one whose transaction does all of it and is then undone."
  (let ((connection (store-history-connection driver))
        (event (service-identifier (store-history-service driver)
                                   (service-now (store-history-service driver)))))
    (destructuring-bind (operation . token) (store-history-held driver)
      (flet ((finalize! ()
               (finalize-deletion! connection (store-history-policy)
                                   :operation operation :build '("archives") :token token
                                   :event-id event
                                   :now (service-now (store-history-service driver)))))
        (if commits?
            (prog1 (with-write-transaction (connection) (finalize!))
              (setf (store-history-held driver) nil))
            (block undone
              (handler-case (with-write-transaction (connection)
                              (let ((outcome (finalize!)))
                                (unless (eq :completed outcome) (return-from undone outcome))
                                (error "a transaction that cannot commit")))
                (simple-error () (store-history-fail-held! driver "finalization_failed")))))))))

(defun store-history-look! (driver answer commits? dies?)
  "One step of the worker that DRIVER is, as the model has one: NEXT-DELETION-STEP decides, and the functions
of the store carry it out."
  (let* ((held (store-history-held driver))
         (operation (and held
                         (find-deletion-operation (store-history-connection driver) (car held))))
         (step (next-deletion-step :cancellation nil :gate-open? t :operation operation
                                   :token (cdr held) :build '("archives"))))
    (ecase (first step)
      (:claim (store-history-claim! driver))
      (:forget (setf (store-history-held driver) nil)
       (list :forget (car held)))
      (:call
       (let ((said (store-history-purged! driver (deletion-operation-subject operation) (car held)
                                          answer)))
         (if dies?
             (list :call (car held) :died)
             (destructuring-bind (verdict &optional reason)
                 (judge-purge-answer said (deletion-operation-subject operation))
               (list :call (car held)
                     (ecase verdict
                       (:acknowledged
                        (if (eq :checkpointed (store-history-held! driver 'acknowledge-participant!
                                                                   :participant (second step)))
                            :acknowledged
                            :stale-lease))
                       (:failed (store-history-fail-held! driver reason))))))))
      (:finalize (list :finalize (car held) (store-history-finalize! driver commits?))))))

(defmethod store-history-apply! ((name (eql :run-deletion)) driver arguments)
  (destructuring-bind (&key answer commits? dies?) arguments
    (let* ((recovered (store-history-recover! driver))
           (step (store-history-look! driver answer commits? dies?)))
      (when dies? (store-history-next-process! driver))
      (list :worked recovered step))))

(defmethod store-history-apply! ((name (eql :end-worker)) driver arguments)
  (destructuring-bind (&key by) arguments
    (when (and (eq :drain by) (store-history-held driver))
      (store-history-held! driver 'release-deletion!))
    (if (eq :stall by)
        (setf (store-history-held driver) nil)
        (store-history-next-process! driver))
    :ended))

(defun store-history-receipts (driver)
  "What the participant holds, as PROJECTION has it."
  (mapcar (lambda (receipt)
            (list "archives" (store-history-model driver (car receipt))
                  (store-history-model driver (cdr receipt))))
          (konbini.lib.deletion:deletion-receipts (store-history-archives driver))))

(defun store-history-listed (driver filters limit)
  "Every AUDIT-EVENT for FILTERS, read in pages of LIMIT, or a word for what a page must not be: longer
than its limit, or not in the descending order of the identifiers, over the end of the last page too."
  (nlet next ((after nil) (pages '()))
    (let* ((page (apply #'list-audit-events (store-history-connection driver)
                        :after after :limit limit filters))
           (ids (mapcar #'audit-event-id page)))
      (cond ((> (length page) limit) :a-page-longer-than-its-limit)
            ((notevery #'string> (if after (cons after ids) ids) (if after ids (rest ids)))
             :a-page-out-of-order)
            ((< (length page) limit) (alexandria:mappend #'identity (nreverse (cons page pages))))
            (t (next (car (last ids)) (cons page pages)))))))

(defmethod store-history-apply! ((name (eql :list-events)) driver arguments)
  (destructuring-bind (&key subject kind from until limit) arguments
    (let ((listed (store-history-listed
                   driver (list :subject (and subject (store-history-real driver subject))
                                :kind kind :from from :until until)
                   limit))
          (places (make-hash-table :test 'equal)))
      (if (symbolp (alexandria:ensure-car listed))
          (if listed (list :events listed) (list :events))
          (progn
            (dolist (row (query-rows (store-history-connection driver)
                                     "SELECT id, rowid FROM audit_events"))
              (setf (gethash (first row) places) (second row)))
            (cons :events
                  (mapcar (lambda (event)
                            (store-history-in-model-words
                             driver
                             (list :kind (audit-event-kind event)
                                   :outcome (alexandria:make-keyword
                                             (string-upcase (audit-event-outcome event)))
                                   :subject (audit-event-subject event)
                                   :resource (audit-event-resource event)
                                   :actor (audit-event-actor event)
                                   :request (audit-event-request-id event)
                                   :at (audit-event-created-at event))))
                          (sort listed #'< :key (lambda (event)
                                                  (gethash (audit-event-id event) places))))))))))

;;; What is observed

(defun store-history-in-model-words (driver row)
  "ROW, a property list of STATE-IN-DATABASE, with the model's identifiers and hashes."
  (alexandria:mappend
   (lambda (entry)
     (destructuring-bind (key . value) entry
       (list key
             (case key
               ((:id :subject :resource :actor :caller :target :about :operation)
                (store-history-model driver value))
               (:password (and value
                               (list (gethash (first value) (store-history-phcs driver) (first value))
                                     (second value))))
               (t value)))))
   (alexandria:plist-alist row)))

(defun store-history-observed (driver)
  "The whole database as PROJECTION shows the model."
  (destructuring-bind (&key accounts sessions setup-tokens api-tokens records generations deletions
                         tombstones receipts events)
      (state-in-database (store-history-connection driver)
                         :digest (lambda (key purpose)
                                   (gethash (list key purpose) (store-history-digests driver)))
                         :number (lambda (text key)
                                   (ecase key
                                     (:token (gethash text (store-history-tokens driver) text))
                                     (:lease-generation
                                      (parse-integer text :start (length "generation-")))))
                         :receipts (store-history-receipts driver))
    (flet ((words (rows) (mapcar (lambda (row) (store-history-in-model-words driver row)) rows))
           (sorted (rows key) (sort rows #'string< :key (lambda (row) (getf row key)))))
      (append (list :accounts (sorted (words accounts) :subject)
                    :sessions (sorted (words sessions) :id)
                    :setup-tokens (sorted (words setup-tokens) :id)
                    :api-tokens (sorted (words api-tokens) :id)
                    :records (sort (words records) #'string< :key #'history-record-order)
                    :generations generations
                    :deletions (sorted (words deletions) :id)
                    :tombstones (sorted (words tombstones) :subject)
                    :receipts (sort receipts #'string< :key #'second)
                    :events (words events))
              ;; The model's events have no identifier, so the replay can say only this of them:
              ;; each has one of its own. A key that the model lacks is a mismatch.
              (let ((shared (query-value
                             (store-history-connection driver)
                             "SELECT count(*) FROM audit_events AS e WHERE e.id IS e.resource OR (SELECT count(*) FROM audit_events WHERE id = e.id) <> 1")))
                (and (plusp shared) (list :events-without-own-id shared)))
              ;; a record shows whom it is about, so a row without a record would be seen by nobody
              (let ((orphans (query-value
                              (store-history-connection driver)
                              "SELECT count(*) FROM idempotency_record_subjects AS named WHERE NOT EXISTS (SELECT 1 FROM idempotency_records AS held WHERE held.subject = named.subject AND held.method = named.method AND held.path = named.path AND held.operation = named.operation AND held.idempotency_key = named.idempotency_key AND held.stored_at_ms = named.stored_at_ms)")))
                (and (plusp orphans) (list :record-subjects-without-record orphans)))))))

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
:OPERATION or :ACTOR is an identifier, and what a command lacks is added: the subject and actor 0, its session 2,
the right password and the default lifetimes; and for a token the number 5, the maximum 2 and no key; for
a run the retention of 30 days, for a start the keys of the beginning and for a list pages of 2. A deletion is the operation 10, of the
account 1 by the administrator 0 or of the account 0 by itself, and its worker meets no failure."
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
                    (:create-admin) (:advance-clock) (:maintain :retention-days 30)
                    (:boot :session-keys ("s2") :token-keys ("t2")) (:list-events :limit 2)
                    (:request-deletion :subject 1 :operation 10 :actor 0)
                    (:request-own-deletion :subject 0 :session 2 :operation 10 :current :right)
                    (:read-deletion :operation 10) (:resume-deletion :operation 10 :actor 0)
                    (:run-deletion :answer :purged :commits? t)))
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
                                                              :actor :operation)))
                                           (svref *store-history-uuids* value)
                                           value))))
                         (alexandria:plist-alist arguments))
                        (when (member name '(:rotate-session :revoke-session :change-password
                                             :authenticate :create-token :rotate-token :maintain
                                             :boot :request-own-deletion))
                          '(:absolute-ms 2592000000 :idle-ms 604800000))
                        (when (member name '(:sign-in :change-password :redeem))
                          (list :new-phc (history-phc 9)))
                        (unless (member name '(:create-admin :read-subject :authenticate
                                               :authenticate-token :advance-clock :maintain
                                               :boot :list-events :read-deletion :run-deletion
                                               :recover-deletions :end-worker))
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

;;; Maintenance, starts and the audit list

(defconstant +store-history-period-ms+ (* 30 24 60 60 1000) "The retention of a run below.")

(define-test the-store-purges-as-the-model-does
  ;; AUD-02, SES-07, SES-10, TOK-07, TOK-10, PST-05 and IDM-01, each one millisecond before it is due
  ;; or at the last moment at which it is not, and then due
  (store-history-outcomes-of
   '(:setup-token-issued :token-created :token-created :revoked :maintained
     :advanced :maintained :advanced :maintained :authentication-failed
     :advanced :maintained :unchanged :advanced :maintained :not-found
     :advanced :maintained :advanced :maintained)
   (store-history-example
    '(:issue-setup-token :key "k-1" :setup-token 7)
    `(:create-token :expires-at ,(+ +history-start-ms+ 86400000)) '(:create-token :token 6)
    '(:revoke-session :session 3 :subject 1)
    ;; nothing is due
    '(:maintain)
    ;; the record and the token 5 have a millisecond left, and then none
    '(:advance-clock :by-ms 86399999) '(:maintain) '(:advance-clock :by-ms 1) '(:maintain)
    '(:authenticate-token)
    ;; the session 2 ends at its idle lifetime; the session 3, the events and the setup token are
    ;; exactly as old as the period
    `(:advance-clock :by-ms ,(- +store-history-period-ms+ 86400000)) '(:maintain)
    '(:revoke-session :session 3 :subject 1)
    '(:advance-clock :by-ms 1) '(:maintain) '(:revoke-session :session 3 :subject 1)
    ;; the period of the session 2 and of the token 5 is from their revocation and their expiry
    `(:advance-clock :by-ms ,(- +store-history-period-ms+ 2)) '(:maintain)
    '(:advance-clock :by-ms 86400002) '(:maintain))))

(defun store-history-absolute-example ()
  "A session that is used every six days, so it never gets idle, until its absolute lifetime ends it."
  (apply #'store-history-example
         (append (alexandria:mappend (lambda (ms) `((:advance-clock :by-ms ,ms) (:authenticate)))
                                     (append (make-list 4 :initial-element (* 6 86400000))
                                             (list (1- (* 6 86400000)))))
                 '((:maintain) (:advance-clock :by-ms 1) (:maintain) (:authenticate)))))

(define-test the-store-ends-a-session-in-use-at-its-absolute-lifetime-as-the-model-does
  ;; SES-10 in a run, by the time of the issue
  (store-history-outcomes-of
   '(:authenticated :maintained :advanced :maintained :authentication-failed)
   (store-history-absolute-example)))

(defun store-history-expiry-example ()
  "Starts without the old keys, one millisecond before the last thing that depends on each expires and
then, the second under a shorter idle lifetime than the sessions were made with."
  (store-history-example
   '(:boot) '(:issue-setup-token)
   '(:advance-clock :by-ms 59999) '(:boot :token-keys ("t3"))
   '(:advance-clock :by-ms 1) '(:boot :token-keys ("t3"))
   '(:advance-clock :by-ms 3539999)
   '(:boot :session-keys ("s3") :token-keys ("t3") :idle-ms 3600000)
   '(:advance-clock :by-ms 1) '(:boot :session-keys ("s3") :token-keys ("t3"))
   '(:boot :session-keys ("s3") :token-keys ("t3") :idle-ms 3600000)))

(define-test the-store-lets-a-key-go-when-the-last-that-needs-it-has-expired-as-the-model-does
  ;; KEY-04: "with the configuration and clock of the starting process"
  (store-history-outcomes-of
   '(:booted :setup-token-issued :advanced :verifier-generation-in-use :advanced :booted
     :advanced :verifier-generation-in-use :advanced :verifier-generation-in-use :booted)
   (store-history-expiry-example)))

(define-test the-store-rotates-its-keys-as-the-model-does
  ;; KEY-01 to KEY-04, and invariant 16
  (store-history-outcomes-of
   '(:token-created :booted :booted :authenticated :token-authenticated :verifier-generation-in-use
     :signed-in :authenticated :verifier-generation-in-use :revoked :revoked :revoked :booted
     :booted :verifier-keys-invalid :authenticated)
   (store-history-example
    '(:create-token)
    '(:boot) '(:boot :session-keys ("s3" "s2") :token-keys ("t3" "t2"))
    ;; both generations are accepted, and what is new has the current one
    '(:authenticate) '(:authenticate-token)
    '(:boot :session-keys ("s3") :token-keys ("t3"))
    '(:sign-in :login-name "ren" :session 7) '(:authenticate :session 7)
    ;; a second rotation is the same loss
    '(:boot :session-keys ("s4" "s3") :token-keys ("t4" "t3"))
    '(:revoke-session) '(:revoke-session :session 3 :subject 1) '(:revoke-token)
    '(:boot :session-keys ("s3") :token-keys ("t3"))
    ;; the token key alone, under its label
    '(:boot :session-keys ("s3") :token-keys ("t3~b"))
    '(:boot :session-keys ("s3" "s3~b") :token-keys ("t3~b"))
    '(:authenticate :session 7))))

(define-test the-store-refuses-what-a-replaced-key-made-as-the-model-does
  ;; the owner's answer 8A: a start with another key under the old label is no refusal. SES-10 needs a
  ;; matching verifier, so what was made with the old key is not even revoked, and it is good again when
  ;; the old key is put back
  (store-history-outcomes-of
   '(:token-created :setup-token-issued :booted :booted :authentication-failed
     :authentication-failed :authentication-failed :booted :authenticated :token-authenticated
     :redeemed)
   (store-history-example
    '(:create-token) '(:issue-setup-token :setup-token 7) '(:boot)
    '(:boot :session-keys ("s2~b") :token-keys ("t2~b"))
    '(:authenticate) '(:authenticate-token) '(:redeem :setup-token 7)
    '(:boot) '(:authenticate) '(:authenticate-token) '(:redeem :setup-token 7))))

(define-test the-store-lists-its-events-as-the-model-does
  (store-history-outcomes-of
   '(:advanced :revoked :events :events :events :events :events :events)
   (store-history-example
    '(:advance-clock :by-ms 1000) '(:revoke-session :session 3 :subject 1)
    '(:list-events) '(:list-events :subject 1) '(:list-events :kind :session-issued)
    `(:list-events :from ,(+ +history-start-ms+ 1000)) `(:list-events :until ,+history-start-ms+)
    `(:list-events :subject 0 :kind :session-issued :from ,+history-start-ms+
                   :until ,(+ +history-start-ms+ 1000) :limit 1))))

(define-test the-store-deletes-an-account-as-the-model-does
  ;; KAC-07 to KAC-10 with DEL-01, DEL-02, DEL-03, DEL-08, and what is said of the account at each state
  (store-history-outcomes-of
   '(:token-created :setup-token-issued :deletion-accepted :existing-operation :account
     :authentication-failed :authentication-failed :authentication-failed :authentication-failed
     :account-state-conflict :revision-precondition-failed :account-state-conflict
     :login-name-conflict :deletion :worked :worked :deletion :worked :deletion :worked
     :deleted-account :revision-precondition-failed :account-state-conflict :existing-operation
     :authentication-failed :created :signed-in :signed-in :operation-not-blocked)
   (store-history-example
    '(:create-token :session 3 :subject 1) '(:issue-setup-token :setup-token 7)
    '(:request-deletion) '(:request-deletion :operation 9) '(:read-subject :subject 1)
    '(:sign-in :login-name "sora" :session 8) '(:authenticate :session 3) '(:authenticate-token)
    '(:redeem :setup-token 7)
    '(:disable-subject :subject 1 :actor 0 :expected-revision 2)
    '(:replace-subject :subject 1) '(:issue-setup-token :setup-token 8)
    '(:provision-subject :subject 4 :login-name "sora")
    '(:read-deletion) '(:run-deletion) '(:run-deletion) '(:read-deletion) '(:run-deletion)
    '(:read-deletion) '(:run-deletion)
    '(:read-subject :subject 1) '(:replace-subject :subject 1 :expected-revision 2)
    '(:issue-setup-token :setup-token 8) '(:request-deletion :operation 9)
    '(:sign-in :login-name "sora" :session 8)
    ;; "provisioning a released login later applies KAC-01 with a new subject ID and revision 1"
    `(:create-admin :subject 4 :login-name "sora" :phc ,(history-phc 3))
    '(:sign-in :login-name "sora" :session 8) '(:sign-in :login-name "ren" :session 5)
    '(:resume-deletion))))

(define-test the-store-deletes-the-account-of-its-owner-as-the-model-does
  ;; KAC-09: its guards in their order, and a retry
  (store-history-outcomes-of
   '(:current-password-rejected :current-password-rejected :authentication-failed
     :deletion-accepted :authentication-failed :last-admin :worked :worked :worked :deleted-account)
   (store-history-example
    '(:request-own-deletion :current :wrong)
    '(:request-own-deletion :current :wrong :session 3)
    '(:request-own-deletion :session 3) '(:request-own-deletion) '(:request-own-deletion)
    '(:request-own-deletion :subject 1 :session 3 :operation 9)
    '(:run-deletion) '(:run-deletion) '(:run-deletion) '(:read-subject))))

(define-test the-store-goes-on-with-a-deletion-after-a-crash-as-the-model-does
  ;; DEL-07: the participant has purged, the process dies, and the lease is recovered when it ends; then a
  ;; lease that its own process let run out, which is charged, twice, and DEL-06
  (store-history-outcomes-of
   '(:deletion-accepted :worked :worked :worked :advanced :worked :worked :advanced :worked :ended
     :advanced :recovered :deletion :ended :advanced :worked :ended :advanced :recovered
     :deletion :deletion-accepted :worked :worked :worked :deletion)
   (store-history-example
    '(:request-deletion) '(:run-deletion) '(:run-deletion :dies? t) '(:run-deletion)
    '(:advance-clock :by-ms 299999) '(:run-deletion) '(:run-deletion :answer :unavailable)
    '(:advance-clock :by-ms 1) '(:run-deletion) '(:end-worker :by :stall)
    '(:advance-clock :by-ms 300000) '(:recover-deletions) '(:read-deletion) '(:end-worker :by :drain)
    '(:advance-clock :by-ms 60000) '(:run-deletion) '(:end-worker :by :stall)
    '(:advance-clock :by-ms 300000) '(:recover-deletions) '(:read-deletion) '(:resume-deletion)
    '(:run-deletion) '(:run-deletion) '(:run-deletion) '(:read-deletion))))

(define-test the-store-is-what-the-model-is-with-deletions
  (call-with-store-history
   (lambda (driver)
     (let* ((histories (store-history-check driver *history-deletion-commands* 300
                                            +store-history-token-length+))
            (outcomes (store-history-outcomes driver))
            (steps (alexandria:mappend #'history-trail histories)))
       (store-history-at-least
        20 outcomes
        '((:request-deletion :deletion-accepted) (:request-deletion :existing-operation)
          (:request-own-deletion :deletion-accepted) (:request-own-deletion :authentication-failed)
          (:read-deletion :deletion)))
       (store-history-at-least
        3 outcomes
        '((:request-deletion :replayed) (:request-deletion :last-admin)
          (:request-own-deletion :last-admin) (:request-own-deletion :current-password-rejected)
          (:resume-deletion :deletion-accepted) (:resume-deletion :operation-not-blocked)
          (:replace-subject :account-state-conflict) (:read-subject :deleted-account)))
       (store-history-at-least 1 outcomes '((:disable-subject :account-state-conflict)))
       (store-history-at-least 1 (alexandria:mappend #'history-deletion-cases steps)
                               *history-deletion-cases*)
       (store-history-at-least 5 (alexandria:mappend #'history-deletion-cases steps)
                               (set-difference *history-deletion-cases*
                                               '(:charged-terminal :a-token-goes)))))))

(define-test every-batch-of-a-run-leaves-a-sound-database
  ;; a process may die after any batch, and the command audit may look between two
  (call-with-store-history
   (lambda (driver)
     (let* ((source (make-random-source 3))
            (generator (gen-history *history-maintenance-commands* +store-history-token-length+))
            (batches 0))
       (dotimes (number 12)
         (let ((history (funcall generator source)))
           (store-history-replay! driver history)
           (incf (fake-clock-now (store-history-clock driver))
                 (draw-choice source (vector 1000 (* 8 86400000) (+ 1 +store-history-period-ms+)
                                             (* 2 +store-history-period-ms+))))
           (dolist (step +maintenance-steps+)
             (store-history-step!
              driver step '(:retention-days 30 :absolute-ms 2592000000 :idle-ms 604800000)
              (lambda ()
                (incf batches)
                (is equal '() (remove "no-active-admin"
                                      (mapcar #'finding-name
                                              (verify-invariants (store-history-path driver)))
                                      :test #'string=)
                    "after a batch of ~S" step))))))
       ;; more than one for each step
       (true (< (* 12 7) batches))))))

(define-test the-store-is-what-the-model-is-with-maintenance-and-starts
  (call-with-store-history
   (lambda (driver)
     (let* ((histories (store-history-check driver *history-maintenance-commands* 250
                                            +store-history-token-length+))
            (outcomes (store-history-outcomes driver))
            (steps (alexandria:mappend #'history-trail histories))
            (runs (remove-if-not #'history-run? steps)))
       (store-history-at-least
        30 outcomes
        '((:maintain :maintained) (:boot :booted) (:boot :verifier-generation-in-use)
          (:boot :verifier-keys-invalid) (:list-events :events) (:let-days-pass :advanced)
          (:authenticate :authenticated) (:authenticate-token :token-authenticated)
          (:redeem :redeemed)))
       (store-history-at-least
        10 (alexandria:mappend (lambda (step) (mapcar #'first (fifth step))) runs)
        '(:aud-02 :ses-10 :tok-10 :pst-05 :ses-07 :tok-07 :idm-01))
       ;; what one batch cannot do
       (true (<= 20 (count-if (lambda (step)
                                (some (lambda (value)
                                        (and (integerp value) (< +store-history-batch+ value)))
                                      (rest (fourth step))))
                              runs)))
       (store-history-at-least
        2 (alexandria:mappend #'history-run-cases runs)
        (append (alexandria:map-product #'list '(:event :session :setup-token :api-token)
                                        '(:at-its-period :just-past-its-period))
                (alexandria:map-product #'list '(:session :setup-token :api-token :record)
                                        '(:almost-expired :expires-now))))
       (store-history-at-least
        5 (alexandria:mappend #'history-start-cases
                              (remove :boot steps :key #'caar :test-not #'eq))
        '(:key-01 :key-02 :key-03 :replaced-key :ordinary-restart :for-a-session
          :for-an-api-token :for-a-setup-token))
       (store-history-at-least 5 (history-key-uses steps) '((t t) (nil nil)))
       (true (<= 3 (history-revived-tries steps)))))))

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

(defun store-history-shifted (key change)
  "A change for STORE-HISTORY-CHANGED: the argument KEY of the function is what CHANGE makes of it."
  (lambda (next connection &rest arguments)
    (multiple-value-bind (leading options)
        (if (oddp (length arguments))
            (values (list (first arguments)) (rest arguments))
            (values '() arguments))
      (apply next connection
             (append leading
                     (list key (funcall change (getf options key)))
                     (alexandria:remove-from-plist options key))))))

(defparameter *store-history-maintenance-faults*
  (flet ((trigger (text) (store-history-trigger text))
         (changed (name change) (store-history-changed name change)))
    (list
     (cons "a run that keeps what is a millisecond past its period"
           (changed 'retention-cut-off (lambda (next now days) (1- (funcall next now days)))))
     (cons "a run that removes what is exactly as old as its period"
           (changed 'retention-cut-off (lambda (next now days) (1+ (funcall next now days)))))
     (cons "a run that deletes a live session"
           (trigger "AFTER DELETE ON audit_events WHEN old.kind = 'session_issued' BEGIN DELETE FROM sessions WHERE id = old.resource AND revoked_at_ms IS NULL; END"))
     (cons "a run that ends every session at the idle lifetime of another"
           (changed 'run-maintenance-batch! (store-history-shifted :idle-ms #'1-)))
     (cons "a run that revokes expired sessions and says so in an event"
           (trigger "AFTER UPDATE OF revoked_at_ms ON sessions WHEN new.revoked_at_ms >= old.last_used_at_ms + 604800000 BEGIN INSERT INTO audit_events SELECT new.id, 'session_revoked', 'succeeded', new.subject, new.id, new.subject, NULL, new.revoked_at_ms; END"))
     (cons "a run that revokes a token at its expiry and not now"
           (trigger "AFTER UPDATE OF revoked_at_ms ON api_tokens WHEN new.expires_at_ms <= new.revoked_at_ms BEGIN UPDATE api_tokens SET revoked_at_ms = expires_at_ms WHERE id = new.id; END"))
     (cons "a run that leaves whom a record is about"
           ;; the reset empties the events first
           (trigger "BEFORE DELETE ON idempotency_record_subjects WHEN EXISTS (SELECT 1 FROM audit_events) BEGIN SELECT RAISE(IGNORE); END"))
     (cons "a preflight that loses nothing" (changed 'lost-generations (constantly '())))
     (cons "a replaced key that keeps its digest"
           (trigger "AFTER INSERT ON verifier_key_generations BEGIN UPDATE verifier_key_generations SET digest = zeroblob(32) WHERE generation = new.generation; END"))
     (cons "a change of a key without its event"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'verifier_key_changed' BEGIN DELETE FROM audit_events WHERE id = new.id; END"))
     (cons "a change that leaves a generation that is accepted no more"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'verifier_key_changed' BEGIN INSERT OR IGNORE INTO verifier_key_generations VALUES ('session', 's9', zeroblob(32), 0); END"))
     (cons "a page that begins at the start again"
           (changed 'list-audit-events (store-history-shifted :after (constantly nil))))
     (cons "a list whose end is not included"
           (changed 'list-audit-events
                    (store-history-shifted :until (lambda (until) (and until (1- until))))))))
  "Defects of maintenance, of a start and of the audit list, as *STORE-HISTORY-OWNER-FAULTS*.")

(define-test the-replay-with-maintenance-finds-each-defect-planted-in-it
  (store-history-finds *store-history-maintenance-faults* *history-maintenance-commands*
                       +store-history-token-length+))

(define-test the-histories-of-an-expiry-find-a-lifetime-that-is-not-the-right-one
  ;; generated histories meet these too seldom
  (flet ((found? (history fault)
           (call-with-store-history
            (lambda (driver)
              (funcall fault driver
                       (lambda ()
                         (handler-case (progn (store-history-replay! driver history) nil)
                           (history-mismatch () t)))))))
         (shifted (name key change)
           (store-history-changed name (store-history-shifted key change))))
    (let ((absolute (store-history-absolute-example))
          (expiry (store-history-expiry-example)))
      (true (found? absolute (shifted 'run-maintenance-batch! :absolute-ms #'1+)))
      (true (found? absolute (shifted 'run-maintenance-batch! :absolute-ms #'1-)))
      (true (found? expiry (shifted 'count-dependent-artifacts :now #'1-)))
      (true (found? expiry (shifted 'count-dependent-artifacts :now #'1+)))
      ;; the lifetimes of the process that ends
      (true (found? expiry (shifted 'count-dependent-artifacts :idle-ms (constantly 604800000)))))))

(defparameter *store-history-deletion-faults*
  (flet ((trigger (text) (store-history-trigger text))
         (changed (name change) (store-history-changed name change)))
    (list
     (cons "an admission that leaves the sessions" (changed 'revoke-sessions! (constantly 0)))
     (cons "an admission that leaves the API tokens" (changed 'revoke-api-tokens! (constantly 0)))
     (cons "an admission that leaves the setup token"
           (lambda (driver function)
             (execute! (store-history-connection driver)
                       "DROP INDEX password_setup_tokens_one_active")
             (funcall (changed 'revoke-setup-tokens! (constantly 0)) driver function)))
     (cons "an admission that leaves a permission"
           (trigger "AFTER INSERT ON deletion_operations BEGIN INSERT INTO account_permissions VALUES (new.subject, 'admin'); END"))
     (cons "an admission that moves no revision"
           (trigger "AFTER UPDATE OF state ON accounts WHEN new.state = 'deletion-pending' BEGIN UPDATE accounts SET revision = old.revision WHERE subject = new.subject; END"))
     (cons "an admission that names nobody in its event"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'deletion_requested' BEGIN UPDATE audit_events SET actor = NULL WHERE id = new.id; END"))
     (cons "a last administrator who may go" (changed 'last-administrator? (constantly nil)))
     (cons "a lease that ends a millisecond early"
           (trigger "AFTER UPDATE OF state ON deletion_operations WHEN new.state = 'leased' BEGIN UPDATE deletion_operations SET lease_expires_at_ms = new.lease_expires_at_ms - 1 WHERE id = new.id; END"))
     (cons "a claim that is not counted"
           (trigger "AFTER UPDATE OF state ON deletion_operations WHEN new.state = 'leased' BEGIN UPDATE deletion_operations SET attempts = 1 WHERE id = new.id; END"))
     (cons "a recovery that spends nothing"
           (trigger "AFTER UPDATE OF process_recoveries ON deletion_operations WHEN new.process_recoveries > old.process_recoveries BEGIN UPDATE deletion_operations SET process_recoveries = old.process_recoveries WHERE id = new.id; END"))
     (cons "a backoff that is a millisecond longer"
           (trigger "AFTER UPDATE OF next_due_ms ON deletion_operations WHEN new.state = 'retry' AND new.next_due_ms > old.created_at_ms BEGIN UPDATE deletion_operations SET next_due_ms = new.next_due_ms + 1 WHERE id = new.id; END"))
     (cons "a resume that keeps the finalization's failures"
           (trigger "AFTER UPDATE OF state ON deletion_operations WHEN old.state = 'blocked' AND new.state = 'pending' BEGIN UPDATE deletion_operations SET finalization_failures = old.finalization_failures WHERE id = new.id; END"))
     (cons "a resume that keeps a participant's failures"
           (trigger "AFTER UPDATE OF failures ON deletion_participants WHEN new.failures = 0 AND old.failures > 0 BEGIN UPDATE deletion_participants SET failures = old.failures WHERE operation = new.operation AND participant = new.participant; END"))
     (cons "a resume without its event"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'deletion_resumed' BEGIN DELETE FROM audit_events WHERE id = new.id; END"))
     (cons "a finalization that leaves the records about the account"
           ;; those of another caller: its own go with their owner
           (trigger "BEFORE DELETE ON idempotency_records WHEN EXISTS (SELECT 1 FROM idempotency_record_subjects AS about JOIN deletion_operations AS operation ON operation.subject = about.about_subject WHERE operation.state = 'leased' AND about.subject = old.subject AND about.subject <> about.about_subject AND about.operation = old.operation AND about.path = old.path AND about.idempotency_key = old.idempotency_key) BEGIN SELECT RAISE(IGNORE); END"))
     (cons "a finalization with an actor"
           (trigger "AFTER INSERT ON audit_events WHEN new.kind = 'deletion_finalized' BEGIN UPDATE audit_events SET actor = subject WHERE id = new.id; END"))
     (cons "a tombstone of another moment"
           (trigger "AFTER INSERT ON tombstones BEGIN UPDATE tombstones SET deleted_at_ms = new.deleted_at_ms - 1 WHERE subject = new.subject; END"))))
  "Defects of the deletion of an account, as *STORE-HISTORY-OWNER-FAULTS*. One that leaves a session, a token
or the password is not among them: the foreign keys refuse the removal of the account.")

(define-test the-replay-with-deletions-finds-each-defect-planted-in-it
  (store-history-finds *store-history-deletion-faults* *history-deletion-commands*
                       +store-history-token-length+))
