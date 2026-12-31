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
  "Those and the commands of WP25 and WP26: all that production has. A package that builds another
adds it here, with a method of STORE-HISTORY-APPLY!.")

(defconstant +store-history-length+ 40 "The most commands of one history.")

(defun store-history-password (number)
  "The password of the account NUMBER of a history: no canary, since a mismatch may be printed."
  (format nil "the password of number ~D" number))

(defun store-history-blocklist ()
  "A blocklist that holds the password of every account a history can have."
  (format nil "~{~A~%~}" (mapcar #'store-history-password
                                 (alexandria:iota +store-history-length+ :start 1))))

(defstruct (store-history (:copier nil))
  "The driver: services on one database, the CONNECTION it reads and presents sessions with, and what
it keeps of the history that runs. SERVICE signs in, BLOCKING does so with every password on its
blocklist, and COMMAND, which is never started, is the operator command's, with its log in RECORDER.
CLOCK is the wall clock of all three. MODEL-IDS and REAL-IDS map the identifiers of accounts and
sessions, PHCS each stored hash to the model's. PASSWORDS is by the real subject, since a login name
moves, and CREDENTIALS by the session's real identifier. ENROLLED counts the passwords of the history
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
    (dolist (table '("audit_events" "sessions" "account_permissions" "password_credentials"
                     "accounts"))
      (execute! (store-history-connection driver) (format nil "DELETE FROM ~A" table))))
  (mapc #'clrhash (list (store-history-model-ids driver) (store-history-real-ids driver)
                        (store-history-phcs driver) (store-history-passwords driver)
                        (store-history-credentials driver)))
  (setf (fake-clock-now (store-history-clock driver)) +history-start-ms+
        (store-history-enrolled driver) 0)
  (values))

;;; The identifiers and the hashes

(defun store-history-pair! (driver model real)
  "MODEL and REAL name one account or session."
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

(defmethod store-history-apply! ((name (eql :provision-subject)) driver arguments)
  (destructuring-bind (&key subject login-name display-name permissions actor request) arguments
    (let* ((service (store-history-service driver))
           (now (service-now service))
           (real (service-identifier service now))
           (outcome (provision-account! (store-history-connection driver)
                                        :subject real :login-name login-name
                                        :display-name display-name
                                        :permissions (store-history-permission-keywords
                                                      permissions)
                                        :event-id (service-identifier service now)
                                        :actor (and actor (store-history-real driver actor))
                                        :request-id request :now now)))
      (when (eq :created outcome) (store-history-pair! driver subject real))
      outcome)))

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

;;; What is observed

(defun store-history-in-model-words (driver row)
  "ROW, a property list of STATE-IN-DATABASE, with the model's identifiers and hashes."
  (alexandria:mappend
   (lambda (entry)
     (destructuring-bind (key . value) entry
       (list key
             (case key
               ((:id :subject :resource :actor) (store-history-model driver value))
               (:password (and value
                               (list (gethash (first value) (store-history-phcs driver) (first value))
                                     (second value))))
               (t value)))))
   (alexandria:plist-alist row)))

(defun store-history-observed (driver)
  "The whole database as PROJECTION shows the model."
  (destructuring-bind (&key accounts sessions events)
      (state-in-database (store-history-connection driver))
    (flet ((words (rows) (mapcar (lambda (row) (store-history-in-model-words driver row)) rows))
           (sorted (rows key) (sort rows #'string< :key (lambda (row) (getf row key)))))
      (append (list :accounts (sorted (words accounts) :subject)
                    :sessions (sorted (words sessions) :id)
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

(defun store-history-check (driver commands cases)
  "Assert that CASES histories of COMMANDS leave the store of DRIVER as they leave the model. Those
histories, the ones of the shrinking too."
  (let ((histories '()))
    (true (check-property
           "a history leaves the real store as it leaves the model, and sound"
           (gen-history commands +store-history-length+)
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
3, and COMMANDS follow. A number after :SUBJECT, :SESSION, :NEW-SESSION or :ACTOR is an identifier,
and what a command lacks is added: the subject and actor 0, its session 2, the right password and the
default lifetimes."
  (let ((defaults '((:rotate-session :session 2 :subject 0 :new-session 4)
                    (:revoke-session :session 2 :subject 0 :actor 0)
                    (:change-password :session 2 :subject 0 :current :right)
                    (:replace-subject :subject 0 :expected-revision 1 :changes () :actor 0)
                    (:read-subject :subject 0)
                    (:authenticate :session 2 :evidence :right :csrf-passes? t)
                    (:sign-in :password :right)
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
                                                              :actor)))
                                           (svref *store-history-uuids* value)
                                           value))))
                         (alexandria:plist-alist arguments))
                        (when (member name '(:rotate-session :revoke-session :change-password
                                             :authenticate))
                          '(:absolute-ms 2592000000 :idle-ms 604800000))
                        (when (member name '(:sign-in :change-password))
                          (list :new-phc (history-phc 9)))
                        (when (member name '(:sign-in :rotate-session :revoke-session
                                             :change-password :replace-subject))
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

;;; The driver can fail

(defun store-history-call-changed (name change function)
  "Call FUNCTION while the function NAME answers what CHANGE, a function of the real one and its
arguments, does."
  (sb-int:encapsulate name 'store-history-change change)
  (unwind-protect (funcall function)
    (sb-int:unencapsulate name 'store-history-change)))

(defun store-history-first-mismatch (driver commands)
  "The HISTORY-MISMATCH of the first of 100 histories of COMMANDS that has one, or NIL."
  (let ((source (make-random-source 1))
        (generator (gen-history commands +store-history-length+)))
    (some (lambda (number)
            (declare (ignore number))
            (handler-case (progn (store-history-replay! driver (funcall generator source)) nil)
              (history-mismatch (condition) condition)))
          (alexandria:iota 100))))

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

(defun store-history-finds (faults commands)
  "Assert that a replay of COMMANDS finds each of FAULTS."
  (dolist (fault faults)
    (call-with-store-history
     (lambda (driver)
       (funcall (cdr fault) driver
                (lambda ()
                  (true (store-history-first-mismatch driver commands) "~A was not found"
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
