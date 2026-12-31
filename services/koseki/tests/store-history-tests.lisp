(in-package #:konbini.service.koseki.tests)

;;;; The generated histories of the model against Koseki's real store: the driver that the
;;;; docstring of REPLAY-HISTORY! asks for, and the property. The password hash is the fake's. The
;;;; helpers are prefixed STORE-HISTORY-.

(defparameter *store-history-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 4) (:provision-subject . 2) (:sign-in . 8)
                        (:authenticate . 10) (:advance-clock . 5)))
  "The commands of the model that production has, each as often as its weight. A package that
builds another adds it here, with a method of STORE-HISTORY-APPLY!.")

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
sessions, PHCS each stored hash to the model's. PASSWORDS is by login name, CREDENTIALS by the
session's real identifier. OUTCOMES are of every history, the latest first. Its slots change, which is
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
  (setf (fake-clock-now (store-history-clock driver)) +history-start-ms+)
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
    (let ((password (store-history-password
                     (1+ (hash-table-count (store-history-passwords driver))))))
      (multiple-value-bind (outcome reason)
          (create-admin! (store-history-command driver) (store-history-connection driver)
                         :login-name login-name :password-ref (secret password))
        (cond ((eq :done outcome)
               (let ((real (store-history-created-subject driver)))
                 (store-history-pair! driver subject real)
                 (setf (gethash login-name (store-history-passwords driver)) password)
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
                                        :permissions (and permissions
                                                          (list (alexandria:eswitch
                                                                    (permissions :test #'equal)
                                                                  ('("admin") :admin))))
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
    (let* ((own (gethash login-name (store-history-passwords driver)
                         "the password of nobody at all"))
           (service (if (eq :right-and-blocked password)
                        (store-history-blocking driver)
                        (store-history-service driver)))
           (ticket (reserve-attempt! (koseki-attempt-budget service) (store-history-address driver)
                                     :login-name login-name)))
      (multiple-value-bind (issued credential)
          (sign-in! service ticket login-name
                    (make-password (ecase password
                                     ((:right :right-and-blocked) own)
                                     (:wrong "another password than that")))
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
                       :permissions (sort (mapcar #'string-downcase (session-permissions found))
                                          #'string<)))
          (:refuse :authentication-failed)
          (:forbid :forbidden))))))

(defmethod store-history-apply! ((name (eql :advance-clock)) driver arguments)
  "ADVANCE-CLOCK! goes forward only, and the model's clock is set back too."
  (destructuring-bind (&key by-ms) arguments
    (incf (fake-clock-now (store-history-clock driver)) by-ms)
    :advanced))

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

(define-test the-store-is-what-the-model-is-after-every-command
  (call-with-store-history
   (lambda (driver)
     (let ((histories '()))
       (true (check-property
              "a history leaves the real store as it leaves the model, and sound"
              (gen-history *store-history-commands* +store-history-length+)
              (lambda (history)
                (push history histories)
                (and (= (length history) (store-history-replay! driver history))
                     (equal (if (no-active-admin? (history-end history)) '("no-active-admin") '())
                            (mapcar #'finding-name
                                    (verify-invariants (store-history-path driver))))))
              :cases 300))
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

;;; The driver can fail

(defun store-history-call-changed (name change function)
  "Call FUNCTION while the function NAME answers what CHANGE, a function of the real one and its
arguments, does."
  (sb-int:encapsulate name 'store-history-change change)
  (unwind-protect (funcall function)
    (sb-int:unencapsulate name 'store-history-change)))

(defun store-history-first-mismatch (driver)
  "The HISTORY-MISMATCH of the first of 100 histories that has one, or NIL."
  (let ((source (make-random-source 1))
        (generator (gen-history *store-history-commands* +store-history-length+)))
    (some (lambda (number)
            (declare (ignore number))
            (handler-case (progn (store-history-replay! driver (funcall generator source)) nil)
              (history-mismatch (condition) condition)))
          (alexandria:iota 100))))

(defparameter *store-history-faults*
  (flet ((trigger (text)
           (lambda (driver function)
             (execute! (store-history-connection driver)
                       (concatenate 'string "CREATE TRIGGER fault " text))
             (funcall function)))
         (changed (name change)
           (lambda (driver function)
             (declare (ignore driver))
             (store-history-call-changed name change function))))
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

(define-test the-replay-over-the-store-finds-each-defect-planted-in-it
  ;; WATCHED: the driver that compares nothing
  (dolist (fault *store-history-faults*)
    (call-with-store-history
     (lambda (driver)
       (funcall (cdr fault) driver
                (lambda ()
                  (true (store-history-first-mismatch driver) "~A was not found" (car fault))))))))
