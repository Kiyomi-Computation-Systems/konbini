(in-package #:konbini.service.koseki.tests)

;;;; Generated histories of the reference model, their replay against a system under test, and
;;;; the model's state as rows. A history is a list of commands with every input written in,
;;;; so the printed list is its trace (the verification plan, "Reproducible traces"): read it
;;;; back and give it to REPLAY-HISTORY!. CHECK-PROPERTY prints the seed and shrinks it.

(defconstant +history-start-ms+ 1790000000000
  "The time at which every history starts.")

;;; Generating

(defparameter *history-login-names* #("ren" "sora" "aoi")
  "Few, so that a claim is often held.")

(defun draw-subject (state source)
  "The subject of an account of STATE; now and then, or when there is none, an unknown one."
  (let ((accounts (state-accounts state)))
    (if (or (null accounts) (zerop (draw-below source 8)))
        (funcall (gen-uuid) source)
        (account-subject (draw-choice source accounts)))))

(defun draw-target (state source)
  "The arguments that name an account and a revision: mostly its own, else one beside it."
  (let* ((subject (draw-subject state source))
         (account (find subject (state-accounts state) :key #'account-subject :test #'string=)))
    (list :subject subject
          :expected-revision (+ (if account (account-revision account) 1)
                                (draw-weighted source '((8 . 0) (1 . -1) (1 . 1)))))))

(defun draw-permissions (source)
  "ADR 0004's vocabulary has one permission so far."
  (draw-choice source '(() ("admin"))))

(defun history-phc (number &key obsolete?)
  "A well-formed hash of the current profile, or of an accepted OBSOLETE? one, that is no
password's, another for each NUMBER under 1000."
  (format nil "$argon2id$v=19$~A$MDEyMzQ1Njc4OWFiY2RlZg$~3,'0D~A"
          (if obsolete? "m=65536,t=2,p=1" "m=65536,t=3,p=4") number
          (make-string 40 :initial-element #\A)))

(defparameter *history-lifetimes* #((2592000000 604800000) (3600000 3600000))
  "The absolute and the idle lifetime of a running process, in milliseconds: the defaults, and
two that are equal, so that the absolute one ends first for a session in use.")

(defun history-sessions (state)
  "The sessions of STATE as PROJECTION shows them."
  (getf (projection state) :sessions))

(defun session-boundaries (session)
  "The times at which what becomes of SESSION changes, and the last moment before each."
  (let ((issued-at (getf session :issued-at))
        (last-used-at (getf session :last-used-at)))
    (list* (+ last-used-at 60000) (+ last-used-at 60001)
           (alexandria:mappend (lambda (lifetimes)
                                 (destructuring-bind (absolute-ms idle-ms) lifetimes
                                   (list (+ issued-at absolute-ms -1) (+ issued-at absolute-ms)
                                         (+ last-used-at idle-ms -1) (+ last-used-at idle-ms))))
                               (coerce *history-lifetimes* 'list)))))

(defun draw-session (state source)
  "The identifier of a session of STATE: mostly of one at a boundary now, else of one that is
active, else of any; now and then, or when there is none, an unknown one."
  (let* ((sessions (history-sessions state))
         (active (remove-if (lambda (session) (getf session :revoked-at)) sessions))
         (at-boundary (remove-if-not (lambda (session)
                                       (member (state-now state) (session-boundaries session)))
                                     active)))
    (flet ((one-of (sessions) (getf (draw-choice source sessions) :id)))
      (cond ((or (null sessions) (zerop (draw-below source 12))) (funcall (gen-uuid) source))
            ((and at-boundary (plusp (draw-below source 6))) (one-of at-boundary))
            ((and active (plusp (draw-below source 4))) (one-of active))
            (t (one-of sessions))))))

(defun draw-login-name (state source)
  "Mostly the login name of an account of STATE that has a password, else one that may be
nobody's."
  (let ((accounts (remove nil (state-accounts state) :key #'account-password)))
    (if (or (null accounts) (zerop (draw-below source 4)))
        (draw-choice source *history-login-names*)
        (account-login-name (draw-choice source accounts)))))

(defgeneric draw-command (name state source)
  (:documentation "The arguments of a command NAME that is worth trying in STATE, legal or
not, drawn from SOURCE. A package that adds a command to the model adds a method here."))

(defmethod draw-command ((name (eql :create-admin)) state source)
  (list :subject (funcall (gen-uuid) source)
        :login-name (draw-choice source *history-login-names*)
        :phc (history-phc (draw-below source 100) :obsolete? (zerop (draw-below source 3)))))

(defmethod draw-command ((name (eql :provision-subject)) state source)
  (list :subject (funcall (gen-uuid) source)
        :login-name (draw-choice source *history-login-names*)
        :display-name (draw-choice source #("One" "Two"))
        :permissions (draw-permissions source)
        :actor (draw-actor state source)
        :request (funcall (gen-uuid) source)))

(defmethod draw-command ((name (eql :read-subject)) state source)
  (list :subject (draw-subject state source)))

(defun draw-actor (state source)
  "The subject of an account of STATE, or NIL when there is none: who acts."
  (when (state-accounts state)
    (account-subject (draw-choice source (state-accounts state)))))

(defun draw-changes (source)
  "The members of a patch, each there or not."
  (append (when (zerop (draw-below source 2))
            (list :login-name (draw-choice source *history-login-names*)))
          (when (zerop (draw-below source 2))
            (list :display-name (draw-choice source #("One" "Two"))))
          (when (zerop (draw-below source 2))
            (list :permissions (draw-permissions source)))))

(defun draw-demotion (state source)
  "The arguments by which another account with a password, or its own when there is none, takes admin
from a counted administrator, whose revision is the right one: two administrators remove each other
when this is drawn twice. There is such an administrator in STATE."
  (let* ((account (draw-choice source (counted-administrators state)))
         (others (remove account (remove nil (state-accounts state) :key #'account-password))))
    (list :subject (account-subject account) :expected-revision (account-revision account)
          :changes '(:permissions ())
          :actor (account-subject (if others (draw-choice source others) account)))))

(defmethod draw-command ((name (eql :replace-subject)) state source)
  "Now and then the demotion of an administrator, else any patch of any account."
  (append (if (and (counted-administrators state) (zerop (draw-below source 3)))
              (draw-demotion state source)
              (append (draw-target state source)
                      (list :changes (draw-changes source)
                            ;; there is always a principal, as a UUID
                            :actor (draw-subject state source))))
          (list :request (funcall (gen-uuid) source))))

(defmethod draw-command ((name (eql :disable-subject)) state source)
  (draw-target state source))

(defmethod draw-command ((name (eql :enable-subject)) state source)
  (draw-target state source))

(defmethod draw-command ((name (eql :advance-clock)) state source)
  "Mostly to a boundary of an active session that is still to come, and of those often to one
of the first, since a later one passes over the rest."
  (let* ((active (remove-if (lambda (session) (getf session :revoked-at))
                            (history-sessions state)))
         (ahead (sort (remove (state-now state) (alexandria:mappend #'session-boundaries active)
                              :test #'>=)
                      #'<)))
    (list :by-ms (if (or (null ahead) (zerop (draw-below source 3)))
                     ;; the longest is the default idle lifetime, which ends every session
                     (draw-choice source #(1 1000 86400000 604800000 -1000 -1000))
                     (- (if (zerop (draw-below source 2))
                            (draw-choice source ahead)
                            (nth (draw-below source (min 6 (length ahead))) ahead))
                        (state-now state))))))

(defmethod draw-command ((name (eql :sign-in)) state source)
  (list :login-name (draw-login-name state source)
        :password (draw-weighted source '((6 . :right) (1 . :wrong) (1 . :right-and-blocked)))
        :session (funcall (gen-uuid) source)
        :new-phc (history-phc (draw-below source 100))
        :request (funcall (gen-uuid) source)))

(defmethod draw-command ((name (eql :authenticate)) state source)
  (let ((lifetimes (draw-choice source *history-lifetimes*)))
    (list :session (draw-session state source)
          :evidence (draw-weighted source '((8 . :right) (1 . :wrong-secret)
                                            (1 . :unaccepted-key)))
          :csrf-passes? (plusp (draw-below source 6))
          :absolute-ms (first lifetimes) :idle-ms (second lifetimes))))

(defun idle-sessions (state)
  "The sessions of STATE that nobody has revoked and whose default idle lifetime is over."
  (remove-if (lambda (session)
               (or (getf session :revoked-at)
                   (< (state-now state)
                      (+ (getf session :last-used-at) (second (svref *history-lifetimes* 0))))))
             (history-sessions state)))

(defun draw-owned-session (state source)
  "The arguments :SESSION and :SUBJECT: a session, mostly with its own account, else with another's.
It is drawn as DRAW-SESSION does, but often one that has expired: there are few, since the next
authentication revokes it."
  (let* ((idle (idle-sessions state))
         (id (if (and idle (zerop (draw-below source 3)))
                 (getf (draw-choice source idle) :id)
                 (draw-session state source)))
         (session (find id (history-sessions state)
                        :key (lambda (session) (getf session :id)) :test #'string=)))
    (list :session id
          :subject (cond ((null session) (draw-subject state source))
                         ((plusp (draw-below source 6)) (getf session :subject))
                         (t (let ((others (remove (getf session :subject)
                                                  (mapcar #'account-subject (state-accounts state))
                                                  :test #'string=)))
                              (if others
                                  (draw-choice source others)
                                  (funcall (gen-uuid) source))))))))

(defun lifetime-arguments (lifetimes)
  (list :absolute-ms (first lifetimes) :idle-ms (second lifetimes)))

(defmethod draw-command ((name (eql :rotate-session)) state source)
  (append (draw-owned-session state source)
          (list :new-session (funcall (gen-uuid) source))
          (lifetime-arguments (draw-choice source *history-lifetimes*))
          (list :request (funcall (gen-uuid) source))))

(defmethod draw-command ((name (eql :revoke-session)) state source)
  "Mostly the owner's own act, else that of any account, an administrator's."
  (let ((owned (draw-owned-session state source)))
    (append owned
            (list :actor (if (plusp (draw-below source 4))
                             (getf owned :subject)
                             (draw-subject state source)))
            (lifetime-arguments (draw-choice source *history-lifetimes*))
            (list :request (funcall (gen-uuid) source)))))

(defmethod draw-command ((name (eql :change-password)) state source)
  "The lifetimes are always the defaults: production takes them from the running service."
  (append (draw-owned-session state source)
          (list :current (draw-weighted source '((5 . :right) (2 . :wrong)
                                                 (1 . :right-and-blocked)))
                :new-phc (history-phc (draw-below source 100)))
          (lifetime-arguments (svref *history-lifetimes* 0))
          (list :request (funcall (gen-uuid) source))))

(defun gen-history (names max-length)
  "A generator of histories of 1 to MAX-LENGTH commands, each named by one of NAMES, a list of
the commands that the system under test has; one that is there twice is drawn twice as often.
Each command is drawn from the state that the model has reached."
  (let ((names (coerce names 'simple-vector)))
    (lambda (source)
      (nlet next ((remaining (1+ (draw-below source max-length)))
                  (state (initial-state +history-start-ms+))
                  (history '()))
        (if (zerop remaining)
            (nreverse history)
            (let* ((name (draw-choice source names))
                   (command (cons name (draw-command name state source))))
              (next (1- remaining) (values (run-command state command))
                    (cons command history))))))))

;;; Replaying

(define-condition history-mismatch (error)
  ((step :initarg :step :reader history-mismatch-step)
   (command :initarg :command :reader history-mismatch-command)
   (expected :initarg :expected :reader history-mismatch-expected)
   (actual :initarg :actual :reader history-mismatch-actual))
  (:report (lambda (condition stream)
             (format stream "~A, SQLite ~A, SBCL ~A: step ~D, ~S~%  expected ~S~%  actual   ~S"
                     +model-version+ (loaded-sqlite-version) (lisp-implementation-version)
                     (history-mismatch-step condition) (history-mismatch-command condition)
                     (history-mismatch-expected condition)
                     (history-mismatch-actual condition))))
  (:documentation "The first step, counted from 1, at which the model and the system under
test differ, in the outcome or, where that agrees, in the projection."))

(defun replay-history! (history apply! observe)
  "Run HISTORY in the model and in a system under test that starts empty at
+HISTORY-START-MS+, and signal HISTORY-MISMATCH at the first difference. APPLY! is a function
of a command that carries it out through the production port and returns its outcome in the
model's word. OBSERVE is a function of no arguments that returns the whole state as PROJECTION
does. The two are compared after every command, a refused one too, so a write that no effect
names is found, an event as well. Returns the number of steps.

What the driver of a real service must do in the two functions:
- name in GEN-HISTORY only the commands that production has;
- have the clock of the model: +HISTORY-START-MS+ at first, then moved by :ADVANCE-CLOCK alone,
  also backwards;
- map identifiers. A command names accounts and sessions that the generator made up, :SUBJECT,
  :ACTOR, :SESSION and :NEW-SESSION, and production makes its own: APPLY! keeps the pairs, gives
  production's for the model's, and OBSERVE and the outcomes of :AUTHENTICATE and :READ-SUBJECT map
  back, in the subject, resource and actor of an event too. An identifier with no pair, of an
  account or a session that never was, is given as it is. :REQUEST is passed as it is and is not
  mapped;
- sort again. :ACCOUNTS and :SESSIONS are in the order of the model's identifiers, not of
  production's. :EVENTS are in the order appended, which is that of the rowid and not of the time;
- map the password. :PHC and :NEW-PHC are inputs of the model and outputs of production: APPLY!
  enrolls a password of the test's own for each account, and OBSERVE answers the command's text
  for the string it finds. After a :SIGN-IN and a :CHANGE-PASSWORD, a stored string that has no
  pair yet is paired with that command's :NEW-PHC. A login name may move to another account, so the
  password that is right is kept by the account and not by the name;
- make the obsolete hash. When the :PHC of a :CREATE-ADMIN is of an obsolete profile, APPLY!
  replaces the string that production stored by a hash of the same password under that profile, by
  the test's own SQL: no production write makes one;
- present the :PASSWORD of a :SIGN-IN: for :RIGHT the account's own, for :WRONG another, for
  :RIGHT-AND-BLOCKED the account's own in a service on the same database whose blocklist has it.
  For a login name without an account or a password any will do. The :CURRENT of a
  :CHANGE-PASSWORD is the same three. Its lifetimes are those of the running service, which the
  driver compares and cannot give;
- keep the credential of each session and present it for :AUTHENTICATE: for :WRONG-SECRET one with
  the same identifier and another secret, for :UNACCEPTED-KEY the right one with verifier keys that
  lack its generation. A session that never was has a well-formed credential. The generation of the
  current key is \"s2\";
- give the lifetimes and :CSRF-PASSES? of :AUTHENTICATE to AUTHENTICATE-SESSION! as they are;
- answer (:AUTHENTICATED :SUBJECT S :PERMISSIONS P), with P sorted texts in lower case, or
  :AUTHENTICATION-FAILED or :FORBIDDEN; for :SIGN-IN :SIGNED-IN or :AUTHENTICATION-FAILED; for
  :READ-SUBJECT :ACCOUNT and the account as PROJECTION has it, without its password; and for
  :ROTATE-SESSION (:ROTATED :PERMISSIONS P :ISSUED-AT T), from the session that production returns;
- carry out :ROTATE-SESSION, :REVOKE-SESSION and :CHANGE-PASSWORD without an authentication before
  them: they are what follows it, and an authentication could write a touch or revoke;
- keep the budget out of it: the model never refuses for it, so each sign-in comes from a client
  address of its own, or the limits are out of reach, those of the login name's entry too;
- put no real password, secret or canary in a command. The report of a mismatch, the shrunk input
  and the trace print commands as they are;
- judge the effects itself, where they matter. The model's effects are not compared here: they
  say which writes were due, and only the resulting state is looked at."
  (nlet next ((rest history) (step 1) (state (initial-state +history-start-ms+)))
    (if (endp rest)
        (1- step)
        (multiple-value-bind (after outcome) (run-command state (first rest))
          (flet ((compare! (expected actual)
                   (unless (equal expected actual)
                     (error 'history-mismatch :step step :command (first rest)
                                              :expected expected :actual actual))))
            (compare! outcome (funcall apply! (first rest)))
            (compare! (projection after) (funcall observe)))
          (next (rest rest) (1+ step) after)))))

;;; The rows

(defun store-accounts! (connection state)
  "Write the accounts of STATE as rows, by the test's own SQL. No value."
  (dolist (account (state-accounts state) (values))
    (let ((subject (account-subject account)))
      (execute! connection
                "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?)"
                subject (account-login-name account) (account-display-name account)
                (ecase (account-state account) (:active "active") (:disabled "disabled"))
                (account-revision account) (account-created-at account)
                (account-updated-at account))
      (dolist (permission (account-permissions account))
        (execute! connection "INSERT INTO account_permissions (subject, permission) VALUES (?, ?)"
                  subject permission))
      (when (account-password account)
        (execute! connection
                  "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, ?)"
                  subject (first (account-password account)) (second (account-password account)))))))

(defun store-sessions! (connection state)
  "Write the sessions of STATE as rows. The model has no verifier, so each is of zeros. No value."
  (dolist (session (history-sessions state) (values))
    (destructuring-bind (&key id subject generation issued-at last-used-at revoked-at) session
      (execute! connection
                "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms, revoked_at_ms) VALUES (?, ?, zeroblob(32), ?, ?, ?, ?)"
                id subject generation issued-at last-used-at revoked-at))))

(defun store-events! (connection state)
  "Write the audit events of STATE as rows. The model gives an event no identifier, so each has
the number of its place. No value."
  (let ((number 0))
    (dolist (event (getf (projection state) :events) (values))
      (destructuring-bind (&key kind outcome subject resource actor request at) event
        (execute! connection
                  "INSERT INTO audit_events (id, kind, outcome, subject, resource, actor, request_id, occurred_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?, ?)"
                  (format nil "0199d0c5-7a10-7c3e-9f10-~12,'0D" (incf number))
                  (cdr (assoc kind +audit-event-kinds+))
                  (ecase outcome (:succeeded "succeeded"))
                  subject resource actor request at)))))

(defun store-state! (connection state)
  "Write STATE as rows, by the test's own SQL. No value."
  (store-accounts! connection state)
  (store-sessions! connection state)
  (store-events! connection state))

(defun accounts-in-database (connection)
  "The accounts of the database in the form of PROJECTION."
  (mapcar (lambda (row)
            (destructuring-bind (subject login-name display-name state revision created updated)
                row
              (list :subject subject :login-name login-name :display-name display-name
                    :permissions (mapcar #'first
                                         (query-rows connection "SELECT permission FROM account_permissions WHERE subject = ? ORDER BY permission" subject))
                    :state (cond ((string= state "active") :active)
                                 ((string= state "disabled") :disabled)
                                 (t state))
                    :revision revision :created-at created :updated-at updated
                    :password (first (query-rows connection "SELECT phc, version FROM password_credentials WHERE subject = ?" subject)))))
          (query-rows connection "SELECT subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms FROM accounts ORDER BY subject")))

(defun sessions-in-database (connection)
  "The sessions of the database in the form of PROJECTION."
  (mapcar (lambda (row)
            (destructuring-bind (id subject generation issued-at last-used-at revoked-at) row
              (list :id id :subject subject :generation generation :issued-at issued-at
                    :last-used-at last-used-at :revoked-at revoked-at)))
          (query-rows connection "SELECT id, subject, generation, issued_at_ms, last_used_at_ms, revoked_at_ms FROM sessions ORDER BY id")))

(defun events-in-database (connection)
  "The audit events of the database in the form of PROJECTION, in the order appended. A kind or
an outcome that is not known is the text itself."
  (mapcar (lambda (row)
            (destructuring-bind (kind outcome subject resource actor request at) row
              (list :kind (or (car (rassoc kind +audit-event-kinds+ :test #'equal)) kind)
                    :outcome (if (equal "succeeded" outcome) :succeeded outcome)
                    :subject subject :resource resource :actor actor :request request :at at)))
          (query-rows connection "SELECT kind, outcome, subject, resource, actor, request_id, occurred_at_ms FROM audit_events ORDER BY rowid")))

(defun state-in-database (connection)
  "The whole database in the form of PROJECTION, with production's identifiers in their order."
  (list :accounts (accounts-in-database connection)
        :sessions (sessions-in-database connection)
        :events (events-in-database connection)))
