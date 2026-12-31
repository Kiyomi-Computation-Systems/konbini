(in-package #:konbini.service.koseki.model.tests)

;;;; The reference model: accounts, passwords, sessions and audit events. A package that adds a
;;;; transition adds a method of APPLY-COMMAND, and a slot of STATE for a machine that is not
;;;; here yet. Each rule names its transition of the Koseki state model.
;;;;
;;;; Not here, each with the package that adds it: principals and what is refused to an API
;;;; token, the validation and normalization of names, setup tokens, API tokens, keys and their
;;;; rotation, idempotency, retention, and deletion with the states deletion-pending and deleted.
;;;; Nor are the events of KAC-05 and KAC-06: the package that builds each of them adds its event
;;;; here, with the principal that is its actor.
;;;;
;;;; A command is one step, so the stale candidate of PWD-05 and the second look of a touch cannot
;;;; occur here: the races are tests of the store. The budgets and the hash slots have none of
;;;; this state and are tested by themselves. A command of a signed-in owner is what follows the
;;;; authentication of its request, which is an :AUTHENTICATE of its own: so it writes no touch and
;;;; no SES-10, and it can still find that the session has ended in between.

(alexandria:define-constant +model-version+ "koseki-reference-model/3" :test #'equal
  :documentation "Named in the report of a replay that fails. A change of a rule raises it.")

(defstruct (account (:copier nil))
  "PERMISSIONS is a sorted list of strings. PASSWORD is NIL or a list of the PHC string and
the version of the credential."
  (subject "" :read-only t)
  (login-name "" :read-only t)
  (display-name "" :read-only t)
  (permissions '() :read-only t)
  (state :active :read-only t)
  (revision 1 :read-only t)
  (created-at 0 :read-only t)
  (updated-at 0 :read-only t)
  (password nil :read-only t))

(defstruct (session (:copier nil))
  "REVOKED-AT is NIL while the session is active. No expiry is stored."
  (id "" :read-only t)
  (subject "" :read-only t)
  (generation "" :read-only t)
  (issued-at 0 :read-only t)
  (last-used-at 0 :read-only t)
  (revoked-at nil :read-only t))

(defstruct (state (:copier nil))
  "NOW in milliseconds; GENERATION the label of the current session key; ACCOUNTS and SESSIONS
in the order of their creation; EVENTS, as AUDIT-EVENT makes them, in the order appended."
  (now 0 :read-only t)
  (generation "" :read-only t)
  (accounts '() :read-only t)
  (sessions '() :read-only t)
  (events '() :read-only t))

(defun initial-state (now &key (generation "s2"))
  "No account, at the time NOW."
  (make-state :now now :generation generation))

(defun account-representation (account)
  "What a reader of ACCOUNT is given (KAC-02): \"the safe Account representation and strong ETag\",
which is made of the revision. It has nothing of the password."
  (list :subject (account-subject account) :login-name (account-login-name account)
        :display-name (account-display-name account)
        :permissions (account-permissions account) :state (account-state account)
        :revision (account-revision account) :created-at (account-created-at account)
        :updated-at (account-updated-at account)))

(defun account-view (account)
  (append (account-representation account) (list :password (account-password account))))

(defun session-view (session)
  (list :id (session-id session) :subject (session-subject session)
        :generation (session-generation session) :issued-at (session-issued-at session)
        :last-used-at (session-last-used-at session) :revoked-at (session-revoked-at session)))

(defun projection (state)
  "What is compared with a system under test, a property list: :ACCOUNTS, a property list for
each in the order of the subject; :SESSIONS, the same in the order of the identifier; and
:EVENTS, in the order in which they were appended."
  (flet ((views (view list key)
           (mapcar view (sort (copy-list list) #'string< :key key))))
    (list :accounts (views #'account-view (state-accounts state) #'account-subject)
          :sessions (views #'session-view (state-sessions state) #'session-id)
          :events (state-events state))))

(defun account-named (state subject)
  "The account of SUBJECT, or NIL."
  (find subject (state-accounts state) :key #'account-subject :test #'string=))

(defun session-identified (state id)
  "The session ID, or NIL."
  (find id (state-sessions state) :key #'session-id :test #'string=))

(defun permission-set (permissions)
  (sort (remove-duplicates permissions :test #'string=) #'string<))

;;; Guards

(defun login-name-held? (state login-name subject)
  "True when an account other than SUBJECT's has LOGIN-NAME, in whatever state (KAC-03)."
  (some (lambda (account)
          (and (string= login-name (account-login-name account))
               (string/= subject (account-subject account))))
        (state-accounts state)))

(defun counted-administrator? (account)
  "Terms: \"active, holds admin, and has a password credential\"."
  (and (eq :active (account-state account))
       (member "admin" (account-permissions account) :test #'string=)
       (account-password account)
       t))

(defun counted-administrators (state)
  (remove-if-not #'counted-administrator? (state-accounts state)))

(defun last-administrator? (state account)
  "True when ACCOUNT is the only counted administrator."
  (and (counted-administrator? account)
       (null (rest (counted-administrators state)))))

(defun no-active-admin? (state)
  "The condition of the warning no_active_admin: an account, and no counted administrator."
  (and (state-accounts state) (null (counted-administrators state))))

;;; Audit events

(defun audit-event (state kind &key subject resource actor request)
  "The event of AUD-01, committed now. SUBJECT is the account it is about, RESOURCE the session, NIL
when the event is of no session, and ACTOR the subject that acted, NIL when no account did. An event
is appended only when its transition commits, so there is one OUTCOME. Only this function knows
the members of an event."
  (list :kind kind :outcome :succeeded :subject subject :resource resource :actor actor
        :request request :at (state-now state)))

(defun provision-event-kinds ()
  "The kinds of the events of a new account: one, also when PWD-01 is applied with KAC-01 (ADR
0014, \"First administrator\", step 5)."
  '(:account-provisioned))

(defun rotation-event-resource (replaced new)
  "Which of the two sessions the one event of SES-03 names, the REPLACED or the NEW: the new one,
so that every session that ever worked is named by the event that made it. The state model does not
say; the question is with the owner, and this function is the one place of the choice."
  (declare (ignore replaced))
  new)

(defun with-aud-01 (count)
  "The effects of COUNT events appended."
  (make-list count :initial-element '(:aud-01 :event)))

;;; The next state

(defun changed-state (state &key (now (state-now state)) (accounts (state-accounts state))
                              (sessions (state-sessions state)) (events '()))
  "STATE with the values given, and EVENTS appended to its own."
  (make-state :now now :generation (state-generation state) :accounts accounts
              :sessions sessions :events (append (state-events state) events)))

(defun state-with (state account)
  "STATE with ACCOUNT in the place of the one with its subject, or added."
  (changed-state state
                 :accounts (if (account-named state (account-subject account))
                               (substitute-if account
                                              (lambda (other)
                                                (string= (account-subject account)
                                                         (account-subject other)))
                                              (state-accounts state))
                               (append (state-accounts state) (list account)))))

(defun changed-account (state account &key (login-name (account-login-name account))
                                        (display-name (account-display-name account))
                                        (permissions (account-permissions account))
                                        (state-name (account-state account)))
  "ACCOUNT with the values given, its revision advanced once, changed now."
  (make-account :subject (account-subject account) :login-name login-name
                :display-name display-name :permissions permissions :state state-name
                :revision (1+ (account-revision account))
                :created-at (account-created-at account) :updated-at (state-now state)
                :password (account-password account)))

(defun account-with-hash (account phc)
  "ACCOUNT with PHC in the place of its hash and the credential's version advanced once. Its
revision and the time of its change stay (PWD-03, PWD-07; invariant 9)."
  (make-account :subject (account-subject account) :login-name (account-login-name account)
                :display-name (account-display-name account)
                :permissions (account-permissions account) :state (account-state account)
                :revision (account-revision account) :created-at (account-created-at account)
                :updated-at (account-updated-at account)
                :password (list phc (1+ (second (account-password account))))))

(defun changed-session (session &key (last-used-at (session-last-used-at session))
                                  (revoked-at (session-revoked-at session)))
  (make-session :id (session-id session) :subject (session-subject session)
                :generation (session-generation session) :issued-at (session-issued-at session)
                :last-used-at last-used-at :revoked-at revoked-at))

(defun state-with-session (state session)
  "STATE with SESSION in the place of the one with its identifier."
  (changed-state state :sessions (substitute session (session-id session) (state-sessions state)
                                             :key #'session-id :test #'string=)))

;;; The commands

(defgeneric apply-command (name state arguments)
  (:documentation "The step of the command NAME with ARGUMENTS, a property list, in STATE: the
next state, the outcome, and the effects, a list of the transitions applied, each a list of its
name and what it wrote. They commit together. What no effect names must not change."))

(defun run-command (state command)
  "The step of COMMAND, a list of a name and its arguments, as APPLY-COMMAND returns it."
  (apply-command (first command) state (rest command)))

(defun created (state &key subject login-name display-name permissions password actor request)
  "KAC-01, with PWD-01 when there is a PASSWORD. ACTOR is the subject of the administrator."
  (assert (null (account-named state subject)) () "A new subject is never one in use.")
  (if (login-name-held? state login-name subject)
      (values state :login-name-conflict '())
      (let ((permissions (permission-set permissions))
            (events (mapcar (lambda (kind)
                              (audit-event state kind :subject subject :actor actor
                                                      :request request))
                            (provision-event-kinds))))
        (values (changed-state (state-with state (make-account
                                                    :subject subject :login-name login-name
                                                    :display-name display-name
                                                    :permissions permissions
                                                    :created-at (state-now state)
                                                    :updated-at (state-now state)
                                                    :password (and password (list password 1))))
                               :events events)
                :created
                (append (list (if permissions
                                  '(:kac-01 :account :permissions)
                                  '(:kac-01 :account)))
                        (and password '((:pwd-01 :password)))
                        (with-aud-01 (length events)))))))

(defmethod apply-command ((name (eql :create-admin)) state arguments)
  "The operator command: an administrator with a password. No account acts and there is no
request. PHC may be of an obsolete profile: it stands for an account of an earlier release."
  (destructuring-bind (&key subject login-name (display-name login-name) phc) arguments
    (created state :subject subject :login-name login-name :display-name display-name
                   :permissions '("admin") :password phc)))

(defmethod apply-command ((name (eql :provision-subject)) state arguments)
  "An account made through the API has no password."
  (destructuring-bind (&key subject login-name display-name permissions actor request) arguments
    (created state :subject subject :login-name login-name :display-name display-name
                   :permissions permissions :actor actor :request request)))

(defmethod apply-command ((name (eql :read-subject)) state arguments)
  "KAC-02: \"Effects: no transition\". The outcome holds what is read. \"An absent identifier
receives account-not-found\"."
  (destructuring-bind (&key subject) arguments
    (let ((account (account-named state subject)))
      (if account
          (values state (cons :account (account-representation account)) '((:kac-02)))
          (values state :account-not-found '())))))

(defun call-with-current-account (state subject expected-revision function)
  "Call FUNCTION with the account of SUBJECT once it is found and EXPECTED-REVISION is its
own; otherwise the refusal. An account deletion-pending would be refused next."
  (let ((account (account-named state subject)))
    (cond ((null account) (values state :account-not-found '()))
          ((/= expected-revision (account-revision account))
           (values state :revision-precondition-failed '()))
          (t (funcall function account)))))

(defun replaced (state account login-name display-name permissions actor request)
  "KAC-03: \"retain active/disabled state, replace governed fields atomically, release any old login
claim, advance revision once, and append one audit event\"; or KAC-04 when nothing differs: \"no
write, revision advance, login-claim change, or audit mutation\". \"The claim is checked before the
last-administrator guard\". The sessions stay: only a disabling or a deletion ends them."
  (let ((permissions (permission-set permissions)))
    (cond ((and (string= login-name (account-login-name account))
                (string= display-name (account-display-name account))
                (equal permissions (account-permissions account)))
           (values state :unchanged '((:kac-04))))
          ((login-name-held? state login-name (account-subject account))
           (values state :login-name-conflict '()))
          ((and (last-administrator? state account)
                (not (member "admin" permissions :test #'string=)))
           (values state :last-admin '()))
          (t (values (changed-state
                      (state-with state
                        (changed-account state account :login-name login-name
                                                       :display-name display-name
                                                       :permissions permissions))
                      :events (list (audit-event state :account-changed
                                                 :subject (account-subject account) :actor actor
                                                 :request request)))
                     :updated
                     (cons (if (equal permissions (account-permissions account))
                               '(:kac-03 :account)
                               '(:kac-03 :account :permissions))
                           (with-aud-01 1)))))))

(defmethod apply-command ((name (eql :replace-subject)) state arguments)
  "CHANGES has the members of the patch; one that is absent stays as it is. ACTOR is the subject of
the principal: an administrator, or the owner of the account, whose patch has a display name alone
(\"an owner may change only display_name\", which the request's validation holds and not this)."
  (destructuring-bind (&key subject expected-revision changes actor request) arguments
    (call-with-current-account
     state subject expected-revision
     (lambda (account)
       (destructuring-bind (&key (login-name (account-login-name account))
                              (display-name (account-display-name account))
                              (permissions (account-permissions account)))
           changes
         (replaced state account login-name display-name permissions actor request))))))

(defun sessions-revoked (state subject)
  "SES-05: the sessions of STATE with every active one of SUBJECT revoked now, expired or not."
  (mapcar (lambda (session)
            (if (and (string= subject (session-subject session))
                     (null (session-revoked-at session)))
                (changed-session session :revoked-at (state-now state))
                session))
          (state-sessions state)))

(defun disabled (state account)
  "KAC-05, with SES-05 when ACCOUNT has an active session."
  (let ((sessions (sessions-revoked state (account-subject account))))
    (values (changed-state (state-with state
                             (changed-account state account :state-name :disabled))
                           :sessions sessions)
            :disabled
            (if (equal sessions (state-sessions state))
                '((:kac-05 :account))
                '((:kac-05 :account) (:ses-05 :session))))))

(defmethod apply-command ((name (eql :disable-subject)) state arguments)
  "KAC-05, or KAC-04 for an account that is disabled."
  (destructuring-bind (&key subject expected-revision) arguments
    (call-with-current-account
     state subject expected-revision
     (lambda (account)
       (cond ((eq :disabled (account-state account)) (values state :unchanged '((:kac-04))))
             ((last-administrator? state account) (values state :last-admin '()))
             (t (disabled state account)))))))

(defmethod apply-command ((name (eql :enable-subject)) state arguments)
  "KAC-06, or KAC-04 for an account that is active."
  (destructuring-bind (&key subject expected-revision) arguments
    (call-with-current-account
     state subject expected-revision
     (lambda (account)
       (if (eq :active (account-state account))
           (values state :unchanged '((:kac-04)))
           (values (state-with state (changed-account state account :state-name :active))
                   :enabled '((:kac-06 :account))))))))

;;; Signing in

(defun current-profile? (phc)
  "True when PHC is a hash of ADR 0004's profile. Every other profile a history uses is accepted
and obsolete."
  (eql 0 (search "$argon2id$v=19$m=65536,t=3,p=4$" phc)))

(defun password-accepted? (account password)
  "PWD-02's guards 1 to 3 for ACCOUNT, NIL for a login name that nobody holds, and PASSWORD:
:RIGHT is the account's own, :WRONG another, and :RIGHT-AND-BLOCKED its own, put on the blocklist
since it was enrolled."
  (and (ecase password
         (:right t)
         ((:wrong :right-and-blocked) nil))
       account
       (account-password account)
       (eq :active (account-state account))))

(defun issued (state account id request)
  "SES-01: STATE with the new session ID of ACCOUNT, and its event."
  (assert (null (session-identified state id)) () "A new session is never one in use.")
  (let ((subject (account-subject account))
        (now (state-now state)))
    (changed-state state
                   :sessions (append (state-sessions state)
                                     (list (make-session :id id :subject subject
                                                         :generation (state-generation state)
                                                         :issued-at now :last-used-at now)))
                   :events (list (audit-event state :session-issued
                                              :subject subject :resource id :actor subject
                                              :request request)))))

(defun rehashed (state account phc request)
  "PWD-03: STATE with PHC in the place of the obsolete hash of ACCOUNT, and its event."
  (changed-state (state-with state (account-with-hash account phc))
                 :events (list (audit-event state :password-rehashed
                                            :subject (account-subject account)
                                            :actor (account-subject account)
                                            :request request))))

(defmethod apply-command ((name (eql :sign-in)) state arguments)
  "PWD-02 or, for an obsolete profile, PWD-03, each with SES-01; otherwise PWD-05, with one
outcome whatever the guard. SESSION is the identifier of the session that a success issues, and
NEW-PHC the replacement of an obsolete hash, given whether it is needed or not."
  (destructuring-bind (&key login-name password session new-phc request) arguments
    (let ((account (find login-name (state-accounts state)
                         :key #'account-login-name :test #'string=)))
      (cond ((not (password-accepted? account password))
             (values state :authentication-failed '((:pwd-05))))
            ((current-profile? (first (account-password account)))
             (values (issued state account session request) :signed-in
                     (append '((:pwd-02) (:ses-01 :session)) (with-aud-01 1))))
            (t (values (issued (rehashed state account new-phc request) account session request)
                       :signed-in
                       (append '((:pwd-03 :password)) (with-aud-01 1)
                               '((:ses-01 :session)) (with-aud-01 1))))))))

;;; Presenting a session

(defun effective? (session now absolute-ms idle-ms)
  "\"Session effectiveness\", as it is written there."
  (and (< now (+ (session-issued-at session) absolute-ms))
       (< now (+ (session-last-used-at session) idle-ms))))

(defun touch-due? (session now)
  "SES-02: \"more than 60 seconds before now\"."
  (> (- now (session-last-used-at session)) 60000))

(defun authenticated (state account session)
  "SES-02: the outcome holds what the request context does, the permissions of this moment."
  (let ((now (state-now state))
        (outcome (list :authenticated :subject (account-subject account)
                                      :permissions (account-permissions account))))
    (if (touch-due? session now)
        (values (state-with-session state (changed-session session :last-used-at now))
                outcome '((:ses-02 :session)))
        (values state outcome '((:ses-02))))))

(defmethod apply-command ((name (eql :authenticate)) state arguments)
  "SES-02, or SES-06, with SES-10 when expiry is the guard that failed. EVIDENCE is :RIGHT, or
:WRONG-SECRET, or :UNACCEPTED-KEY for a verifier of a generation that the process does not accept.
ABSOLUTE-MS and IDLE-MS are the lifetimes of the running process. CSRF-PASSES? is true for a safe
request."
  (destructuring-bind (&key session evidence csrf-passes? absolute-ms idle-ms) arguments
    (let* ((found (session-identified state session))
           (account (and found (account-named state (session-subject found))))
           (verified? (ecase evidence
                        (:right (and found t))
                        ((:wrong-secret :unaccepted-key) nil))))
      (cond ((or (not verified?) (session-revoked-at found))
             (values state :authentication-failed '((:ses-06))))
            ((not (effective? found (state-now state) absolute-ms idle-ms))
             (values (state-with-session state
                       (changed-session found :revoked-at (state-now state)))
                     :authentication-failed '((:ses-06) (:ses-10 :session))))
            ;; the rule's guard; no history gets here, since SES-05 has revoked the session
            ((not (eq :active (account-state account)))
             (values state :authentication-failed '((:ses-06))))
            ((not csrf-passes?) (values state :forbidden '()))
            (t (authenticated state account found))))))

;;; What a signed-in owner does to sessions and to the password

(defun live? (state session absolute-ms idle-ms)
  "Terms: \"active (not revoked, not consumed) and not expired at the controlled now\"."
  (and (null (session-revoked-at session))
       (effective? session (state-now state) absolute-ms idle-ms)))

(defun live-session-of (state id subject absolute-ms idle-ms)
  "The session ID when it is SUBJECT's and live, else NIL."
  (let ((session (session-identified state id)))
    (and session
         (string= subject (session-subject session))
         (live? state session absolute-ms idle-ms)
         session)))

(defun active-account (state subject)
  "The account of SUBJECT when it is active, else NIL."
  (let ((account (account-named state subject)))
    (and account (eq :active (account-state account)) account)))

(defun rotated (state old id request)
  "SES-03: \"create one new current-generation session, revoke the old session, and append one safe
session-rotated audit event, in one transaction\". \"Its issue time is copied from the old session
and its last-used time is now\"; \"do not set the issue time to now\"."
  (assert (null (session-identified state id)) () "A new session is never one in use.")
  (let* ((now (state-now state))
         (subject (session-subject old))
         (revoked (state-with-session state (changed-session old :revoked-at now))))
    (changed-state revoked
                   :sessions (append (state-sessions revoked)
                                     (list (make-session :id id :subject subject
                                                         :generation (state-generation state)
                                                         :issued-at (session-issued-at old)
                                                         :last-used-at now)))
                   :events (list (audit-event state :session-rotated
                                              :subject subject
                                              :resource (rotation-event-resource
                                                         (session-id old) id)
                                              :actor subject :request request)))))

(defmethod apply-command ((name (eql :rotate-session)) state arguments)
  "SES-03, whose guard is \"the session is effective and the account active\". SESSION of SUBJECT is
what the authentication of the request found, and NEW-SESSION the identifier of its replacement. \"A
retry carries the old, now revoked, session, so it gets authentication-failed\". The outcome holds
the permissions of this moment and the issue time, from which the cookie's Max-Age is made."
  (destructuring-bind (&key session subject new-session absolute-ms idle-ms request) arguments
    (let ((old (live-session-of state session subject absolute-ms idle-ms))
          (account (active-account state subject)))
      (if (and old account)
          (values (rotated state old new-session request)
                  (list :rotated :permissions (account-permissions account)
                                 :issued-at (session-issued-at old))
                  (cons '(:ses-03 :session) (with-aud-01 1)))
          (values state :authentication-failed '())))))

(defmethod apply-command ((name (eql :revoke-session)) state arguments)
  "SES-04: \"mark it revoked once and append a safe audit event\". \"An owned session that is already
revoked or expired returns unchanged with no write. An absent or foreign identifier returns
not-found\". SUBJECT is the one the route names, the owner's own or the administrator's choice, and
ACTOR the subject of the principal. \"Revoking the current session is sign-out\", the same
transition; the cookie is no state."
  (destructuring-bind (&key session subject actor absolute-ms idle-ms request) arguments
    (let ((found (session-identified state session)))
      (cond ((or (null found) (string/= subject (session-subject found)))
             (values state :not-found '()))
            ((not (live? state found absolute-ms idle-ms)) (values state :unchanged '()))
            (t (values (changed-state
                        (state-with-session state
                          (changed-session found :revoked-at (state-now state)))
                        :events (list (audit-event state :session-revoked
                                                   :subject subject :resource session :actor actor
                                                   :request request)))
                       :revoked
                       (cons '(:ses-04 :session) (with-aud-01 1))))))))

(defun password-changed (state account phc request)
  "PWD-07: \"install the precomputed PHC string, advance credential version, apply SES-05 (which
revokes the authorizing session too), and append one safe password-change audit event atomically.
Issue no session\". Neither the revision nor the time of the account's change moves (invariant 9)."
  (let ((subject (account-subject account)))
    (changed-state (state-with state (account-with-hash account phc))
                   :sessions (sessions-revoked state subject)
                   :events (list (audit-event state :password-changed
                                              :subject subject :actor subject
                                              :request request)))))

(defmethod apply-command ((name (eql :change-password)) state arguments)
  "PWD-07 for the owner SUBJECT, signed in with SESSION; NEW-PHC is the hash of a new password that
passed the policy. CURRENT is as the PASSWORD of a :SIGN-IN. Otherwise PWD-05. The guards in the
order in which they are met: the account, before anything is hashed; the current password (\"a wrong
current password is PWD-05 with current-password-rejected\"); then, in the final transaction, the
session (\"no longer active is PWD-05 with authentication-failed\"). So a wrong password with an
ended session is rejected for the password."
  (destructuring-bind (&key subject session current new-phc absolute-ms idle-ms request) arguments
    (let ((account (active-account state subject)))
      (cond ((not (and account (account-password account)))
             (values state :authentication-failed '((:pwd-05))))
            ((not (password-accepted? account current))
             (values state :current-password-rejected '((:pwd-05))))
            ((not (live-session-of state session subject absolute-ms idle-ms))
             (values state :authentication-failed '((:pwd-05))))
            (t (values (password-changed state account new-phc request) :password-changed
                       (append '((:pwd-07 :password) (:ses-05 :session)) (with-aud-01 1))))))))

;;; Time

(defmethod apply-command ((name (eql :advance-clock)) state arguments)
  "Time passes and nothing else happens. BY-MS below zero is a clock set back."
  (destructuring-bind (&key by-ms) arguments
    (values (changed-state state :now (+ (state-now state) by-ms)) :advanced '())))
