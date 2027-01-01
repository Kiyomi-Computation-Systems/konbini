(in-package #:konbini.service.koseki.model.tests)

;;;; The reference model: accounts, passwords, setup tokens, sessions, API tokens, audit events, the
;;;; records of keyed operations, deletions with their tombstones, what the participants hold, and the
;;;; reconciliation of the two at a start and by purge-unknown-subjects. A
;;;; package that adds a transition adds a method of APPLY-COMMAND, and a slot of STATE for a machine that
;;;; is not here yet. Each rule names its transition of the Koseki state model.
;;;;
;;;; Not here, each with the package that adds it: principals and what is refused to an API
;;;; token, and the validation and normalization of names. PST-04
;;;; and TOK-05 have no command: a setup token is revoked by a newer one, by the disabling of its account or
;;;; by its deletion, and by nothing else.
;;;;
;;;; The databases are files that an operator can copy and replace by an older copy, each by itself. Only
;;;; then do the participants and the tombstones disagree, so the commands of the reconciliation come with
;;;; :COPY-DATABASE and :REPLACE-DATABASE. :END-WORKER and :BOOT are a process of this service alone, as its
;;;; store is tested; :START is that of the whole application, which reconciles.
;;;;
;;;; The work on one deletion, DEL-02 to DEL-10, is the machine of deletion-model.lisp; here are its
;;;; admission, its finalization, several of them side by side with one worker, and the end of a process.
;;;; A maintenance run is one step, so its batches and what happens between two of them are tests of
;;;; the store and of the worker. So is when a run is due: a command says that one happens now.
;;;;
;;;; A command is one step, so the stale candidate of PWD-05 and of PST-03 and the second look of a
;;;; touch cannot occur here: the races are tests of the store. The budgets and the hash slots have none of
;;;; this state and are tested by themselves. A command of a signed-in owner is what follows the
;;;; authentication of its request, which is an :AUTHENTICATE of its own: so it writes no touch and
;;;; no SES-10, and it can still find that the session has ended in between.

(alexandria:define-constant +model-version+ "koseki-reference-model/7" :test #'equal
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

;;; The verifier keys. The state model "sees only generation IDs"; a key that was replaced under its old
;;; label (the owner, 2026-12-31) needs a name for the key itself. So a key is named here by its label, or
;;; by its label, a tilde and more for another key under the same label.

(defun key-label (key)
  "The generation label of KEY."
  (subseq key 0 (position #\~ key)))

(defstruct (session (:copier nil))
  "REVOKED-AT is NIL while the session is active. No expiry is stored. GENERATION is the key that made its
verifier, of which a row shows the label."
  (id "" :read-only t)
  (subject "" :read-only t)
  (generation "" :read-only t)
  (issued-at 0 :read-only t)
  (last-used-at 0 :read-only t)
  (revoked-at nil :read-only t))

(defstruct (setup-token (:copier nil))
  "\"The persisted state is active, consumed, or revoked\": active while CONSUMED-AT and REVOKED-AT
are both NIL. Its expiry is stored. GENERATION is a key, as in a SESSION."
  (id "" :read-only t)
  (subject "" :read-only t)
  (generation "" :read-only t)
  (issued-at 0 :read-only t)
  (expires-at 0 :read-only t)
  (consumed-at nil :read-only t)
  (revoked-at nil :read-only t))

(defstruct (api-token (:copier nil))
  "PERMISSIONS is the fixed grant, a sorted list of strings. LABEL may be NIL, LAST-USED-AT is NIL
until the first use, EXPIRES-AT for a token that never expires, and REVOKED-AT while it is active.
GENERATION is a key, as in a SESSION."
  (id "" :read-only t)
  (subject "" :read-only t)
  (label nil :read-only t)
  (permissions '() :read-only t)
  (generation "" :read-only t)
  (issued-at 0 :read-only t)
  (last-used-at nil :read-only t)
  (expires-at nil :read-only t)
  (revoked-at nil :read-only t))

(defstruct (record (:copier nil))
  "The record of one keyed success. Its scope is \"subject, method, canonical path, and operation\":
CALLER, OPERATION, the name of the command, and TARGET, the identifier that the path holds or NIL; the
method is always the same. REQUEST is what else the request said, ANSWER the outcome of a replay, and
ABOUT the subject of the account that the stored response or the path names, or NIL."
  (caller "" :read-only t)
  (operation nil :read-only t)
  (target nil :read-only t)
  (key "" :read-only t)
  (request '() :read-only t)
  (stored-at 0 :read-only t)
  (about nil :read-only t)
  (answer nil :read-only t))

(defstruct (acceptance (:copier nil))
  "What a start stored of one accepted generation: the PURPOSE of its KEY, :SESSION or :TOKEN, and since
when."
  (purpose nil :read-only t)
  (key "" :read-only t)
  (accepted-at 0 :read-only t))

(defstruct (deletion (:copier nil))
  "One deletion operation: its identifier, the SUBJECT, its TRIGGER, :ADMINISTRATOR, :OWNER or
:RECONCILIATION, when it was admitted, and WORK, its state as RUN-WORK-COMMAND has it. What WORK says of the
process is made up to date by WORK-NOW."
  (id "" :read-only t)
  (subject "" :read-only t)
  (trigger nil :read-only t)
  (created-at 0 :read-only t)
  (work '() :read-only t))

(defstruct (tombstone (:copier nil))
  "\"The minimal tombstone (subject ID, deletion operation ID, completion time)\"."
  (subject "" :read-only t)
  (operation "" :read-only t)
  (deleted-at 0 :read-only t))

(defstruct (state (:copier nil))
  "NOW in milliseconds; SESSION-KEYS and TOKEN-KEYS the keys that the running process accepts, the
current one first and at most one before it; ACCEPTED the ACCEPTANCEs that the last start stored, none
for a database that no start of this release has seen; ACCOUNTS, SESSIONS, SETUP-TOKENS, API-TOKENS and
RECORDS in the order of their creation;
EVENTS, as AUDIT-EVENT makes them, in the order appended; DELETIONS and TOMBSTONES in the order of their
creation; RECEIPTS, what the participants' databases hold, a list of (PARTICIPANT SUBJECT OPERATION) for
each purge that one committed, one at most for a participant and a subject; DATA, which subjects each has
rows of, a list of (PARTICIPANT SUBJECT); DATABASES, the participants whose database file exists; COPIES,
what an operator has put aside, a list of (NAME DATABASE . PART) with a PART of DATABASE-PART; and WORKER,
what the running process knows and no row tells: a property list of its :GENERATION, a number, whether it is
:RUNNING?, its :BUILD, the participants it contains, its :LIMIT of the failures, its :FREE-RECOVERY-LIMIT, and
:HELD, NIL or a list of the operation whose lease its worker holds and the token."
  (now 0 :read-only t)
  (session-keys '() :read-only t)
  (token-keys '() :read-only t)
  (accepted '() :read-only t)
  (accounts '() :read-only t)
  (sessions '() :read-only t)
  (setup-tokens '() :read-only t)
  (api-tokens '() :read-only t)
  (records '() :read-only t)
  (events '() :read-only t)
  (deletions '() :read-only t)
  (tombstones '() :read-only t)
  (receipts '() :read-only t)
  (data '() :read-only t)
  (databases '() :read-only t)
  (copies '() :read-only t)
  (worker '() :read-only t))

(defun initial-state (now &key (session-keys '("s2")) (token-keys '("t2")) (build '("archives"))
                            (databases build) (limit 2) (free-recovery-limit 1))
  "No account, at the time NOW, in a process that accepts SESSION-KEYS and TOKEN-KEYS and has stored
nothing of them, with the participants BUILD, of which DATABASES have a file, and the limits of a deletion
LIMIT and FREE-RECOVERY-LIMIT."
  (make-state :now now :session-keys session-keys :token-keys token-keys
              :databases databases
              :worker (list :generation 1 :running? t :build build :limit limit
                            :free-recovery-limit free-recovery-limit :held nil)))

(defun state-keys (state purpose)
  "The keys that STATE accepts for PURPOSE, the current one first."
  (ecase purpose
    (:session (state-session-keys state))
    (:token (state-token-keys state))))

(defun current-key (state purpose)
  "\"New artifacts always use the new current generation\"."
  (first (state-keys state purpose)))

(defun verifiable? (state purpose key)
  "True when a verifier that KEY made can be verified: \"at most current and previous verifier generations
authenticate artifacts\" (invariant 16)."
  (and (member key (state-keys state purpose) :test #'string=) t))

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
        :generation (key-label (session-generation session)) :issued-at (session-issued-at session)
        :last-used-at (session-last-used-at session) :revoked-at (session-revoked-at session)))

(defun setup-token-metadata (token)
  "What an administrator is told of TOKEN beside its text: \"key generation, issue time, and expiry\"."
  (list :id (setup-token-id token) :subject (setup-token-subject token)
        :generation (key-label (setup-token-generation token)) :issued-at (setup-token-issued-at token)
        :expires-at (setup-token-expires-at token)))

(defun setup-token-view (token)
  (append (setup-token-metadata token)
          (list :consumed-at (setup-token-consumed-at token)
                :revoked-at (setup-token-revoked-at token))))

(defun api-token-view (token)
  (list :id (api-token-id token) :subject (api-token-subject token) :label (api-token-label token)
        :permissions (api-token-permissions token)
        :generation (key-label (api-token-generation token)) :issued-at (api-token-issued-at token)
        :last-used-at (api-token-last-used-at token)
        :expires-at (api-token-expires-at token) :revoked-at (api-token-revoked-at token)))

(defun record-view (record)
  (list :caller (record-caller record) :operation (record-operation record)
        :target (record-target record) :key (record-key record)
        :stored-at (record-stored-at record) :about (record-about record)))

(defun deletion-representation (deletion)
  "What an administrator reads of DELETION: \"safe timestamps, and no participant secret\", and neither the
token nor the generation of a lease."
  (let ((work (deletion-work deletion)))
    (list* :id (deletion-id deletion) :subject (deletion-subject deletion)
           :trigger (deletion-trigger deletion) :created-at (deletion-created-at deletion)
           (mapcan (lambda (key) (list key (getf work key)))
                   '(:state :attempts :finalization-failures :process-recoveries :next-due :reason
                     :completed-at :participants)))))

(defun deletion-view (deletion)
  (append (deletion-representation deletion)
          (mapcan (lambda (key) (list key (getf (deletion-work deletion) key)))
                  '(:token :expires-at :lease-generation))))

(defun tombstone-view (tombstone)
  (list :subject (tombstone-subject tombstone) :operation (tombstone-operation tombstone)
        :deleted-at (tombstone-deleted-at tombstone)))

(defun acceptance-view (acceptance)
  "The label, and the key itself: a stored digest tells one key from another under the same label."
  (list :purpose (acceptance-purpose acceptance) :generation (key-label (acceptance-key acceptance))
        :key (acceptance-key acceptance) :accepted-at (acceptance-accepted-at acceptance)))

(defun acceptance-order (acceptance)
  "The text by which the accepted generations are sorted."
  (format nil "~A ~A" (acceptance-purpose acceptance) (key-label (acceptance-key acceptance))))

(defun record-order (record)
  "The text by which the records are sorted."
  (format nil "~A ~A ~A ~A" (record-caller record) (record-operation record)
          (record-target record) (record-key record)))

(defun projection (state)
  "What is compared with a system under test, a property list: :ACCOUNTS, a property list for
each in the order of the subject; :SESSIONS, :SETUP-TOKENS and :API-TOKENS, the same in the order of the
identifier; :RECORDS, the same in the order of RECORD-ORDER, without the request and the answer;
:GENERATIONS, the accepted ones that are stored, in the order of ACCEPTANCE-ORDER; :DELETIONS in the order
of the identifier, :TOMBSTONES and :RECEIPTS in that of the subject; and :EVENTS, in the order in which they
were appended."
  (flet ((views (view list key)
           (mapcar view (sort (copy-list list) #'string< :key key))))
    (list :accounts (views #'account-view (state-accounts state) #'account-subject)
          :sessions (views #'session-view (state-sessions state) #'session-id)
          :setup-tokens (views #'setup-token-view (state-setup-tokens state) #'setup-token-id)
          :api-tokens (views #'api-token-view (state-api-tokens state) #'api-token-id)
          :records (views #'record-view (state-records state) #'record-order)
          :generations (views #'acceptance-view (state-accepted state) #'acceptance-order)
          :deletions (views #'deletion-view (state-deletions state) #'deletion-id)
          :tombstones (views #'tombstone-view (state-tombstones state) #'tombstone-subject)
          :receipts (views #'identity (state-receipts state) #'second)
          :events (state-events state))))

(defun account-named (state subject)
  "The account of SUBJECT, or NIL."
  (find subject (state-accounts state) :key #'account-subject :test #'string=))

(defun session-identified (state id)
  "The session ID, or NIL."
  (find id (state-sessions state) :key #'session-id :test #'string=))

(defun setup-token-identified (state id)
  "The setup token ID, or NIL."
  (find id (state-setup-tokens state) :key #'setup-token-id :test #'string=))

(defun api-token-identified (state id)
  "The API token ID, or NIL."
  (find id (state-api-tokens state) :key #'api-token-id :test #'string=))

(defun deletion-identified (state id)
  "The deletion operation ID, or NIL."
  (find id (state-deletions state) :key #'deletion-id :test #'string=))

(defun deletion-of (state subject)
  "The deletion operation of SUBJECT, or NIL: \"a subject has at most one deletion operation\"."
  (find subject (state-deletions state) :key #'deletion-subject :test #'string=))

(defun tombstone-of (state subject)
  "The tombstone of SUBJECT, or NIL. Its account is then in the state deleted, and has no row."
  (find subject (state-tombstones state) :key #'tombstone-subject :test #'string=))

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
  "The condition of the warning no_active_admin: an account, a deleted one too, and no counted
administrator."
  (and (or (state-accounts state) (state-tombstones state)) (null (counted-administrators state))))

;;; Audit events

(defun audit-event (state kind &key subject resource actor request)
  "The event of AUD-01, committed now. SUBJECT is the account it is about, RESOURCE the session or
the token, NIL when the event is of neither, and ACTOR the subject that acted, NIL when no account did. An event
is appended only when its transition commits, so there is one OUTCOME. Only this function knows
the members of an event."
  (list :kind kind :outcome :succeeded :subject subject :resource resource :actor actor
        :request request :at (state-now state)))

(defun provision-event-kinds ()
  "The kinds of the events of a new account: one, also when PWD-01 is applied with KAC-01 (ADR
0014, \"First administrator\", step 5)."
  '(:account-provisioned))

(defun rotation-event-resource (replaced new)
  "Which of the two the one event of SES-03, for a session, or of TOK-03, for an API token, names, the
REPLACED or the NEW: the new one, so that every credential that ever worked is named by the event
that made it. The state model does not say; the question is with the owner, and this function is the
one place of the choice, for both."
  (declare (ignore replaced))
  new)

(defun with-aud-01 (count)
  "The effects of COUNT events appended."
  (make-list count :initial-element '(:aud-01 :event)))

;;; The next state

(defun changed-state (state &key (now (state-now state)) (accounts (state-accounts state))
                              (sessions (state-sessions state))
                              (setup-tokens (state-setup-tokens state))
                              (api-tokens (state-api-tokens state))
                              (records (state-records state))
                              (session-keys (state-session-keys state))
                              (token-keys (state-token-keys state))
                              (accepted (state-accepted state))
                              (deletions (state-deletions state))
                              (tombstones (state-tombstones state))
                              (receipts (state-receipts state)) (data (state-data state))
                              (databases (state-databases state)) (copies (state-copies state))
                              (worker (state-worker state))
                              (kept-events (state-events state)) (events '()))
  "STATE with the values given, and EVENTS appended to KEPT-EVENTS, those that it has."
  (make-state :now now :session-keys session-keys :token-keys token-keys :accepted accepted
              :accounts accounts :sessions sessions :setup-tokens setup-tokens
              :api-tokens api-tokens :records records :deletions deletions :tombstones tombstones
              :receipts receipts :data data :databases databases :copies copies
              :worker worker :events (append kept-events events)))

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
  "ACCOUNT with PHC in the place of its hash, if any, and the credential's version advanced once: the
first is 1 (PWD-01). Its revision and the time of its change stay (PWD-03, PWD-04, PWD-07; invariant
9)."
  (make-account :subject (account-subject account) :login-name (account-login-name account)
                :display-name (account-display-name account)
                :permissions (account-permissions account) :state (account-state account)
                :revision (account-revision account) :created-at (account-created-at account)
                :updated-at (account-updated-at account)
                :password (list phc (1+ (or (second (account-password account)) 0)))))

(defun changed-session (session &key (last-used-at (session-last-used-at session))
                                  (revoked-at (session-revoked-at session)))
  (make-session :id (session-id session) :subject (session-subject session)
                :generation (session-generation session) :issued-at (session-issued-at session)
                :last-used-at last-used-at :revoked-at revoked-at))

(defun changed-api-token (token &key (last-used-at (api-token-last-used-at token))
                                  (revoked-at (api-token-revoked-at token)))
  (make-api-token :id (api-token-id token) :subject (api-token-subject token)
                  :label (api-token-label token) :permissions (api-token-permissions token)
                  :generation (api-token-generation token) :issued-at (api-token-issued-at token)
                  :last-used-at last-used-at :expires-at (api-token-expires-at token)
                  :revoked-at revoked-at))

(defun changed-setup-token (token &key (consumed-at (setup-token-consumed-at token))
                                    (revoked-at (setup-token-revoked-at token)))
  (make-setup-token :id (setup-token-id token) :subject (setup-token-subject token)
                    :generation (setup-token-generation token)
                    :issued-at (setup-token-issued-at token)
                    :expires-at (setup-token-expires-at token)
                    :consumed-at consumed-at :revoked-at revoked-at))

(defun state-with-api-token (state token)
  "STATE with TOKEN in the place of the one with its identifier."
  (changed-state state :api-tokens (substitute token (api-token-id token) (state-api-tokens state)
                                               :key #'api-token-id :test #'string=)))

(defun state-with-session (state session)
  "STATE with SESSION in the place of the one with its identifier."
  (changed-state state :sessions (substitute session (session-id session) (state-sessions state)
                                             :key #'session-id :test #'string=)))

;;; The records of keyed operations (the idempotency record machine; ADR 0003)

(defun record-inside-window (state caller operation target key)
  "The record of this name, or NIL when there is none or it has expired: \"stored 24 hours or more
before now\". Invariant 28."
  (find-if (lambda (record)
             (and (equal (list caller operation target key)
                         (list (record-caller record) (record-operation record)
                               (record-target record) (record-key record)))
                  (< (- (state-now state) (record-stored-at record)) 86400000)))
           (state-records state)))

(defun state-with-record (state record)
  "STATE with RECORD: \"a success with the key of an expired record replaces it with a new one\"."
  (changed-state state :records (append (remove (record-order record) (state-records state)
                                                :key #'record-order :test #'string=)
                                        (list record))))

(defun call-with-key (state name request replayed function)
  "The step of a keyed operation. NAME is a list of the caller, the operation, the target and the key,
which is NIL for a request without one. With a record of the NAME inside the window nothing happens:
the same REQUEST gets the record's answer, with the effects REPLAYED, and another is
idempotency-key-reused. Otherwise it is the step of FUNCTION, which returns, after the three values of a
step, for a success alone the answer of a replay and the subject it is about or NIL. \"Koseki stores an
idempotency record for each keyed operation that succeeds\"."
  (destructuring-bind (caller operation target key) name
    (let ((found (and key (record-inside-window state caller operation target key))))
      (cond ((null found)
             (multiple-value-bind (next outcome effects answer about) (funcall function)
               (if (and key answer)
                   (values (state-with-record next (make-record :caller caller :operation operation
                                                          :target target :key key
                                                          :request request
                                                          :stored-at (state-now state)
                                                          :about about :answer answer))
                           outcome (append effects '((:adr-0003 :record))))
                   (values next outcome effects))))
            ((equal request (record-request found)) (values state (record-answer found) replayed))
            (t (values state :idempotency-key-reused '()))))))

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
  (assert (not (or (account-named state subject) (tombstone-of state subject))) ()
          "A new subject is never one in use, nor one that was deleted.")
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
  "KAC-01: \"an account created through the API starts credentialless\", and \"the idempotency gate
permits creation\". A replay answers the first subject, and its record is about that account."
  (destructuring-bind (&key subject login-name display-name permissions actor key request) arguments
    (call-with-key
     state (list actor :provision-subject nil key) (list login-name display-name permissions)
     '((:adr-0003))
     (lambda ()
       (multiple-value-bind (next outcome effects)
           (created state :subject subject :login-name login-name :display-name display-name
                          :permissions permissions :actor actor :request request)
         (values next outcome effects
                 (and (eq :created outcome) (list :replayed subject)) subject))))))

(defmethod apply-command ((name (eql :read-subject)) state arguments)
  "KAC-02: \"Effects: no transition\". The outcome holds what is read. \"An absent identifier
receives account-not-found\". A deleted one is what its tombstone has of it: no name, no permission and no
revision."
  (destructuring-bind (&key subject) arguments
    (let ((account (account-named state subject))
          (tombstone (tombstone-of state subject)))
      (cond (account (values state (cons :account (account-representation account)) '((:kac-02))))
            (tombstone (values state
                               (list :deleted-account
                                     :subject subject :deleted-at (tombstone-deleted-at tombstone))
                               '((:kac-02))))
            (t (values state :account-not-found '()))))))

(defun call-with-current-account (state subject expected-revision function)
  "Call FUNCTION with the account of SUBJECT once it is found and EXPECTED-REVISION is its
own; otherwise the refusal. \"No command can return deletion-pending to active/disabled\", nor change such
an account: account-state-conflict. A deleted one has no revision that a client could match."
  (let ((account (account-named state subject)))
    (cond ((tombstone-of state subject) (values state :revision-precondition-failed '()))
          ((null account) (values state :account-not-found '()))
          ((/= expected-revision (account-revision account))
           (values state :revision-precondition-failed '()))
          ((eq :deletion-pending (account-state account)) (values state :account-state-conflict '()))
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

(defun api-tokens-revoked (state subject)
  "TOK-05: the API tokens of STATE with every active one of SUBJECT revoked now, expired or not."
  (mapcar (lambda (token)
            (if (and (string= subject (api-token-subject token))
                     (null (api-token-revoked-at token)))
                (changed-api-token token :revoked-at (state-now state))
                token))
          (state-api-tokens state)))

(defun setup-tokens-revoked (state subject)
  "PST-04: the setup tokens of STATE with every active one of SUBJECT, neither consumed nor revoked,
revoked now, expired or not."
  (mapcar (lambda (token)
            (if (and (string= subject (setup-token-subject token))
                     (null (setup-token-consumed-at token))
                     (null (setup-token-revoked-at token)))
                (changed-setup-token token :revoked-at (state-now state))
                token))
          (state-setup-tokens state)))

(defun bulk-effect (before after effect)
  "A list of EFFECT when the bulk revocation that made AFTER of BEFORE changed one, else none."
  (if (equal before after) '() (list effect)))

(defun disabled (state account actor request)
  "KAC-05: \"become disabled, advance revision once, apply SES-05, TOK-05, and PST-04, and append one
disable audit event in the same transaction\". \"Retain password hash and login claim\"."
  (let* ((subject (account-subject account))
         (sessions (sessions-revoked state subject))
         (api-tokens (api-tokens-revoked state subject))
         (setup-tokens (setup-tokens-revoked state subject)))
    (values (changed-state (state-with state
                             (changed-account state account :state-name :disabled))
                           :sessions sessions :api-tokens api-tokens :setup-tokens setup-tokens
                           :events (list (audit-event state :account-disabled
                                                      :subject subject :actor actor
                                                      :request request)))
            :disabled
            (append '((:kac-05 :account))
                    (bulk-effect (state-sessions state) sessions '(:ses-05 :session))
                    (bulk-effect (state-api-tokens state) api-tokens '(:tok-05 :api-token))
                    (bulk-effect (state-setup-tokens state) setup-tokens '(:pst-04 :setup-token))
                    (with-aud-01 1)))))

(defmethod apply-command ((name (eql :disable-subject)) state arguments)
  "KAC-05, or KAC-04 for an account that is disabled. ACTOR is the subject of the administrator."
  (destructuring-bind (&key subject expected-revision actor request) arguments
    (call-with-current-account
     state subject expected-revision
     (lambda (account)
       (cond ((eq :disabled (account-state account)) (values state :unchanged '((:kac-04))))
             ((last-administrator? state account) (values state :last-admin '()))
             (t (disabled state account actor request)))))))

(defmethod apply-command ((name (eql :enable-subject)) state arguments)
  "KAC-06: \"become active, advance revision once, and append one audit event\"; \"do not un-revoke a
session, API token, or setup token\". Or KAC-04 for an account that is active."
  (destructuring-bind (&key subject expected-revision actor request) arguments
    (call-with-current-account
     state subject expected-revision
     (lambda (account)
       (if (eq :active (account-state account))
           (values state :unchanged '((:kac-04)))
           (values (changed-state (state-with state
                                    (changed-account state account :state-name :active))
                                  :events (list (audit-event state :account-enabled
                                                             :subject subject :actor actor
                                                             :request request)))
                   :enabled (cons '(:kac-06 :account) (with-aud-01 1))))))))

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
                                                         :generation (current-key state :session)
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

(defun touch-due? (last-used-at now)
  "SES-02: \"more than 60 seconds before now\"; TOK-02: \"the same 60-second throttle\"."
  (> (- now last-used-at) 60000))

(defun authenticated (state account session)
  "SES-02: the outcome holds what the request context does, the permissions of this moment."
  (let ((now (state-now state))
        (outcome (list :authenticated :subject (account-subject account)
                                      :permissions (account-permissions account))))
    (if (touch-due? (session-last-used-at session) now)
        (values (state-with-session state (changed-session session :last-used-at now))
                outcome '((:ses-02 :session)))
        (values state outcome '((:ses-02))))))

(defmethod apply-command ((name (eql :authenticate)) state arguments)
  "SES-02, or SES-06, with SES-10 when expiry is the guard that failed. EVIDENCE is :RIGHT, or
:WRONG-SECRET, or :UNACCEPTED-KEY for a verifier of a generation that the process does not accept; and
the :RIGHT one has no matching verifier either once its key is accepted no more, so SES-10 leaves the row.
ABSOLUTE-MS and IDLE-MS are the lifetimes of the running process. CSRF-PASSES? is true for a safe
request."
  (destructuring-bind (&key session evidence csrf-passes? absolute-ms idle-ms) arguments
    (let* ((found (session-identified state session))
           (account (and found (account-named state (session-subject found))))
           (verified? (ecase evidence
                        (:right (and found
                                     (verifiable? state :session (session-generation found))))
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
                                                         :generation (current-key state :session)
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

;;; Setup tokens

(defun setup-token-issued (state account id ttl-ms actor request)
  "PST-01: \"apply PST-04 to the subject's outstanding tokens, create one active token with its
verifier, key generation, issue time, and expiry, and append a safe issuance audit event, atomically\".
\"Do not change the password, sessions, or API tokens\". Five values, as CALL-WITH-KEY wants them."
  (assert (null (setup-token-identified state id)) () "A new setup token is never one in use.")
  (let* ((now (state-now state))
         (subject (account-subject account))
         (older (setup-tokens-revoked state subject))
         (token (make-setup-token :id id :subject subject
                                  :generation (current-key state :token)
                                  :issued-at now :expires-at (+ now ttl-ms))))
    (values (changed-state state
                           :setup-tokens (append older (list token))
                           :events (list (audit-event state :setup-token-issued
                                                      :subject subject :resource id :actor actor
                                                      :request request)))
            (cons :setup-token-issued (setup-token-metadata token))
            (append '((:pst-01 :setup-token))
                    (bulk-effect (state-setup-tokens state) older '(:pst-04 :setup-token))
                    (with-aud-01 1))
            (list :credential-secret-not-replayable id)
            subject)))

(defmethod apply-command ((name (eql :issue-setup-token)) state arguments)
  "PST-01, whose guard is \"target account active; the idempotency gate permits creation\"; \"a disabled,
deletion-pending, or deleted target returns account-state-conflict\". PST-06 for a repeated KEY: \"create
no token, return no raw secret, and return safe metadata\". SETUP-TOKEN is the identifier of the new one,
TTL-MS the lifetime that the running process gives it, and ACTOR the administrator. The record is about the
account that its path names, which may be ACTOR's own."
  (destructuring-bind (&key subject setup-token ttl-ms actor key request) arguments
    (call-with-key
     state (list actor :issue-setup-token subject key) '() '((:pst-06))
     (lambda ()
       (let ((account (account-named state subject)))
         (cond ((tombstone-of state subject) (values state :account-state-conflict '()))
               ((null account) (values state :account-not-found '()))
               ((not (eq :active (account-state account)))
                (values state :account-state-conflict '()))
               (t (setup-token-issued state account setup-token ttl-ms actor request))))))))

(defun redemption-event (state token request)
  "The one event of PWD-01 or PWD-04 under PST-02. ADR 0012, \"Audit and disclosure\": it records \"the
opaque subject ID of the acting principal\", \"absent when no account acted\". Whoever holds TOKEN has
authenticated nobody, so there is no actor, and the resource is the setup token. This function is the
one place of the choice."
  (audit-event state :password-changed :subject (setup-token-subject token)
                                       :resource (setup-token-id token) :actor nil
                                       :request request))

(defun redeemed (state token account phc request)
  "PST-02: \"mark the token consumed and apply PWD-01 when no password exists or PWD-04 when one does, in
one transaction. PWD-04 applies SES-05\"; \"API tokens remain unchanged\"."
  (let* ((reset? (account-password account))
         (sessions (if reset?
                       (sessions-revoked state (account-subject account))
                       (state-sessions state))))
    (values (changed-state (state-with state (account-with-hash account phc))
                           :sessions sessions
                           :setup-tokens (substitute (changed-setup-token
                                                      token :consumed-at (state-now state))
                                                     token (state-setup-tokens state))
                           :events (list (redemption-event state token request)))
            :redeemed
            (append '((:pst-02 :setup-token))
                    (if reset? '((:pwd-04 :password)) '((:pwd-01 :password)))
                    (bulk-effect (state-sessions state) sessions '(:ses-05 :session))
                    (with-aud-01 1)))))

(defmethod apply-command ((name (eql :redeem)) state arguments)
  "PST-02, or PST-03: \"token absent, bad verifier, unaccepted key, expired, consumed, or revoked;
account not active; ... or password rejected by policy\", and \"no token, password, or account state
changes\". Every token failure is the one authentication-failed. EVIDENCE is as in :AUTHENTICATE, and
NEW-PASSWORD :ACCEPTED or :BLOCKED, by the policy, which is judged before the token is looked at.
NEW-PHC is the hash of an accepted one."
  (destructuring-bind (&key setup-token evidence new-password new-phc request) arguments
    (let* ((found (setup-token-identified state setup-token))
           (token (ecase evidence
                    ;; "setup tokens use the token key"
                    (:right (and found
                                 (verifiable? state :token (setup-token-generation found))
                                 found))
                    ((:wrong-secret :unaccepted-key) nil)))
           (account (and token (active-account state (setup-token-subject token)))))
      (cond ((ecase new-password (:accepted nil) (:blocked t))
             (values state :password-policy-rejected '((:pst-03))))
            ((and account
                  (null (setup-token-consumed-at token))
                  (null (setup-token-revoked-at token))
                  (< (state-now state) (setup-token-expires-at token)))
             (redeemed state token account new-phc request))
            (t (values state :authentication-failed '((:pst-03))))))))

;;; API tokens

(defun counted? (token now)
  "\"Counted ... when it is not revoked and not expired at now\", which is also when it is effective: \"it
is effective while now < expires_at. A token created without expires_at never expires\"."
  (and (null (api-token-revoked-at token))
       (or (null (api-token-expires-at token)) (< now (api-token-expires-at token)))))

(defun counted-tokens (state subject)
  "How many API tokens of SUBJECT count toward the limit."
  (count-if (lambda (token)
              (and (string= subject (api-token-subject token)) (counted? token (state-now state))))
            (state-api-tokens state)))

(defun token-added (state token kind resource request)
  "STATE with TOKEN, a new one, and the event KIND of its owner about RESOURCE."
  (assert (null (api-token-identified state (api-token-id token))) ()
          "A new API token is never one in use.")
  (changed-state state :api-tokens (append (state-api-tokens state) (list token))
                       :events (list (audit-event state kind :subject (api-token-subject token)
                                                             :resource resource
                                                             :actor (api-token-subject token)
                                                             :request request))))

(defun authorized? (state session subject absolute-ms idle-ms)
  "TOK-01: \"the insert transaction also reads the authorizing session and the account. If either is no
longer active, the outcome is authentication-failed\"."
  (and (live-session-of state session subject absolute-ms idle-ms)
       (active-account state subject)
       t))

(defmethod apply-command ((name (eql :create-token)) state arguments)
  "TOK-01, or TOK-08 for a repeated KEY. TOKEN is the identifier of the new one; SUBJECT, signed in with
SESSION, asks for PERMISSIONS, \"a subset of current membership\", and EXPIRES-AT, which \"if supplied, is
in the future\"; \"the subject's counted tokens number fewer than\" MAXIMUM."
  (destructuring-bind (&key token session subject label permissions expires-at maximum absolute-ms
                         idle-ms key request)
      arguments
    (call-with-key
     state (list subject :create-token nil key) (list label permissions expires-at) '((:tok-08))
     (lambda ()
       (cond ((not (authorized? state session subject absolute-ms idle-ms))
              (values state :authentication-failed '()))
             ((not (subsetp permissions (account-permissions (account-named state subject))
                            :test #'string=))
              (values state :permission-not-held '()))
             ((and expires-at (<= expires-at (state-now state)))
              (values state :expiry-not-in-future '()))
             ((<= maximum (counted-tokens state subject))
              (values state :api-token-limit-reached '()))
             (t (let ((new (make-api-token :id token :subject subject :label label
                                           :permissions (permission-set permissions)
                                           :generation (current-key state :token)
                                           :issued-at (state-now state) :expires-at expires-at)))
                  (values (token-added state new :api-token-issued token request)
                          (cons :token-created (api-token-view new))
                          (cons '(:tok-01 :api-token) (with-aud-01 1))
                          (list :credential-secret-not-replayable token)))))))))

(defun token-of (state id subject)
  "The API token ID when it is SUBJECT's, else NIL: \"an absent or foreign identifier\"."
  (let ((token (api-token-identified state id)))
    (and token (string= subject (api-token-subject token)) token)))

(defmethod apply-command ((name (eql :rotate-token)) state arguments)
  "TOK-03, or TOK-08 for a repeated KEY: \"create one new token under the current key generation, revoke
the old token, and append one safe token-rotated audit event\". It \"carries over the old token's label,
fixed grant, and expires_at\", whatever the membership is by now, and \"needs no limit check\". \"A token
that is revoked or expired returns token-not-effective\"."
  (destructuring-bind (&key token new-token session subject absolute-ms idle-ms key request) arguments
    (call-with-key
     state (list subject :rotate-token token key) '() '((:tok-08))
     (lambda ()
       (let ((old (token-of state token subject)))
         (cond ((not (authorized? state session subject absolute-ms idle-ms))
                (values state :authentication-failed '()))
               ((null old) (values state :not-found '()))
               ((not (counted? old (state-now state))) (values state :token-not-effective '()))
               (t (let ((new (make-api-token :id new-token :subject subject
                                             :label (api-token-label old)
                                             :permissions (api-token-permissions old)
                                             :generation (current-key state :token)
                                             :issued-at (state-now state)
                                             :expires-at (api-token-expires-at old))))
                    (values (token-added (state-with-api-token
                                          state (changed-api-token
                                                 old :revoked-at (state-now state)))
                                         new :api-token-rotated
                                         (rotation-event-resource token new-token) request)
                            (cons :token-rotated (api-token-view new))
                            (cons '(:tok-03 :api-token) (with-aud-01 1))
                            (list :credential-secret-not-replayable new-token))))))))))

(defmethod apply-command ((name (eql :revoke-token)) state arguments)
  "TOK-04: \"mark it revoked once and append a safe audit event. An owned token that is already revoked
or expired returns unchanged with no write. An absent or foreign identifier returns not-found\". ACTOR is
the owner SUBJECT or an administrator."
  (destructuring-bind (&key token subject actor request) arguments
    (let ((found (token-of state token subject)))
      (cond ((null found) (values state :not-found '()))
            ((not (counted? found (state-now state))) (values state :unchanged '()))
            (t (values (changed-state
                        (state-with-api-token
                         state (changed-api-token found :revoked-at (state-now state)))
                        :events (list (audit-event state :api-token-revoked
                                                   :subject subject :resource token :actor actor
                                                   :request request)))
                       :revoked
                       (cons '(:tok-04 :api-token) (with-aud-01 1))))))))

(defmethod apply-command ((name (eql :authenticate-token)) state arguments)
  "TOK-02, or TOK-06: \"absent record, bad verifier, unaccepted key, revoked state, expiry, non-active
account\"; \"an expired token is not revoked here\". The permissions of the outcome are the \"fixed grant
intersected with current membership\". What a request then needs of them is the route's. EVIDENCE is as
in :AUTHENTICATE."
  (destructuring-bind (&key token evidence) arguments
    (let* ((now (state-now state))
           (named (api-token-identified state token))
           (found (ecase evidence
                    (:right (and named
                                 (verifiable? state :token (api-token-generation named))
                                 named))
                    ((:wrong-secret :unaccepted-key) nil)))
           (account (and found (active-account state (api-token-subject found)))))
      (if (and account (counted? found now))
          (let ((outcome (list :token-authenticated
                               :token token :subject (account-subject account)
                               :permissions (remove-if-not
                                             (lambda (permission)
                                               (member permission (account-permissions account)
                                                       :test #'string=))
                                             (api-token-permissions found))))
                (last-used-at (api-token-last-used-at found)))
            (if (or (null last-used-at) (touch-due? last-used-at now))
                (values (state-with-api-token state (changed-api-token found :last-used-at now))
                        outcome '((:tok-02 :api-token)))
                (values state outcome '((:tok-02)))))
          (values state :authentication-failed '((:tok-06)))))))

;;; Time

(defmethod apply-command ((name (eql :advance-clock)) state arguments)
  "Time passes and nothing else happens. BY-MS below zero is a clock set back."
  (destructuring-bind (&key by-ms) arguments
    (values (changed-state state :now (+ (state-now state) by-ms)) :advanced '())))

(defmethod apply-command ((name (eql :let-days-pass)) state arguments)
  "As :ADVANCE-CLOCK. The two are told apart only by how far a generated history goes."
  (apply-command :advance-clock state arguments))

;;; A maintenance run

(defun expired-session-revoked (session now absolute-ms idle-ms)
  "SES-10 in a run: \"the session is active and not effective at now under the configuration of the
running process\"; \"mark it revoked with revocation time now\"."
  (if (or (session-revoked-at session) (effective? session now absolute-ms idle-ms))
      session
      (changed-session session :revoked-at now)))

(defun expired-token-revoked (token now)
  "TOK-10: \"the token is active and has an expires_at at or before now\"; \"mark it revoked with revocation
time now\"."
  (if (or (api-token-revoked-at token) (counted? token now))
      token
      (changed-api-token token :revoked-at now)))

(defun ended-before? (time &rest ends)
  "The retention floor: \"the row has been ineffective for longer than\" the period, which began at TIME.
ENDS are the times at which it became so, each NIL when it did not; \"the earliest\" counts."
  (let ((ends (remove nil ends)))
    (and ends (< (reduce #'min ends) time))))

(defmethod apply-command ((name (eql :maintain)) state arguments)
  "One run, to its end: \"AUD-02 to every audit event past retention; SES-10 and TOK-10 to every expired
session and API token; PST-05, SES-07, and TOK-07 to every setup-token, session, and API-token row whose
retention floor has passed; and IDM-01 to every idempotency record older than the window\". RETENTION-DAYS,
ABSOLUTE-MS and IDLE-MS are the configuration of the running process. The outcome has how many rows each
part changed.

- AUD-02: \"the event's timestamp is older than koseki.audit.retention-days before now\".
- PST-05: \"consumed, revoked, or expired\"; TOK-07 the same without consumption, \"from the earliest of its
  consumption time, its revocation time, and its stored expiry\".
- SES-07: \"a session is ineffective from its revocation time\", so one that this run revokes stays.
- IDM-01: \"stored 24 hours or more before now\"; with the record goes what says whom it is about.

\"A run changes no account state, makes no credential effective\", and no part appends an event."
  (destructuring-bind (&key retention-days absolute-ms idle-ms) arguments
    (let* ((now (state-now state))
           (period-start (- now (* retention-days 86400000)))
           (events (remove-if (lambda (event) (< (getf event :at) period-start))
                              (state-events state)))
           (seen-sessions (mapcar (lambda (session)
                                    (expired-session-revoked session now absolute-ms idle-ms))
                                  (state-sessions state)))
           (seen-tokens (mapcar (lambda (token) (expired-token-revoked token now))
                                (state-api-tokens state)))
           (setup-tokens (remove-if (lambda (token)
                                      (ended-before? period-start (setup-token-consumed-at token)
                                                     (setup-token-revoked-at token)
                                                     (setup-token-expires-at token)))
                                    (state-setup-tokens state)))
           (sessions (remove-if (lambda (session)
                                  (ended-before? period-start (session-revoked-at session)))
                                seen-sessions))
           (api-tokens (remove-if (lambda (token)
                                    (ended-before? period-start (api-token-revoked-at token)
                                                   (api-token-expires-at token)))
                                  seen-tokens))
           (records (remove-if (lambda (record) (>= (- now (record-stored-at record)) 86400000))
                               (state-records state))))
      (flet ((removed (before after) (- (length before) (length after)))
             (revoked (before after) (count nil (mapcar #'eq before after))))
        (let ((counts (list :audit-events (removed (state-events state) events)
                            :expired-sessions (revoked (state-sessions state) seen-sessions)
                            :expired-api-tokens (revoked (state-api-tokens state) seen-tokens)
                            :setup-tokens (removed (state-setup-tokens state) setup-tokens)
                            :sessions (removed seen-sessions sessions)
                            :api-tokens (removed seen-tokens api-tokens)
                            :idempotency-records (removed (state-records state) records))))
          (values (changed-state state :kept-events events :setup-tokens setup-tokens
                                       :sessions sessions :api-tokens api-tokens :records records)
                  (cons :maintained counts)
                  (mapcan (lambda (part effect)
                            (when (plusp (getf counts part)) (list effect)))
                          '(:audit-events :expired-sessions :expired-api-tokens :setup-tokens :sessions
                            :api-tokens :idempotency-records)
                          (copy-tree '((:aud-02 :event) (:ses-10 :session) (:tok-10 :api-token)
                                       (:pst-05 :setup-token) (:ses-07 :session)
                                       (:tok-07 :api-token) (:idm-01 :record))))))))))

;;; Deletion: the request

(defun altered (plist &rest changes)
  "PLIST with the values of CHANGES, whose keys it has, in its own order."
  (alexandria:mappend (lambda (entry) (list (car entry) (getf changes (car entry) (cdr entry))))
                      (alexandria:plist-alist plist)))

(defun deletion-admitted (state account id trigger actor request)
  "KAC-07, which KAC-09 shares: \"become deletion-pending, advance revision once, clear effective permission
membership, apply SES-05, TOK-05, and PST-04, retain the login claim, create DEL-01, and append one
deletion-requested audit event atomically\". KAC-11, with the TRIGGER :RECONCILIATION: \"exactly those of
KAC-07, with a new deletion operation (DEL-01) and a deletion-re-admitted audit event instead of the
deletion-requested one\". DEL-01: \"create pending work, due immediately, with subject ID,
participant snapshot, every participant unacknowledged, zero failure counts, ... its trigger, safe
timestamps\". The snapshot is the participant list of the running build."
  (assert (null (deletion-identified state id)) () "A new operation is never one in use.")
  (let* ((subject (account-subject account))
         (readmitted? (eq :reconciliation trigger))
         (transition (if readmitted? :kac-11 :kac-07))
         (now (state-now state))
         (worker (state-worker state))
         (sessions (sessions-revoked state subject))
         (api-tokens (api-tokens-revoked state subject))
         (setup-tokens (setup-tokens-revoked state subject))
         (work (konbini.service.koseki.deletion-model.tests:initial-work
                :participants (getf worker :build) :build (getf worker :build)
                :limit (getf worker :limit)
                :free-recovery-limit (getf worker :free-recovery-limit))))
    (values (changed-state (state-with state
                             (changed-account state account :state-name :deletion-pending
                                                            :permissions '()))
                           :sessions sessions :api-tokens api-tokens :setup-tokens setup-tokens
                           :deletions (append (state-deletions state)
                                              (list (make-deletion
                                                     :id id :subject subject :trigger trigger
                                                     :created-at now
                                                     :work (altered work :now now :next-due now))))
                           :events (list (audit-event state
                                                      (if readmitted?
                                                          :deletion-readmitted
                                                          :deletion-requested)
                                                      :subject subject :resource id :actor actor
                                                      :request request)))
            (list :deletion-accepted id)
            (append (list (if (account-permissions account)
                              (list transition :account :permissions)
                              (list transition :account))
                          '(:del-01 :deletion))
                    (bulk-effect (state-sessions state) sessions '(:ses-05 :session))
                    (bulk-effect (state-api-tokens state) api-tokens '(:tok-05 :api-token))
                    (bulk-effect (state-setup-tokens state) setup-tokens '(:pst-04 :setup-token))
                    (with-aud-01 1)))))

(defmethod apply-command ((name (eql :request-deletion)) state arguments)
  "KAC-07 by the administrator ACTOR, for an account that is active or disabled, or KAC-10: \"no account or
operation write. Return existing-operation with the identifier of the one deletion operation ... When the
request carries a key, its idempotency record is stored with this response\". \"No ordering creates a second
operation\". OPERATION is the identifier of a new one. A record is about the account while there is one."
  (destructuring-bind (&key subject operation actor key request) arguments
    (call-with-key
     state (list actor :request-deletion subject key) '() '((:adr-0003))
     (lambda ()
       (let ((account (account-named state subject))
             (existing (deletion-of state subject)))
         (flet ((answered (id) (list :replayed id))
                (about () (and account subject)))
           (cond (existing (values state (list :existing-operation (deletion-id existing)) '((:kac-10))
                                   (answered (deletion-id existing)) (about)))
                 ((null account) (values state :account-not-found '()))
                 ((last-administrator? state account) (values state :last-admin '()))
                 (t (multiple-value-bind (next outcome effects)
                        (deletion-admitted state account operation :administrator actor request)
                      (values next outcome effects (answered operation) (about)))))))))))

(defmethod apply-command ((name (eql :request-own-deletion)) state arguments)
  "KAC-09 for the owner SUBJECT, signed in with SESSION: \"Effects: exactly those of KAC-07\". CURRENT is as
in :CHANGE-PASSWORD, and so is the order of the guards, with the last-administrator guard at the end. It
\"takes no Idempotency-Key\"; \"a retry after success carries a revoked session and gets
authentication-failed\"."
  (destructuring-bind (&key subject session operation current absolute-ms idle-ms request) arguments
    (let ((account (active-account state subject)))
      (cond ((not (and account (account-password account)))
             (values state :authentication-failed '((:pwd-05))))
            ((not (password-accepted? account current))
             (values state :current-password-rejected '((:pwd-05))))
            ((not (live-session-of state session subject absolute-ms idle-ms))
             (values state :authentication-failed '((:pwd-05))))
            ((last-administrator? state account) (values state :last-admin '()))
            (t (multiple-value-bind (next outcome effects)
                   (deletion-admitted state account operation :owner subject request)
                 (values next outcome (cons '(:kac-09) effects))))))))

(defmethod apply-command ((name (eql :read-deletion)) state arguments)
  "An administrator reads OPERATION, in whatever state it is: no transition."
  (destructuring-bind (&key operation) arguments
    (let ((deletion (deletion-identified state operation)))
      (values state
              (if deletion
                  (cons :deletion (deletion-representation deletion))
                  :operation-not-found)
              '()))))

;;; Deletion: the work

(defun work-now (state deletion)
  "The work of DELETION with what the running process of STATE and its clock say beside the row. The gate is
open: a close is the end of a process here."
  (destructuring-bind (&key generation running? build limit free-recovery-limit held) (state-worker state)
    (declare (ignore running?))
    (altered (deletion-work deletion)
             :now (state-now state) :gate-open? t :generation generation :build build :limit limit
             :free-recovery-limit free-recovery-limit
             :held (and (equal (deletion-id deletion) (first held)) (second held)))))

(defun work-step (state deletion command)
  "The step of COMMAND of the work on DELETION: the next STATE, in which its worker holds what the work says,
and the outcome."
  (let ((id (deletion-id deletion))
        (worker (state-worker state)))
    (multiple-value-bind (work outcome)
        (konbini.service.koseki.deletion-model.tests:run-work-command (work-now state deletion) command)
      (values (changed-state
               state
               :deletions (substitute (make-deletion :id id :subject (deletion-subject deletion)
                                                     :trigger (deletion-trigger deletion)
                                                     :created-at (deletion-created-at deletion)
                                                     :work work)
                                      deletion (state-deletions state))
               :worker (cond ((getf work :held) (altered worker :held (list id (getf work :held))))
                             ((equal id (first (getf worker :held))) (altered worker :held nil))
                             (t worker)))
              outcome))))

(defun next-worker (state)
  "The worker of the process that starts after the one of STATE."
  (let ((worker (state-worker state)))
    (altered worker :generation (1+ (getf worker :generation)) :running? t :held nil)))

(defun ended-worker (state)
  "As NEXT-WORKER, for a process that has ended and after which no application has started yet."
  (altered (next-worker state) :running? nil))

(defun leases-recovered (state)
  "DEL-07 for every lease that has expired. The next state, and a list of (OPERATION OUTCOME) in the order of
the identifiers."
  (let ((recoveries '()))
    (dolist (deletion (sort (copy-list (state-deletions state)) #'string< :key #'deletion-id)
                      (values state (nreverse recoveries)))
      (multiple-value-bind (next outcome) (work-step state deletion '(:recover :deletion-worker))
        (unless (eq :nothing outcome)
          (push (list (deletion-id deletion) outcome) recoveries)
          (setf state next))))))

(defun due-deletion (state)
  "The operation that a claim takes, or NIL: of those that are due one whose process-recoveries are above 0
before the others, since \"nothing else is leased beside it\", then the one due for the longest, then by the
identifier. NIL too while a lease of this process stands that has not expired, one that a stalled worker left:
\"the worker holds at most one lease at a time\"."
  (let ((now (state-now state)))
    (flet ((order (deletion)
             (let ((work (deletion-work deletion)))
               (format nil "~D ~20,'0D ~A" (if (plusp (getf work :process-recoveries)) 0 1)
                       (getf work :next-due) (deletion-id deletion))))
           (due? (deletion)
             (let ((work (deletion-work deletion)))
               (and (member (getf work :state) '(:pending :retry)) (<= (getf work :next-due) now))))
           (stands? (deletion)
             (let ((work (deletion-work deletion)))
               (and (eq :leased (getf work :state))
                    (eql (getf work :lease-generation) (getf (state-worker state) :generation))
                    (< now (getf work :expires-at))))))
      (unless (some #'stands? (state-deletions state))
        (first (sort (remove-if-not #'due? (copy-list (state-deletions state))) #'string< :key #'order))))))

(defun account-finalized (state deletion)
  "KAC-08: \"become deleted; remove login, profile, and permission data; apply PWD-06, PST-05, SES-09, TOK-09,
and IDM-02 ...; release the login claim; retain the minimal tombstone ...; append one safe completion audit
event, all in one transaction\". PWD-06: \"remove the PHC string, if any\"; SES-09: \"remove every session
row of the subject, in any state\"; TOK-09 and PST-05 the same of its tokens; IDM-02: \"delete every
idempotency record of the finalized subject, whatever its age\", of which it is the caller or which are about
it. \"Audit events are not removed\". Nobody acts and there is no request."
  (let ((subject (deletion-subject deletion)))
    (flet ((others (list key) (remove subject list :key key :test #'equal)))
      (let* ((account (account-named state subject))
             (sessions (others (state-sessions state) #'session-subject))
             (api-tokens (others (state-api-tokens state) #'api-token-subject))
             (setup-tokens (others (state-setup-tokens state) #'setup-token-subject))
             (records (others (others (state-records state) #'record-caller) #'record-about)))
        (values (changed-state state
                               :accounts (others (state-accounts state) #'account-subject)
                               :sessions sessions :api-tokens api-tokens :setup-tokens setup-tokens
                               :records records
                               :tombstones (append (state-tombstones state)
                                                   (list (make-tombstone
                                                          :subject subject
                                                          :operation (deletion-id deletion)
                                                          :deleted-at (state-now state))))
                               :events (list (audit-event state :deletion-finalized
                                                          :subject subject
                                                          :resource (deletion-id deletion))))
                (append '((:kac-08 :account) (:del-08 :deletion))
                        (and (account-password account) '((:pwd-06 :password)))
                        (bulk-effect (state-sessions state) sessions '(:ses-09 :session))
                        (bulk-effect (state-api-tokens state) api-tokens '(:tok-09 :api-token))
                        (bulk-effect (state-setup-tokens state) setup-tokens '(:pst-05 :setup-token))
                        (bulk-effect (state-records state) records '(:idm-02 :record))
                        (with-aud-01 1)))))))

(defun receipt-of (state participant subject)
  "The receipt that PARTICIPANT holds for SUBJECT, or NIL."
  (find-if (lambda (receipt)
             (and (string= participant (first receipt)) (string= subject (second receipt))))
           (state-receipts state)))

(defun purged (state participant subject operation)
  "PARTICIPANT has removed what it had of SUBJECT and keeps a receipt of OPERATION. With a receipt there, of
whatever operation, the answer is already-purged and nothing changes: \"its operation may be an earlier one (a
replay, or a re-admitted deletion, KAC-11)\"."
  (if (receipt-of state participant subject)
      state
      (changed-state state
                     :data (remove (list participant subject) (state-data state) :test #'equal)
                     :receipts (append (state-receipts state)
                                       (list (list participant subject operation))))))

(defun reachable? (state participant)
  "True when the running build of STATE contains PARTICIPANT and its database file exists."
  (and (member participant (getf (state-worker state) :build) :test #'string=)
       (member participant (state-databases state) :test #'string=)
       t))

(defun held-work-done (state deletion answer commits? dies?)
  "The next step on DELETION, whose lease the worker holds, as RUN-DELETION's step has it: the next state, the
step and the effects."
  (let ((step (nth-value 1 (work-step state deletion '(:look))))
        (id (deletion-id deletion)))
    (ecase (first step)
      (:forget (values (work-step state deletion '(:stall)) (list :forget id) '()))
      (:call
       (let* ((participant (second step))
              ;; "a participant whose file is absent": acknowledged-no-data, whatever was to be said
              (answer (if (member participant (state-databases state) :test #'string=)
                          answer
                          :no-data))
              (reached (if (and (eq :purged answer) (reachable? state participant))
                           (purged state participant (deletion-subject deletion) id)
                           state)))
         (if dies?
             (values reached (list :call id :died) '((:crash)))
             (multiple-value-bind (next outcome) (work-step reached deletion (list :answer answer))
               (values next (list :call id outcome)
                       (ecase outcome
                         (:acknowledged '((:del-03 :deletion)))
                         (:not-in-build '((:del-05 :deletion)))
                         (:retry '((:del-04 :deletion)))
                         (:blocked '((:del-10 :deletion)))
                         (:stale-lease '())))))))
      (:finalize
       (multiple-value-bind (next outcome)
           (work-step state deletion (list :finalize (if commits? :commits :fails)))
         (ecase outcome
           (:completed (multiple-value-bind (finalized effects) (account-finalized next deletion)
                         (values finalized (list :finalize id :completed) effects)))
           (:retry (values next (list :finalize id :retry) '((:del-04 :deletion))))
           (:blocked (values next (list :finalize id :blocked) '((:del-10 :deletion))))
           ((:stale-lease :not-permitted) (values next (list :finalize id outcome) '()))))))))

(defmethod apply-command ((name (eql :run-deletion)) state arguments)
  "One look of the deletion worker. \"On each wake the worker first applies DEL-07 to expired leases, then
claims due work\"; \"the worker holds at most one lease at a time\". Of an operation that it holds it does the
next step: a call of a participant, which is told to ANSWER :PURGED, :NO-DATA, :RECEIPT-OF-ANOTHER or
:UNAVAILABLE, or the finalization, whose transaction commits or, without COMMITS?, cannot. With DIES? the
process ends after the participant has answered and before the worker has recorded it, \"the next call of that
participant answers\" as it did, and the next process runs. The outcome is (:WORKED RECOVERIES STEP), with the
RECOVERIES of LEASES-RECOVERED and STEP a list of the word, the operation and what came of it, or NIL."
  (destructuring-bind (&key answer commits? dies?) arguments
    (multiple-value-bind (state recoveries) (leases-recovered state)
      (let ((held (deletion-identified state (or (first (getf (state-worker state) :held)) "")))
            (due (due-deletion state)))
        (multiple-value-bind (next step effects)
            (cond (held (held-work-done state held answer commits? dies?))
                  (due (values (work-step state due '(:claim)) (list :claim (deletion-id due) :leased)
                               '((:del-02 :deletion))))
                  (t (values state nil '())))
          (values (if dies? (changed-state next :worker (ended-worker next)) next)
                  (list :worked recoveries step)
                  (append (mapcar (constantly '(:del-07 :deletion)) recoveries) effects)))))))

(defmethod apply-command ((name (eql :recover-deletions)) state arguments)
  "\"The maintenance worker applies DEL-07 too\", whatever the deletion worker does."
  (destructuring-bind () arguments
    (multiple-value-bind (next recoveries) (leases-recovered state)
      (values next (list :recovered recoveries)
              (mapcar (constantly '(:del-07 :deletion)) recoveries)))))

(defmethod apply-command ((name (eql :end-worker)) state arguments)
  "The worker ends and another runs. BY :CRASH \"the process dies here\": what was in memory is gone and what
was stored stays. BY :DRAIN is DEL-09 of a lease that it holds, and then another process. BY :STALL \"the worker
keeps its lease\", and the process stays, so that its expiry is charged."
  (destructuring-bind (&key by) arguments
    (let ((held (deletion-identified state (or (first (getf (state-worker state) :held)) ""))))
      (ecase by
        (:crash (values (changed-state state :worker (ended-worker state)) :ended '((:crash))))
        (:stall (values (if held (values (work-step state held '(:stall))) state) :ended '((:stall))))
        (:drain
         (multiple-value-bind (next outcome) (if held (work-step state held '(:drain)) (values state nil))
           (values (changed-state next :worker (ended-worker next))
                   :ended
                   (if (eq :released outcome) '((:del-09 :deletion)) '((:drain))))))))))

(defmethod apply-command ((name (eql :resume-deletion)) state arguments)
  "DEL-06 by the administrator ACTOR: \"become pending, due immediately; set every participant's failure count
and the finalization failure count to zero\", and one event. A record is about the operation's account."
  (destructuring-bind (&key operation actor key request) arguments
    (call-with-key
     state (list actor :resume-deletion operation key) '() '((:adr-0003))
     (lambda ()
       (let ((deletion (deletion-identified state operation)))
         (if (null deletion)
             (values state :operation-not-found '())
             (multiple-value-bind (next outcome) (work-step state deletion '(:resume))
               (if (eq :resumed outcome)
                   (values (changed-state next
                                          :events (list (audit-event
                                                         state :deletion-resumed
                                                         :subject (deletion-subject deletion)
                                                         :resource operation :actor actor
                                                         :request request)))
                           (list :deletion-accepted operation)
                           (cons '(:del-06 :deletion) (with-aud-01 1))
                           (list :replayed operation) (deletion-subject deletion))
                   (values state :operation-not-blocked '())))))))))

;;; The start of a process with its verifier keys

(defun dependents (state purpose absolute-ms idle-ms)
  "The keys on which something depends, once for each artifact, as three lists: of sessions, of API tokens
and of setup tokens. \"Session key: sessions that are active and effective\"; \"token key: API tokens that
are active and not expired, plus setup tokens that are active and not expired\"."
  (ecase purpose
    (:session (list (mapcar #'session-generation
                            (remove-if-not (lambda (session)
                                             (live? state session absolute-ms idle-ms))
                                           (state-sessions state)))
                    '() '()))
    (:token (list '()
                  (mapcar #'api-token-generation
                          (remove-if-not (lambda (token) (counted? token (state-now state)))
                                         (state-api-tokens state)))
                  (mapcar #'setup-token-generation
                          (remove-if (lambda (token)
                                       (or (setup-token-consumed-at token)
                                           (setup-token-revoked-at token)
                                           (<= (setup-token-expires-at token) (state-now state))))
                                     (state-setup-tokens state)))))))

(defun lost-dependents (state purpose keys absolute-ms idle-ms)
  "KEY-04: \"one is retired prematurely, while an artifact still depends on it\". A list of the PURPOSE,
\"the generation label, and the count of dependent artifacts by kind\" for each label that KEYS lack, in
the order of the labels. \"An artifact depends on the generation named in its row\", which is the label: a
key replaced under its label loses nothing by this."
  (let* ((depending (mapcar (lambda (keys) (mapcar #'key-label keys))
                            (dependents state purpose absolute-ms idle-ms)))
         (generations (remove-duplicates (reduce #'append depending) :test #'string=)))
    (mapcar (lambda (label)
              (list* purpose label
                     (mapcar (lambda (each) (count label each :test #'string=)) depending)))
            (sort (set-difference generations (mapcar #'key-label keys) :test #'string=) #'string<))))

(defun accepted-keys (state purpose)
  "The ACCEPTANCEs of PURPOSE that are stored."
  (remove purpose (state-accepted state) :key #'acceptance-purpose :test-not #'eq))

(defun key-change (state purpose keys)
  "What becomes of the generations of PURPOSE when a process starts with KEYS: a property list of
:TRANSITION, NIL when \"no key transition applies\"; :ACCEPTED, the ACCEPTANCEs that stand afterwards, one
that stays with its own time; and :REPLACED, the labels that stand for another key than before.

- KEY-01: nothing is stored yet.
- KEY-02: a label that was not accepted is.
- KEY-03: one that was is not, and nothing else.
- :REPLACED-KEY, which is no transition of the state model: the owner decided on 2026-12-31 that it is
  accepted, with a warning."
  (let* ((stored (accepted-keys state purpose))
         (stored-keys (mapcar #'acceptance-key stored))
         (before (mapcar #'key-label stored-keys))
         (after (mapcar #'key-label keys))
         (new (set-difference keys stored-keys :test #'string=)))
    (list :transition (cond ((null stored) :key-01)
                            ((set-difference after before :test #'string=) :key-02)
                            ((set-difference before after :test #'string=) :key-03)
                            (new :replaced-key))
          :accepted (mapcar (lambda (key)
                              (or (find key stored :key #'acceptance-key :test #'string=)
                                  (make-acceptance :purpose purpose :key key
                                                   :accepted-at (state-now state))))
                            keys)
          :replaced (sort (intersection (mapcar #'key-label new) before :test #'string=)
                          #'string<))))

(defun booted (state session-keys token-keys)
  "The step of a start that is not refused. One event for each purpose that changed; the first
configuration changes nothing that was."
  (let* ((changes (list (key-change state :session session-keys)
                        (key-change state :token token-keys)))
         (transitions (remove nil (mapcar (lambda (change) (getf change :transition)) changes)))
         (events (mapcar (lambda (transition)
                           (declare (ignore transition))
                           (audit-event state :verifier-key-changed))
                         (remove :key-01 transitions))))
    (values (changed-state state :session-keys session-keys :token-keys token-keys
                                 :worker (next-worker state)
                                 :accepted (mapcan (lambda (change)
                                                     (copy-list (getf change :accepted)))
                                                   changes)
                                 :events events)
            (cons :booted (mapcan (lambda (purpose change)
                                    (mapcar (lambda (label) (list purpose label))
                                            (getf change :replaced)))
                                  '(:session :token) changes))
            (append (mapcar (lambda (transition) (list transition :generations)) transitions)
                    (with-aud-01 (length events))))))

(defmethod apply-command ((name (eql :boot)) state arguments)
  "The process ends and another starts with SESSION-KEYS and TOKEN-KEYS, each the current key and, or
not, one before it. KEY-01, KEY-02 and KEY-03, or KEY-04: \"a generation is missing, ambiguous, unknown, or
duplicate, or one is retired prematurely\"; \"reject the boot before Koseki starts\", which here leaves the
former process as it was. \"The dependency counts are taken at preflight, with the configuration and clock
of the starting process\": ABSOLUTE-MS and IDLE-MS are its lifetimes. The former ends as by a crash: a lease
that it held stays. \"A configuration that names the generations already in use, and retires none of them
early, is valid and changes nothing\". \"No key transition rewrites stored verifiers\"."
  (destructuring-bind (&key session-keys token-keys absolute-ms idle-ms) arguments
    (flet ((ambiguous? (keys)
             (let ((generations (mapcar #'key-label keys)))
               (/= (length generations)
                   (length (remove-duplicates generations :test #'string=))))))
      (let ((lost (append (lost-dependents state :session session-keys absolute-ms idle-ms)
                          (lost-dependents state :token token-keys absolute-ms idle-ms))))
        (cond ((or (ambiguous? session-keys) (ambiguous? token-keys))
               (values state :verifier-keys-invalid '((:key-04))))
              (lost (values state (cons :verifier-generation-in-use lost) '((:key-04))))
              (t (booted state session-keys token-keys)))))))

;;; What a person keeps in a participant, and the files

(defmethod apply-command ((name (eql :store-item)) state arguments)
  "SUBJECT, whose account is active, writes something that PARTICIPANT keeps: no transition of this service."
  (destructuring-bind (&key participant subject) arguments
    (if (and (active-account state subject) (reachable? state participant))
        (values (changed-state state :data (adjoin (list participant subject) (state-data state)
                                                   :test #'equal))
                :item-stored '((:participant :data)))
        (values state :item-refused '()))))

(defun rows-of (participant rows)
  (remove participant rows :key #'first :test-not #'string=))

(defun rows-but-of (participant rows)
  (remove participant rows :key #'first :test #'string=))

(defun database-part (state database)
  "What the file of DATABASE holds, arguments of CHANGED-STATE, or NIL when there is no such file. DATABASE is
:ACCOUNTS, this service's own, or a participant, of whom they are its rows alone."
  (cond ((eq :accounts database)
         (list :accounts (state-accounts state) :sessions (state-sessions state)
               :setup-tokens (state-setup-tokens state) :api-tokens (state-api-tokens state)
               :records (state-records state) :accepted (state-accepted state)
               :deletions (state-deletions state) :tombstones (state-tombstones state)
               :kept-events (state-events state)))
        ((member database (state-databases state) :test #'string=)
         (list :receipts (rows-of database (state-receipts state))
               :data (rows-of database (state-data state))))))

(defmethod apply-command ((name (eql :copy-database)) state arguments)
  "An operator makes a COPY of DATABASE, beside a running process or not. It is called by a name."
  (destructuring-bind (&key database copy) arguments
    (let ((part (database-part state database)))
      (if part
          (values (changed-state state :copies (acons copy (cons database part) (state-copies state)))
                  :copied '((:operator :copy)))
          (values state :database-absent '())))))

(defmethod apply-command ((name (eql :replace-database)) state arguments)
  "DATABASE is replaced by the older COPY of it, and everything that it held since is gone: \"a participant
database restored from a backup taken before a purge\", \"a Koseki database restored from a backup taken before
a deletion\". Nobody else's rows change. \"serve holds those locks until it exits\", so a process that runs
refuses it."
  (destructuring-bind (&key database copy) arguments
    (destructuring-bind (&optional of &rest part)
        (rest (assoc copy (state-copies state) :test #'equal))
      (cond ((getf (state-worker state) :running?) (values state :operator-lock-held '()))
            ((not (and of (equal of database))) (values state :copy-not-found '()))
            ((eq :accounts of)
             (values (apply #'changed-state state part) :replaced '((:operator :accounts-database))))
            (t
             (values (changed-state
                      state
                      :databases (adjoin of (state-databases state) :test #'string=)
                      :receipts (append (rows-but-of of (state-receipts state)) (getf part :receipts))
                      :data (append (rows-but-of of (state-data state)) (getf part :data)))
                     :replaced '((:operator :participant-database))))))))

(defmethod apply-command ((name (eql :create-database)) state arguments)
  "\"A participant database file created after an acknowledged-no-data answer\": it is empty."
  (destructuring-bind (&key participant) arguments
    (cond ((getf (state-worker state) :running?) (values state :operator-lock-held '()))
          ((member participant (state-databases state) :test #'string=) (values state :already-there '()))
          (t (values (changed-state state :databases (append (state-databases state) (list participant)))
                     :database-created '((:operator :participant-database)))))))

;;; The reconciliation (the state model, "Tombstone authority and reconciliation")

(defun made-identifier (base number)
  "The identifier NUMBER of those that a pass makes, from the text BASE, whose last two digits it takes."
  (format nil "~A~(~2,'0X~)" (subseq base 0 (- (length base) 2)) number))

(defun tombstone-recorded (state subject operation)
  "KAC-12. \"The subject ID names no account in any state and no tombstone\". \"In one transaction, insert a
tombstone holding the subject ID, a deletion operation ID, and now as completion time; insert one
deletion-operation row with that ID, in state completed, with the trigger reconciliation, an empty participant
snapshot, and the same completion time; and append one safe audit event\"."
  (assert (not (or (account-named state subject) (tombstone-of state subject))) ()
          "Only a subject that is absent gets a tombstone so.")
  (assert (null (deletion-identified state operation)) () "An operation is of one subject.")
  (let* ((now (state-now state))
         (worker (state-worker state))
         (work (konbini.service.koseki.deletion-model.tests:run-work-command
                (altered (konbini.service.koseki.deletion-model.tests:initial-work
                          :participants '() :build (getf worker :build) :limit (getf worker :limit)
                          :free-recovery-limit (getf worker :free-recovery-limit))
                         :now now)
                '(:record))))
    (values (changed-state state
                           :deletions (append (state-deletions state)
                                              (list (make-deletion :id operation :subject subject
                                                                   :trigger :reconciliation
                                                                   :created-at now :work work)))
                           :tombstones (append (state-tombstones state)
                                               (list (make-tombstone :subject subject
                                                                     :operation operation
                                                                     :deleted-at now)))
                           :events (list (audit-event state :tombstone-recorded
                                                      :subject subject :resource operation)))
            '((:kac-12 :deletion :tombstone) (:aud-01 :event)))))

(defun reconciled-participants (state)
  "\"Every participant of the running build whose database file exists\", ascending."
  (sort (remove-if-not (lambda (participant) (reachable? state participant))
                       (copy-list (getf (state-worker state) :build)))
        #'string<))

(defun receipt-finding (state)
  "The first receipt that Koseki does not know, by participant and then by subject, or NIL: of REC-01, \"a
receipt whose subject is active or disabled\", or of REC-02, \"a receipt whose subject Koseki has no account in
any state and no tombstone for\". \"A receipt whose subject is deletion-pending or deleted needs no action\"."
  (flet ((unknown? (receipt)
           (let* ((subject (second receipt))
                  (account (account-named state subject)))
             (if account
                 (not (eq :deletion-pending (account-state account)))
                 (null (tombstone-of state subject))))))
    (some (lambda (participant)
            (find-if #'unknown? (sort (copy-list (rows-of participant (state-receipts state)))
                                      #'string< :key #'second)))
          (reconciled-participants state))))

(defun purge-finding (state)
  "The first purge that a participant lacks, by participant and then by subject, as (REC-NN PARTICIPANT
SUBJECT OPERATION), or NIL. REC-03: \"a Koseki tombstone with no receipt in this participant database\".
REC-04: \"a deletion-pending operation that records this participant as acknowledged, with no receipt for the
subject in its database\". \"A deletion-pending operation with an unacknowledged participant needs none either:
the deletion worker calls that participant\"."
  (flet ((lacking (participant)
           (append (mapcar (lambda (tombstone)
                             (list :rec-03 participant (tombstone-subject tombstone)
                                   (tombstone-operation tombstone)))
                           (state-tombstones state))
                   (mapcan (lambda (deletion)
                             (let ((work (deletion-work deletion)))
                               (when (and (not (eq :completed (getf work :state)))
                                          (eq :acknowledged
                                              (second (assoc participant (getf work :participants)
                                                             :test #'string=))))
                                 (list (list :rec-04 participant (deletion-subject deletion)
                                             (deletion-id deletion))))))
                           (state-deletions state)))))
    (some (lambda (participant)
            (first (sort (remove-if (lambda (lack) (receipt-of state participant (third lack)))
                                    (lacking participant))
                         #'string< :key #'third)))
          (reconciled-participants state))))

(defun unknown-data (state)
  "REC-05: \"data rows in this participant database for a subject that Koseki has no account in any state and no
tombstone for. Count the subjects. Change nothing\". A list of (PARTICIPANT . SUBJECTS), ascending, for each
participant of the pass, one without any too."
  (mapcar (lambda (participant)
            (cons participant
                  (sort (remove-if (lambda (subject)
                                     (or (account-named state subject) (tombstone-of state subject)))
                                   (mapcar #'second (rows-of participant (state-data state))))
                        #'string<)))
          (reconciled-participants state)))

(defun repaired (state operation number)
  "STATE after the next repair of the pass, a transaction of its own, or NIL when nothing is left to repair; its
effects; and whether it made an operation, whose identifier is that of NUMBER. \"REC-01 and REC-02 finish for
every participant before REC-03 and REC-04 start. A tombstone written by REC-02 is therefore purged from the
other participants in the same pass\"."
  (let ((receipt (receipt-finding state)))
    (if receipt
        (destructuring-bind (subject of) (rest receipt)
          (let ((account (account-named state subject)))
            (if account
                (multiple-value-bind (next outcome effects)
                    ;; "The last-administrator guard is not applied. No principal and no Idempotency-Key"
                    (deletion-admitted state account (made-identifier operation number)
                                       :reconciliation nil nil)
                  (declare (ignore outcome))
                  (values next (cons '(:rec-01) effects) t))
                ;; "From REC-02 the operation ID is the receipt's"
                (multiple-value-bind (next effects) (tombstone-recorded state subject of)
                  (values next (cons '(:rec-02) effects) nil)))))
        (destructuring-bind (&optional rule participant subject of) (purge-finding state)
          (if rule
              (values (purged state participant subject of) (list (list rule :receipt)) nil)
              (values nil '() nil))))))

(defun reconciled (state operation stops-after)
  "The full pass, whose new operations are named from the text OPERATION. STOPS-AFTER is NIL, or how many
repairs are made before something fails or a stop leaves the pass: what was done stays, and the next pass does
the rest. The next state; whether the pass was whole; the effects; and how many identifiers it made."
  (labels ((next (state done made effects)
             (multiple-value-bind (after more made?) (repaired state operation made)
               (cond ((null after)
                      (values state t (append effects '((:rec-05))) made))
                     ((eql stops-after done) (values state nil effects made))
                     (t (next after (1+ done) (if made? (1+ made) made) (append effects more)))))))
    (next state 0 0 '())))

(defun unknown-counts (lists)
  (mapcar (lambda (list) (cons (first list) (length (rest list)))) lists))

(defmethod apply-command ((name (eql :start)) state arguments)
  "The application starts, after a former process has ended or as its end, with BUILD or that of before. It
reconciles \"after Koseki has started and before any participant service starts\". The outcome is (:STARTED
COUNTS WARNING?), the COUNTS by participant of the subjects that the one warning is about, and whether there is
an administrator to warn of, asked \"so that a KAC-11 of the same start is seen\"; or
:DELETION-RECONCILIATION-FAILED, after which no process runs. OPERATION and STOPS-AFTER are as in RECONCILED."
  (destructuring-bind (&key operation stops-after (build (getf (state-worker state) :build))) arguments
    (multiple-value-bind (next whole? effects)
        (reconciled (changed-state state :worker (altered (next-worker state) :build build))
                    operation stops-after)
      (if whole?
          (values next
                  (list :started (unknown-counts (unknown-data next)) (no-active-admin? next))
                  effects)
          (values (changed-state next :worker (altered (state-worker next) :running? nil))
                  :deletion-reconciliation-failed effects)))))

(defmethod apply-command ((name (eql :purge-unknown-subjects)) state arguments)
  "The operator command. It \"does not run beside serve\". Without CONFIRMED? it counts (the owner, 2026-12-31)
and nothing changes. With it, it \"runs the full reconciliation pass first. Then, for each unknown subject, it
applies KAC-12 with a new operation ID ..., and runs the purge of every participant of the running build with
that subject ID and operation ID, as REC-03 does\", which is what the second pass here finds to do."
  (destructuring-bind (&key operation confirmed?) arguments
    (cond ((getf (state-worker state) :running?) (values state :operator-lock-held '()))
          ((not confirmed?)
           (values state (list :unknown-subjects (unknown-counts (unknown-data state))) '()))
          (t
           (multiple-value-bind (state whole? effects made) (reconciled state operation nil)
             (assert whole?)
             (let ((unknown (unknown-data state)))
               (dolist (subject (sort (remove-duplicates (reduce #'append (mapcar #'rest unknown))
                                                         :test #'string=)
                                      #'string<))
                 (multiple-value-bind (next more)
                     (tombstone-recorded state subject (made-identifier operation made))
                   (setf state next
                         made (1+ made)
                         effects (append effects more))))
               (multiple-value-bind (state whole? more) (reconciled state operation nil)
                 (assert whole?)
                 (values state (list :unknown-subjects-purged (unknown-counts unknown))
                         (append effects more)))))))))

;;; Reading the audit events

(defmethod apply-command ((name (eql :list-events)) state arguments)
  "ADR 0014: \"audit events are readable only through GET /audit-events\", and \"no API operation edits or
deletes one\". The outcome has every event about SUBJECT, of KIND, and from FROM to UNTIL, both included
(the owner, 2026-12-31), each NIL when it was not asked for. The list is \"newest first by identifier\", and
an event has no identifier here: they are in the order appended, and how the pages of LIMIT events are cut
and ordered is held by whoever compares this."
  (destructuring-bind (&key subject kind from until limit) arguments
    (declare (ignore limit))
    (values state
            (cons :events
                  (remove-if-not (lambda (event)
                                   (and (or (null subject) (equal subject (getf event :subject)))
                                        (or (null kind) (eq kind (getf event :kind)))
                                        (or (null from) (<= from (getf event :at)))
                                        (or (null until) (<= (getf event :at) until))))
                                 (state-events state)))
            '())))
