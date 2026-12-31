(in-package #:konbini.service.koseki.tests)

;;;; Generated histories of the model: what the model may never do, and that the schema
;;;; and the verifier agree with it.

(defparameter *history-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 5) (:provision-subject . 1) (:read-subject . 1)
                        (:replace-subject . 4) (:disable-subject . 2) (:enable-subject . 1)
                        (:sign-in . 9) (:authenticate . 12) (:advance-clock . 7)
                        (:rotate-session . 6) (:revoke-session . 3) (:change-password . 3)))
  "Every command the model has a transition for, each as often as its weight: a session has to
be issued and time to pass before most cases of :AUTHENTICATE exist.")

(defun history-trail (history)
  "For each command of HISTORY: the command, the state before, the state after, the outcome
and the effects."
  (nlet next ((rest history) (state (initial-state +history-start-ms+)) (trail '()))
    (if (endp rest)
        (nreverse trail)
        (multiple-value-bind (after outcome effects) (run-command state (first rest))
          (next (rest rest) after
                (cons (list (first rest) state after outcome effects) trail))))))

(defun history-end (history)
  (reduce (lambda (state command) (values (run-command state command)))
          history :initial-value (initial-state +history-start-ms+)))

(defun history-steps (seed)
  "The steps of 400 histories of every command, as HISTORY-TRAIL gives them."
  (let ((source (make-random-source seed))
        (generator (gen-history *history-commands* 60)))
    (alexandria:mappend (lambda (number)
                          (declare (ignore number))
                          (history-trail (funcall generator source)))
                        (alexandria:iota 400))))

(defun history-outcome (step)
  "The outcome's word: that of a session that passed is a list with what it gives."
  (let ((outcome (fourth step)))
    (if (consp outcome) (first outcome) outcome)))

(defun history-tally (keys)
  "How often each of KEYS is there: a function of a key."
  (let ((counts (make-hash-table :test 'equal)))
    (dolist (key keys) (incf (gethash key counts 0)))
    (lambda (key) (gethash key counts 0))))

(defun history-property (name predicate &rest options)
  "CHECK-PROPERTY over histories of up to 60 of every command."
  (apply #'check-property name (gen-history *history-commands* 60) predicate options))

(define-test the-histories-reach-every-outcome-and-transition
  ;; a generator that stops producing a case would weaken every property unseen
  (let* ((steps (history-steps 1))
         (outcomes (remove-duplicates
                    (mapcar (lambda (step) (list (first (first step)) (history-outcome step)))
                            steps)
                    :test #'equal))
         (transitions (remove-duplicates
                       (alexandria:mappend (lambda (step) (mapcar #'first (fifth step)))
                                           steps))))
    (is equal '()
        (set-exclusive-or
         '((:create-admin :created) (:create-admin :login-name-conflict)
           (:provision-subject :created) (:provision-subject :login-name-conflict)
           (:read-subject :account) (:read-subject :account-not-found)
           (:replace-subject :updated) (:replace-subject :unchanged)
           (:replace-subject :account-not-found) (:replace-subject :login-name-conflict)
           (:replace-subject :revision-precondition-failed) (:replace-subject :last-admin)
           (:disable-subject :disabled) (:disable-subject :unchanged)
           (:disable-subject :account-not-found) (:disable-subject :last-admin)
           (:disable-subject :revision-precondition-failed)
           (:enable-subject :enabled) (:enable-subject :unchanged)
           (:enable-subject :account-not-found)
           (:enable-subject :revision-precondition-failed)
           (:sign-in :signed-in) (:sign-in :authentication-failed)
           (:authenticate :authenticated) (:authenticate :authentication-failed)
           (:authenticate :forbidden)
           (:rotate-session :rotated) (:rotate-session :authentication-failed)
           (:revoke-session :revoked) (:revoke-session :unchanged) (:revoke-session :not-found)
           (:change-password :password-changed) (:change-password :current-password-rejected)
           (:change-password :authentication-failed)
           (:advance-clock :advanced))
         outcomes :test #'equal))
    ;; an unknown subject is tried beside accounts too, not only in an empty database
    (true (some (lambda (step)
                  (and (eq :account-not-found (fourth step)) (state-accounts (second step))))
                steps))
    ;; a revision that was once right is tried, and one that is not yet
    (flet ((refused? (compare)
             (some (lambda (step)
                     (destructuring-bind ((name &key subject expected-revision &allow-other-keys)
                                          before after outcome effects)
                         step
                       (declare (ignore name after effects))
                       (and (eq :revision-precondition-failed outcome)
                            (funcall compare expected-revision
                                     (account-revision
                                      (find subject (state-accounts before)
                                            :key #'account-subject :test #'string=))))))
                   steps)))
      (true (refused? #'<))
      (true (refused? #'>)))
    (is equal '() (set-exclusive-or '(:kac-01 :kac-02 :kac-03 :kac-04 :kac-05 :kac-06 :pwd-01
                                      :pwd-02 :pwd-03 :pwd-05 :pwd-07 :ses-01 :ses-02 :ses-03
                                      :ses-04 :ses-05 :ses-06 :ses-10 :aud-01)
                                    transitions))))

(defun history-sign-in-case (step)
  "Which guard of PWD-02 the sign-in STEP met first, or what passed."
  (destructuring-bind ((name &key login-name password &allow-other-keys) before after outcome
                       effects)
      step
    (declare (ignore name after))
    (let ((account (find login-name (state-accounts before)
                         :key #'account-login-name :test #'string=)))
      (cond ((eq :signed-in outcome) (first (first effects)))
            ((null account) :unknown-name)
            ((null (account-password account)) :no-password)
            ((eq :disabled (account-state account)) :disabled)
            (t password)))))

(defun history-session-cases (step)
  "What is true of the session that the step presented, as a list of words. The boundaries are
told from the times alone, whatever the model answered."
  (destructuring-bind ((name &key session evidence absolute-ms idle-ms &allow-other-keys)
                       before after outcome effects)
      step
    (declare (ignore name after outcome effects))
    (let ((found (find session (getf (projection before) :sessions)
                       :key (lambda (session) (getf session :id)) :test #'string=))
          (now (state-now before)))
      (cond ((null found) '(:absent))
            ((not (eq :right evidence)) (list evidence))
            ((getf found :revoked-at) '(:revoked))
            (t (let ((idle-left (- (+ (getf found :last-used-at) idle-ms) now))
                     (absolute-left (- (+ (getf found :issued-at) absolute-ms) now))
                     (unused (- now (getf found :last-used-at))))
                 (remove nil
                         (list (and (= 0 idle-left) (plusp absolute-left) :idle-ends)
                               (and (= 1 idle-left) (plusp absolute-left) :idle-almost)
                               (and (= 0 absolute-left) (plusp idle-left) :absolute-ends)
                               (and (= 1 absolute-left) (plusp idle-left) :absolute-almost)
                               (and (= 60000 unused) :not-yet-touched)
                               (and (= 60001 unused) :just-touched)
                               (and (minusp unused) :clock-set-back)))))))))

(defun history-owner-cases (step)
  "What is true of the session that a :ROTATE-SESSION, :REVOKE-SESSION or :CHANGE-PASSWORD names,
beside the word of the command: told from the rows and the times, whatever the model answered."
  (destructuring-bind ((name &key session subject current absolute-ms idle-ms &allow-other-keys)
                       before after outcome effects)
      step
    (declare (ignore after outcome effects))
    (let ((found (find session (getf (projection before) :sessions)
                       :key (lambda (session) (getf session :id)) :test #'string=))
          (now (state-now before)))
      (mapcar (lambda (case) (list name case))
              (append (unless (member current '(nil :right)) (list current))
                      (cond ((null found) '(:absent))
                            ((string/= subject (getf found :subject)) '(:foreign))
                            ((getf found :revoked-at) '(:revoked))
                            ((>= now (+ (getf found :issued-at) absolute-ms)) '(:absolute-ended))
                            ((>= now (+ (getf found :last-used-at) idle-ms)) '(:idle-ended))
                            ((/= (getf found :issued-at) (getf found :last-used-at))
                             '(:live :used-since))
                            (t '(:live))))))))

(defun history-rotated-away-uses (steps)
  "The names of the commands of STEPS that present a session after a rotation replaced it."
  (let ((replaced (make-hash-table :test 'equal))
        (uses '()))
    (dolist (step steps uses)
      (destructuring-bind (name &key session &allow-other-keys) (first step)
        (when (gethash session replaced) (push name uses))
        (when (eq :rotated (history-outcome step)) (setf (gethash session replaced) t))))))

(defun history-mutual-demotions (steps)
  "How many steps of STEPS are an administrator's try to demote the last one, who demoted the
former before."
  (let ((demoted (make-hash-table :test 'equal)))
    (count-if (lambda (step)
                (destructuring-bind (name &key subject actor changes &allow-other-keys) (first step)
                  (when (and (eq :replace-subject name)
                             (equal '(:permissions ()) changes)
                             (string/= subject actor))
                    (case (history-outcome step)
                      (:updated (setf (gethash (cons actor subject) demoted) t) nil)
                      (:last-admin (gethash (cons subject actor) demoted))))))
              steps)))

(define-test the-histories-try-each-case-of-the-owners-commands-often-enough
  (let* ((steps (history-steps 1))
         (cases (history-tally
                 (alexandria:mappend #'history-owner-cases
                                     (remove-if-not (lambda (step)
                                                      (member (caar step)
                                                              '(:rotate-session :revoke-session
                                                                :change-password)))
                                                    steps))))
         (outcomes (history-tally (mapcar (lambda (step)
                                            (list (caar step) (history-outcome step)))
                                          steps)))
         (reused (history-tally (history-rotated-away-uses steps))))
    (flet ((at-least (minimum tally cases)
             (dolist (case cases)
               (true (<= minimum (funcall tally case)) "~S came ~D times, not ~D" case
                     (funcall tally case) minimum))))
      (at-least 5 cases
                (alexandria:map-product #'list '(:rotate-session :revoke-session :change-password)
                                        '(:absent :foreign :revoked :idle-ended :live :used-since)))
      (at-least 5 cases '((:rotate-session :absolute-ended) (:revoke-session :absolute-ended)))
      (at-least 5 cases '((:change-password :wrong) (:change-password :right-and-blocked)))
      (at-least 50 outcomes '((:rotate-session :rotated) (:revoke-session :revoked)
                              (:change-password :password-changed)))
      (at-least 20 outcomes '((:replace-subject :updated) (:replace-subject :last-admin)
                              (:replace-subject :revision-precondition-failed)))
      ;; "a retry carries the old, now revoked, session"
      (at-least 10 reused '(:authenticate :rotate-session))
      (at-least 3 reused '(:revoke-session :change-password))
      (true (<= 5 (history-mutual-demotions steps)) "~D demotions were mutual"
            (history-mutual-demotions steps)))))

(define-test the-histories-try-each-case-of-a-sign-in-and-of-a-session-often-enough
  (let* ((steps (history-steps 1))
         (outcome (history-tally (mapcar (lambda (step)
                                           (list (first (first step)) (history-outcome step)))
                                         steps))))
    (flet ((of (name) (remove name steps :key #'caar :test-not #'eq))
           (at-least (minimum tally cases)
             (dolist (case cases)
               (true (<= minimum (funcall tally case)) "~S came ~D times, not ~D" case
                     (funcall tally case) minimum))))
      (at-least 50 outcome '((:sign-in :signed-in) (:sign-in :authentication-failed)
                             (:authenticate :authenticated) (:authenticate :authentication-failed)))
      (at-least 20 outcome '((:authenticate :forbidden)))
      (at-least 10 (history-tally (mapcar #'history-sign-in-case (of :sign-in)))
                '(:pwd-02 :pwd-03 :unknown-name :no-password :disabled :wrong
                  :right-and-blocked))
      (at-least 5 (history-tally (alexandria:mappend #'history-session-cases (of :authenticate)))
                '(:absent :wrong-secret :unaccepted-key :revoked :idle-ends :idle-almost
                  :absolute-ends :absolute-almost :not-yet-touched :just-touched
                  :clock-set-back)))))

(define-test a-history-holds-only-the-commands-asked-for
  (let ((history (funcall (gen-history '(:create-admin) 30) (make-random-source 3))))
    (true (plusp (length history)))
    (true (every (lambda (command) (eq :create-admin (first command))) history))))

(define-test a-seed-gives-one-history-and-it-reads-back
  (flet ((history () (funcall (gen-history *history-commands* 60) (make-random-source 5))))
    (is equal (history) (history))
    (is equal (history) (read-from-string (prin1-to-string (history))))))

(defun history-written (step)
  "What the effects of STEP say was written."
  (alexandria:mappend #'rest (fifth step)))

(defun history-parts (step part)
  "Two values: PART of the projection before STEP, and after it."
  (values (getf (projection (second step)) part) (getf (projection (third step)) part)))

(defun history-accounts-sound? (step)
  "One account at most changes, the one that the command names, and only when an effect says so."
  (destructuring-bind (name &key subject login-name &allow-other-keys) (first step)
    (multiple-value-bind (before after) (history-parts step :accounts)
      (if (intersection '(:account :permissions :password) (history-written step))
          (let ((changed (set-difference after before :test #'equal)))
            (and (= 1 (length changed))
                 (if (eq :sign-in name)
                     (string= login-name (getf (first changed) :login-name))
                     (string= subject (getf (first changed) :subject)))))
          (equal before after)))))

(defun history-sessions-sound? (step)
  "SES-01 adds one session, and SES-03 one beside the change of the one it replaces. SES-02, SES-04
and SES-10 change the one presented, and SES-05 those of the subject. Nothing else touches any."
  (destructuring-bind ((name &key session new-session subject &allow-other-keys) state-before
                       state-after
                       outcome effects)
      step
    (declare (ignore name state-before state-after outcome))
    (multiple-value-bind (before after) (history-parts step :sessions)
      (let ((changed (set-difference after before :test #'equal)))
        (cond ((not (member :session (history-written step))) (equal before after))
              ((assoc :ses-05 effects)
               (and changed (= (length before) (length after))
                    (every (lambda (each) (string= subject (getf each :subject))) changed)))
              ((assoc :ses-03 effects)
               (and (= (length after) (1+ (length before)))
                    (null (set-exclusive-or (list session new-session)
                                            (mapcar (lambda (each) (getf each :id)) changed)
                                            :test #'string=))))
              (t (and (= 1 (length changed))
                      (string= session (getf (first changed) :id))
                      (= (length after)
                         (+ (length before) (if (assoc :ses-01 effects) 1 0))))))))))

(defun history-events-sound? (step)
  "The events of before stay as they were, and each AUD-01 appends one, at this moment."
  (multiple-value-bind (before after) (history-parts step :events)
    (let ((start (mismatch before after :test #'equal))
          (count (count :aud-01 (fifth step) :key #'first)))
      (and (= (length after) (+ (length before) count))
           (or (null start) (= start (length before)))
           (every (lambda (event) (= (state-now (second step)) (getf event :at)))
                  (nthcdr (length before) after))))))

(define-test a-step-changes-only-what-its-effects-name
  (dolist (part (list #'history-accounts-sound? #'history-sessions-sound?
                      #'history-events-sound?))
    (true (history-property
           "a refusal and a read change nothing; what changes is what the effects name"
           (lambda (history) (every part (history-trail history)))))))

(define-test what-a-person-does-to-sessions-and-the-password-moves-no-revision
  ;; the state model's invariant 9
  (true (history-property
         "what is done to sessions and to a password changes a password at most"
         (lambda (history)
           (every (lambda (step)
                    (or (not (member (first (first step))
                                     '(:sign-in :authenticate :rotate-session :revoke-session
                                       :change-password)))
                        (multiple-value-bind (before after) (history-parts step :accounts)
                          (flet ((bare (account)
                                   (alexandria:remove-from-plist account :password)))
                            (equal (mapcar #'bare before) (mapcar #'bare after))))))
                  (history-trail history))))))

(define-test a-revoked-session-never-changes-and-never-passes
  ;; the state model's invariants 3, 4 and 27
  (true (history-property
         "revocation is terminal"
         (lambda (history)
           (every (lambda (step)
                    (multiple-value-bind (before after) (history-parts step :sessions)
                      (let ((revoked (remove nil before
                                             :key (lambda (each) (getf each :revoked-at)))))
                        (and (subsetp revoked after :test #'equal)
                             (not (and (eq :authenticated (history-outcome step))
                                       (find (getf (rest (first step)) :session) revoked
                                             :key (lambda (each) (getf each :id))
                                             :test #'string=)))))))
                  (history-trail history))))))

(defun history-event-due? (step)
  "True when a transition of STEP is one whose rule says \"append one audit event\". Those of KAC-05
and KAC-06 are not in the model yet (WP30)."
  (some (lambda (effect)
          (member (first effect) '(:kac-01 :kac-03 :pwd-03 :pwd-07 :ses-01 :ses-03 :ses-04)))
        (fifth step)))

(defun history-actor (step)
  "Who acted in STEP: the principal that the command names, else the owner of what it presents."
  (destructuring-bind (name &key subject actor login-name &allow-other-keys) (first step)
    (ecase name
      (:create-admin nil)
      ((:provision-subject :replace-subject :revoke-session) actor)
      ((:rotate-session :change-password) subject)
      (:sign-in (account-subject (find login-name (state-accounts (second step))
                                       :key #'account-login-name :test #'string=))))))

(define-test each-command-that-changes-something-has-its-event-with-its-actor-and-request
  (true (history-property
         "an event for each transition that names one, by who acted, and none beside"
         (lambda (history)
           (every (lambda (step)
                    (multiple-value-bind (before after) (history-parts step :events)
                      (let ((new (nthcdr (length before) after)))
                        (if (history-event-due? step)
                            (and new
                                 (every (lambda (event)
                                          (and (equal (history-actor step) (getf event :actor))
                                               (equal (getf (rest (first step)) :request)
                                                      (getf event :request))))
                                        new))
                            (null new)))))
                  (history-trail history))))))

(defun history-active-sessions (state subject)
  "The sessions of SUBJECT in STATE that are not revoked."
  (remove-if-not (lambda (session)
                   (and (string= subject (getf session :subject))
                        (null (getf session :revoked-at))))
                 (getf (projection state) :sessions)))

(define-test a-rotation-replaces-one-session-by-one
  ;; SES-03, and the state model's invariant 6
  (true (history-property
         "a rotation revokes its predecessor and leaves as many active sessions as before"
         (lambda (history)
           (every (lambda (step)
                    (destructuring-bind (name &key session new-session subject &allow-other-keys)
                        (first step)
                      (declare (ignore name))
                      (or (not (eq :rotated (history-outcome step)))
                          (flet ((ids (state)
                                   (mapcar (lambda (each) (getf each :id))
                                           (history-active-sessions state subject))))
                            (null (set-exclusive-or
                                   (cons new-session
                                         (remove session (ids (second step)) :test #'string=))
                                   (ids (third step)) :test #'string=))))))
                  (history-trail history))))))

(define-test no-chain-of-rotations-outlives-its-sign-in
  ;; the state model's invariant 32. The time of the sign-in is taken from the trail, not from the
  ;; session, so a rotation that moves the issue time is found
  (true (history-property
         "nothing passes once the absolute lifetime is over since the sign-in"
         (lambda (history)
           (let ((signed-in-at (make-hash-table :test 'equal)))
             (every (lambda (step)
                      (destructuring-bind (name &key session new-session absolute-ms
                                           &allow-other-keys)
                          (first step)
                        (declare (ignore name))
                        (let ((now (state-now (second step))))
                          (case (history-outcome step)
                            (:signed-in (setf (gethash session signed-in-at) now))
                            (:authenticated (< now (+ (gethash session signed-in-at)
                                                      absolute-ms)))
                            (:rotated (setf (gethash new-session signed-in-at)
                                            (gethash session signed-in-at))
                             (< now (+ (gethash session signed-in-at) absolute-ms)))
                            (t t)))))
                    (history-trail history)))))))

(define-test a-changed-password-ends-every-session-and-a-refused-one-none
  ;; PWD-07 with SES-05, and PWD-05
  (true (history-property
         "a password change leaves no active session of its account"
         (lambda (history)
           (every (lambda (step)
                    (destructuring-bind (name &key subject &allow-other-keys) (first step)
                      (or (not (eq :change-password name))
                          (if (eq :password-changed (history-outcome step))
                              (null (history-active-sessions (third step) subject))
                              (equal (projection (second step)) (projection (third step)))))))
                  (history-trail history))))))

(define-test each-session-has-one-event-and-an-active-account-while-it-is-active
  ;; SES-01 and SES-03, and the state model's invariants 1 and 2. Which session the event of a
  ;; rotation names is ROTATION-EVENT-RESOURCE's to say, so this counts those
  (true (history-property
         "sessions against events and accounts"
         (lambda (history)
           (destructuring-bind (&key accounts sessions events) (projection (history-end history))
             (flet ((ids (list key) (mapcar (lambda (each) (getf each key)) list))
                    (of (kind) (remove kind events
                                       :key (lambda (each) (getf each :kind)) :test-not #'eq)))
               (and (let ((issued (ids (of :session-issued) :resource)))
                      (and (subsetp issued (ids sessions :id) :test #'string=)
                           (= (length issued)
                              (length (remove-duplicates issued :test #'string=)))
                           (= (length sessions)
                              (+ (length issued) (length (of :session-rotated))))))
                    (every (lambda (session)
                             (or (getf session :revoked-at)
                                 (find-if (lambda (account)
                                            (and (string= (getf account :subject)
                                                          (getf session :subject))
                                                 (eq :active (getf account :state))))
                                          accounts)))
                           sessions))))))))

(define-test no-history-removes-the-last-counted-administrator
  ;; the state model's invariant 18
  (true (history-property
         "a counted administrator remains once there was one"
         (lambda (history)
           (every (lambda (step)
                    (or (null (counted-administrators (second step)))
                        (counted-administrators (third step))))
                  (history-trail history))))))

(define-test the-schema-holds-every-state-and-the-verifier-agrees
  ;; The rows are the model's own, by STORE-STATE!, and no production write is in them
  (with-database (path)
    (true (history-property
           "the state of a history is stored, read back and sound"
           (lambda (history)
             (let ((state (history-end history)))
               (with-connection (connection path)
                 (with-write-transaction (connection)
                   (dolist (table '("audit_events" "sessions" "account_permissions"
                                    "password_credentials" "accounts"))
                     (execute! connection (format nil "DELETE FROM ~A" table)))
                   (store-state! connection state))
                 (and (equal (projection state) (state-in-database connection))
                      (equal (if (no-active-admin? state) '("no-active-admin") '())
                             (mapcar #'finding-name (verify-invariants path)))))))
           :cases 60))))

;;; The replay

(defun history-model-as-system (&key (change (lambda (command outcome)
                                               (declare (ignore command))
                                               outcome))
                                  (view #'projection))
  "Two functions that stand for a system under test: the model itself, each outcome changed
by CHANGE and each projection read by VIEW."
  (let ((state (initial-state +history-start-ms+)))
    (values (lambda (command)
              (multiple-value-bind (next outcome) (run-command state command)
                (setf state next)
                (funcall change command outcome)))
            (lambda () (funcall view state)))))

(defparameter *history-example*
  '((:create-admin :subject "s-1" :login-name "ren" :phc "$argon2id$1")
    (:read-subject :subject "s-1")
    (:disable-subject :subject "s-1" :expected-revision 1)
    (:advance-clock :by-ms 1)))

(defun history-replay (&rest options)
  "The step, expected and actual of the mismatch when *HISTORY-EXAMPLE* is replayed, or the
number of steps."
  (multiple-value-bind (apply! observe) (apply #'history-model-as-system options)
    (handler-case (replay-history! *history-example* apply! observe)
      (history-mismatch (condition)
        (list (history-mismatch-step condition) (history-mismatch-expected condition)
              (history-mismatch-actual condition))))))

(define-test a-replay-reports-the-first-step-that-differs
  (is = 4 (history-replay))
  (is equal '(3 :last-admin :disabled)
      (history-replay :change (lambda (command outcome)
                                (declare (ignore command))
                                (if (eq :last-admin outcome) :disabled outcome))))
  ;; a right outcome with a write that was not declared
  (destructuring-bind (step expected actual)
      (history-replay :view (lambda (state)
                              (append (projection state)
                                      (when (state-accounts state) '(:extra t)))))
    (is = 1 step)
    (is equal (append expected '(:extra t)) actual))
  ;; a write beside a refusal that is itself right
  (let ((refused? nil))
    (destructuring-bind (step expected actual)
        (history-replay :change (lambda (command outcome)
                                  (declare (ignore command))
                                  (when (eq :last-admin outcome) (setf refused? t))
                                  outcome)
                        :view (lambda (state)
                                (append (projection state) (when refused? '(:extra t)))))
      (is = 3 step)
      (is equal (append expected '(:extra t)) actual))))

(defun history-kept-by-rotation (state)
  "The projection of STATE as a system shows it whose rotation leaves the replaced session active."
  (let* ((projection (projection state))
         (rotated-at (mapcar (lambda (event) (getf event :at))
                             (remove :session-rotated (getf projection :events)
                                     :key (lambda (event) (getf event :kind)) :test-not #'eq))))
    (flet ((kept (session)
             (if (member (getf session :revoked-at) rotated-at)
                 (append (alexandria:remove-from-plist session :revoked-at) '(:revoked-at nil))
                 session)))
      (list :accounts (getf projection :accounts)
            :sessions (mapcar #'kept (getf projection :sessions))
            :events (getf projection :events)))))

(define-test a-fault-is-shrunk-to-the-few-commands-that-show-it
  (flet ((agrees? (history)
           (multiple-value-bind (apply! observe)
               (history-model-as-system :view #'history-kept-by-rotation)
             (= (length history) (replay-history! history apply! observe)))))
    (multiple-value-bind (passed? failure)
        ;; the report of this failure is no news
        (let ((*error-output* (make-broadcast-stream)))
          (check-property "a rotation that keeps the replaced session"
                          (gen-history *history-commands* 60) #'agrees? :seed 1))
      (false passed?)
      (let ((shrunk (konbini.lib.test-support:property-failure-shrunk failure)))
        ;; an account, a sign-in and the rotation; at most one more, a renaming in between
        (true (<= 3 (length shrunk) 4) "~S" shrunk)
        (is eq :rotate-session (first (alexandria:lastcar shrunk)))
        (fail (agrees? shrunk) 'history-mismatch)))))

(define-test a-mismatch-says-what-is-needed-to-run-it-again
  (let ((report (handler-case (multiple-value-bind (apply! observe)
                                  (history-model-as-system :change (constantly :wrong))
                                (replay-history! *history-example* apply! observe)
                                "no mismatch")
                  (history-mismatch (condition) (princ-to-string condition)))))
    (dolist (part (list +model-version+ "step 1" ":CREATE-ADMIN" ":CREATED" ":WRONG"
                        (loaded-sqlite-version) (lisp-implementation-version)))
      (true (search part report) "~A is not in the report" part))))
