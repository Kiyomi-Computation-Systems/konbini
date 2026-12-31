(in-package #:konbini.service.koseki.tests)

;;;; Generated histories of the model: what the model may never do, and that the schema
;;;; and the verifier agree with it.

(defparameter *history-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 5) (:provision-subject . 1) (:read-subject . 1)
                        (:replace-subject . 3) (:disable-subject . 2) (:enable-subject . 1)
                        (:sign-in . 8) (:authenticate . 10) (:advance-clock . 5)))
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
  "The steps of 200 histories of every command, as HISTORY-TRAIL gives them."
  (let ((source (make-random-source seed))
        (generator (gen-history *history-commands* 60)))
    (alexandria:mappend (lambda (number)
                          (declare (ignore number))
                          (history-trail (funcall generator source)))
                        (alexandria:iota 200))))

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
                                      :pwd-02 :pwd-03 :pwd-05 :ses-01 :ses-02 :ses-05 :ses-06
                                      :ses-10 :aud-01)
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
  "SES-01 adds one session. SES-02 and SES-10 change the one presented, and SES-05 those of the
subject. Nothing else touches any."
  (destructuring-bind ((name &key session subject &allow-other-keys) state-before state-after
                       outcome effects)
      step
    (declare (ignore name state-before state-after outcome))
    (multiple-value-bind (before after) (history-parts step :sessions)
      (let ((changed (set-difference after before :test #'equal)))
        (cond ((not (member :session (history-written step))) (equal before after))
              ((assoc :ses-05 effects)
               (and changed (= (length before) (length after))
                    (every (lambda (each) (string= subject (getf each :subject))) changed)))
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

(define-test signing-in-and-authenticating-move-no-revision
  ;; the state model's invariant 9
  (true (history-property
         "sign-in and authentication change a password at most"
         (lambda (history)
           (every (lambda (step)
                    (or (not (member (first (first step)) '(:sign-in :authenticate)))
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

(define-test each-session-has-one-event-and-an-active-account-while-it-is-active
  ;; SES-01, and the state model's invariants 1 and 2
  (true (history-property
         "sessions against events and accounts"
         (lambda (history)
           (destructuring-bind (&key accounts sessions events) (projection (history-end history))
             (flet ((ids (list key) (sort (mapcar (lambda (each) (getf each key)) list)
                                          #'string<)))
               (and (equal (ids sessions :id)
                           (ids (remove :session-issued events
                                        :key (lambda (each) (getf each :kind)) :test-not #'eq)
                                :resource))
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

(define-test a-mismatch-says-what-is-needed-to-run-it-again
  (let ((report (handler-case (multiple-value-bind (apply! observe)
                                  (history-model-as-system :change (constantly :wrong))
                                (replay-history! *history-example* apply! observe)
                                "no mismatch")
                  (history-mismatch (condition) (princ-to-string condition)))))
    (dolist (part (list +model-version+ "step 1" ":CREATE-ADMIN" ":CREATED" ":WRONG"
                        (loaded-sqlite-version) (lisp-implementation-version)))
      (true (search part report) "~A is not in the report" part))))
