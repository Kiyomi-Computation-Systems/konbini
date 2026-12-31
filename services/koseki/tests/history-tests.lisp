(in-package #:konbini.service.koseki.tests)

;;;; Generated histories of the accounts: what the model may never do, and that the schema
;;;; and the verifier agree with it.

(defparameter *history-commands*
  '(:create-admin :provision-subject :read-subject :replace-subject :disable-subject
    :enable-subject :advance-clock)
  "Every command the model has a transition for.")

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

(defun history-property (name predicate &rest options)
  "CHECK-PROPERTY over histories of up to 30 of every command."
  (apply #'check-property name (gen-history *history-commands* 30) predicate options))

(define-test the-histories-reach-every-outcome-and-transition
  ;; a generator that stops producing a case would weaken every property unseen
  (let* ((source (make-random-source 1))
         (generator (gen-history *history-commands* 30))
         (steps (alexandria:mappend (lambda (number)
                                      (declare (ignore number))
                                      (history-trail (funcall generator source)))
                                    (alexandria:iota 200)))
         (outcomes (remove-duplicates
                    (mapcar (lambda (step) (list (first (first step)) (fourth step))) steps)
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
    (is equal '() (set-exclusive-or '(:kac-01 :kac-02 :kac-03 :kac-04 :kac-05 :kac-06 :pwd-01)
                                    transitions))))

(define-test a-history-holds-only-the-commands-asked-for
  (let ((history (funcall (gen-history '(:create-admin) 30) (make-random-source 3))))
    (true (plusp (length history)))
    (true (every (lambda (command) (eq :create-admin (first command))) history))))

(define-test a-seed-gives-one-history-and-it-reads-back
  (flet ((history () (funcall (gen-history *history-commands* 30) (make-random-source 5))))
    (is equal (history) (history))
    (is equal (history) (read-from-string (prin1-to-string (history))))))

(define-test a-step-changes-only-what-its-effects-name
  (true (history-property
         "a refusal and a read change nothing; a revision moves with the account alone"
         (lambda (history)
           (every (lambda (step)
                    (destructuring-bind (command before after outcome effects) step
                      (declare (ignore outcome))
                      (let ((written (alexandria:mappend #'rest effects)))
                        (if (null written)
                            (equal (projection before) (projection after))
                            (let ((changed (set-difference (projection after) (projection before)
                                                           :test #'equal)))
                              (and (= 1 (length changed))
                                   (string= (getf (rest command) :subject)
                                            (getf (first changed) :subject))))))))
                  (history-trail history))))))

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
  ;; The rows are the model's own, by STORE-ACCOUNTS!: no production write exists yet
  (with-database (path)
    (true (history-property
           "the accounts of a history are stored, read back and sound"
           (lambda (history)
             (let ((state (history-end history)))
               (with-connection (connection path)
                 (with-write-transaction (connection)
                   (dolist (table '("account_permissions" "password_credentials" "accounts"))
                     (execute! connection (format nil "DELETE FROM ~A" table)))
                   (store-accounts! connection state))
                 (and (equal (projection state) (accounts-in-database connection))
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
                              (append (projection state) (when (state-accounts state) '(:extra)))))
    (is = 1 step)
    (is equal (append expected '(:extra)) actual))
  ;; a write beside a refusal that is itself right
  (let ((refused? nil))
    (destructuring-bind (step expected actual)
        (history-replay :change (lambda (command outcome)
                                  (declare (ignore command))
                                  (when (eq :last-admin outcome) (setf refused? t))
                                  outcome)
                        :view (lambda (state)
                                (append (projection state) (when refused? '(:extra)))))
      (is = 3 step)
      (is equal (append expected '(:extra)) actual))))

(define-test a-mismatch-says-what-is-needed-to-run-it-again
  (let ((report (handler-case (multiple-value-bind (apply! observe)
                                  (history-model-as-system :change (constantly :wrong))
                                (replay-history! *history-example* apply! observe)
                                "no mismatch")
                  (history-mismatch (condition) (princ-to-string condition)))))
    (dolist (part (list +model-version+ "step 1" ":CREATE-ADMIN" ":CREATED" ":WRONG"
                        (loaded-sqlite-version) (lisp-implementation-version)))
      (true (search part report) "~A is not in the report" part))))
