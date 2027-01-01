(in-package #:konbini.service.koseki.tests)

;;;; Generated histories of the model: what the model may never do, and that the schema
;;;; and the verifier agree with it.

(defparameter *history-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 5) (:provision-subject . 1) (:read-subject . 1)
                        (:replace-subject . 4) (:disable-subject . 2) (:enable-subject . 1)
                        (:sign-in . 9) (:authenticate . 12) (:advance-clock . 7)
                        (:rotate-session . 6) (:revoke-session . 3) (:change-password . 3)))
  "The commands that need no token, each as often as its weight: a session has to be issued and time to
pass before most cases of :AUTHENTICATE exist.")

(defparameter *history-token-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 6) (:provision-subject . 4) (:read-subject . 1)
                        (:replace-subject . 6) (:disable-subject . 4) (:enable-subject . 5)
                        (:sign-in . 14) (:authenticate . 8) (:advance-clock . 9)
                        (:rotate-session . 1) (:revoke-session . 1) (:change-password . 1)
                        (:issue-setup-token . 7) (:redeem . 9) (:create-token . 16)
                        (:authenticate-token . 26) (:rotate-token . 10) (:revoke-token . 6)))
  "Every command the model has a transition for, each as often as its weight: a session has to
be issued and time to pass before most cases of :AUTHENTICATE exist.")

(defparameter *history-maintenance-commands*
  (append *history-token-commands*
          (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                              '((:sign-in . 6) (:create-token . 12) (:issue-setup-token . 5)
                                (:maintain . 20) (:let-days-pass . 9) (:boot . 12)
                                (:list-events . 3))))
  "Those and a maintenance run, a start and the reading of the audit events. Days pass and whatever there
is ends, so more is made than without them.")

(defparameter *history-deletion-commands*
  (alexandria:mappend (lambda (entry) (make-list (cdr entry) :initial-element (car entry)))
                      '((:create-admin . 6) (:provision-subject . 4) (:read-subject . 4)
                        (:replace-subject . 3) (:disable-subject . 1) (:enable-subject . 1)
                        (:sign-in . 14) (:authenticate . 4) (:advance-clock . 8)
                        (:change-password . 1) (:issue-setup-token . 4) (:redeem . 2)
                        (:create-token . 14) (:authenticate-token . 4) (:maintain . 2) (:boot . 1)
                        (:request-deletion . 9) (:request-own-deletion . 5) (:read-deletion . 2)
                        (:resume-deletion . 9) (:run-deletion . 34) (:recover-deletions . 2)
                        (:end-worker . 5)))
  "Deletions among everything else: a worker takes five looks at least for one of them.")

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

(defconstant +history-token-length+ 120
  "The most commands of a history with tokens: an account has to be signed in, have a token, be disabled
and be enabled before the last case exists.")

(defun history-steps (seed &optional (commands *history-commands*) (length 60))
  "The steps of 500 histories of up to LENGTH of COMMANDS, as HISTORY-TRAIL gives them."
  (let ((source (make-random-source seed))
        (generator (gen-history commands length)))
    (alexandria:mappend (lambda (number)
                          (declare (ignore number))
                          (history-trail (funcall generator source)))
                        (alexandria:iota 500))))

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
  "CHECK-PROPERTY over histories: without tokens, with them, with maintenance and starts too, and with
deletions."
  (and (apply #'check-property name (gen-history *history-commands* 60) predicate options)
       (apply #'check-property name (gen-history *history-token-commands* +history-token-length+)
              predicate options)
       (apply #'check-property name (gen-history *history-maintenance-commands* +history-token-length+)
              predicate options)
       (apply #'check-property name (gen-history *history-deletion-commands* +history-token-length+)
              predicate options)))

(define-test the-histories-reach-every-outcome-and-transition
  ;; a generator that stops producing a case would weaken every property unseen
  (let* ((steps (append (history-steps 1) (history-steps 1 *history-token-commands* +history-token-length+)))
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
           (:advance-clock :advanced)
           (:provision-subject :replayed) (:provision-subject :idempotency-key-reused)
           (:issue-setup-token :setup-token-issued) (:issue-setup-token :account-not-found)
           (:issue-setup-token :account-state-conflict)
           (:issue-setup-token :credential-secret-not-replayable)
           (:redeem :redeemed) (:redeem :authentication-failed) (:redeem :password-policy-rejected)
           (:create-token :token-created) (:create-token :authentication-failed)
           (:create-token :permission-not-held) (:create-token :expiry-not-in-future)
           (:create-token :api-token-limit-reached)
           (:create-token :credential-secret-not-replayable) (:create-token :idempotency-key-reused)
           (:rotate-token :token-rotated) (:rotate-token :authentication-failed)
           (:rotate-token :not-found) (:rotate-token :token-not-effective)
           (:rotate-token :credential-secret-not-replayable)
           (:revoke-token :revoked) (:revoke-token :unchanged) (:revoke-token :not-found)
           (:authenticate-token :token-authenticated) (:authenticate-token :authentication-failed))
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
                                      :ses-04 :ses-05 :ses-06 :ses-10 :aud-01 :adr-0003
                                      :pwd-04 :pst-01 :pst-02 :pst-03 :pst-04 :pst-06
                                      :tok-01 :tok-02 :tok-03 :tok-04 :tok-05 :tok-06 :tok-08)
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

;;; Tokens

(defun history-artifact (state part id)
  "The session or token ID of PART of the projection of STATE, or NIL."
  (find id (getf (projection state) part) :key (lambda (each) (getf each :id)) :test #'string=))

(defun history-account-state (state subject)
  (let ((account (find subject (state-accounts state) :key #'account-subject :test #'string=)))
    (and account (account-state account))))

(defun history-token-cases (step)
  "What is true of the token that STEP presents, rotates, revokes or redeems, beside the word of the
command: told from the rows and the times, whatever the model answered."
  (destructuring-bind ((name &key token setup-token subject evidence new-password &allow-other-keys)
                       before after outcome effects)
      step
    (declare (ignore after outcome effects))
    (let ((found (if (eq :redeem name)
                     (history-artifact before :setup-tokens setup-token)
                     (history-artifact before :api-tokens token)))
          (now (state-now before)))
      (mapcar
       (lambda (case) (list name case))
       (append (when (eq :blocked new-password) '(:blocked))
               (cond ((null found) '(:absent))
                     ((not (member evidence '(nil :right))) (list evidence))
                     ((and subject (string/= subject (getf found :subject))) '(:foreign))
                     ((getf found :consumed-at) '(:consumed))
                     ((getf found :revoked-at) '(:revoked))
                     (t (let* ((expires-at (getf found :expires-at))
                               (left (and expires-at (- expires-at now)))
                               (last-used-at (getf found :last-used-at))
                               (unused (and last-used-at (- now last-used-at))))
                          (remove nil
                                  (list (cond ((null left) :never-expires)
                                              ((zerop left) :expires-now)
                                              ((= 1 left) :almost-expired)
                                              ((minusp left) :expired)
                                              (t :good))
                                        (case unused
                                          ((nil) (when (eq :authenticate-token name) :never-used))
                                          (60000 :not-yet-touched)
                                          (60001 :just-touched)
                                          (t (when (minusp unused) :clock-set-back)))))))))))))

(defun history-ended-by-disabling (steps)
  "For each step of STEPS, one history, that presents a session or token which a disabling or the admission of
a deletion ended: the
word of the command and the state of its account now. Two values: the list, and the words of those that
passed."
  (let ((ended (make-hash-table :test 'equal))
        (uses '())
        (passed '()))
    (dolist (step steps (values uses passed))
      (destructuring-bind ((name &key subject session token setup-token &allow-other-keys)
                           before after outcome effects)
          step
        (declare (ignore outcome))
        (dolist (id (remove nil (case name
                                  ((:authenticate :rotate-session) (list session))
                                  (:create-token (list session))
                                  (:rotate-token (list session token))
                                  (:authenticate-token (list token))
                                  (:redeem (list setup-token)))))
          (let ((owner (gethash id ended)))
            (when owner
              (push (list name (history-account-state before owner)) uses)
              (when (member (history-outcome step)
                            '(:authenticated :rotated :token-created :token-rotated
                              :token-authenticated :redeemed))
                (push name passed)))))
        (when (or (eq :disabled (history-outcome step)) (assoc :kac-07 effects))
          (dolist (part '(:sessions :api-tokens :setup-tokens))
            (dolist (artifact (getf (projection after) part))
              (when (string= subject (getf artifact :subject))
                (setf (gethash (getf artifact :id) ended) subject)))))))))

(defun history-redemption-kind (step)
  "Whether the redemption STEP gave the first password or another."
  (when (eq :redeemed (history-outcome step))
    (if (member '(:pwd-01 :password) (fifth step) :test #'equal) :first :another)))

(define-test the-histories-try-each-case-of-the-commands-of-tokens-often-enough
  (let* ((steps (history-steps 1 *history-token-commands* +history-token-length+))
         (cases (history-tally
                 (alexandria:mappend #'history-token-cases
                                     (remove-if-not (lambda (step)
                                                      (member (caar step)
                                                              '(:redeem :rotate-token :revoke-token
                                                                :authenticate-token)))
                                                    steps))))
         (outcomes (history-tally (mapcar (lambda (step) (list (caar step) (history-outcome step)))
                                          steps)))
         ;; identifiers are never reused, so all histories may be read as one
         (ended (history-tally (history-ended-by-disabling steps))))
    (flet ((at-least (minimum tally cases)
             (dolist (case cases)
               (true (<= minimum (funcall tally case)) "~S came ~D times, not ~D" case
                     (funcall tally case) minimum))))
      (at-least 5 cases
                (append
                 (mapcar (lambda (case) (list :redeem case))
                         '(:absent :blocked :wrong-secret :unaccepted-key :consumed :revoked
                           :expired :expires-now :almost-expired :good))
                 (alexandria:map-product #'list '(:rotate-token :revoke-token)
                                         '(:absent :foreign :revoked :expired :good
                                           :never-expires))
                 (mapcar (lambda (case) (list :authenticate-token case))
                         '(:absent :wrong-secret :unaccepted-key :revoked :expired :expires-now
                           :almost-expired :good :never-expires :never-used :not-yet-touched
                           :just-touched))))
      (at-least 3 cases '((:authenticate-token :clock-set-back)))
      ;; WATCHED: with the expiry left out of SETUP-TOKEN-BOUNDARIES the first came too seldom
      (at-least 20 cases '((:redeem :expires-now) (:redeem :almost-expired)))
      ;; what was good before a disabling, tried while the account is disabled and once it is enabled
      (at-least 5 ended
                (alexandria:map-product #'list '(:authenticate :authenticate-token :redeem)
                                        '(:disabled :active)))
      (at-least 50 outcomes '((:issue-setup-token :setup-token-issued) (:redeem :redeemed)
                              (:create-token :token-created) (:rotate-token :token-rotated)
                              (:revoke-token :revoked) (:disable-subject :disabled)
                              (:enable-subject :enabled)
                              (:authenticate-token :token-authenticated)))
      (at-least 20 outcomes '((:create-token :api-token-limit-reached)
                              (:create-token :expiry-not-in-future)
                              (:issue-setup-token :account-state-conflict)
                              (:issue-setup-token :credential-secret-not-replayable)
                              (:create-token :credential-secret-not-replayable)))
      (at-least 5 outcomes '((:rotate-token :credential-secret-not-replayable)
                             (:create-token :permission-not-held) (:provision-subject :replayed)
                             (:provision-subject :idempotency-key-reused)
                             (:create-token :idempotency-key-reused)))
      (at-least 20 (history-tally (mapcar #'history-redemption-kind steps)) '(:first :another))
      ;; a permission in the grant that the account has lost
      (true (<= 5 (count-if #'history-cut-grant? steps)) "~D uses had less than their grant"
            (count-if #'history-cut-grant? steps))
      ;; a key whose record has expired makes another
      (true (<= 5 (history-expired-keys steps)) "~D keys were used again after their window"
            (history-expired-keys steps)))))

(defun history-cut-grant? (step)
  "True when STEP is a token that passed with less than its grant."
  (and (eq :token-authenticated (history-outcome step))
       (let ((outcome (rest (fourth step))))
         (not (equal (getf outcome :permissions)
                     (getf (history-artifact (second step) :api-tokens (getf outcome :token))
                           :permissions))))))

(defun history-record-names (state)
  "The records of STATE, each a list of its name and the time it was stored."
  (mapcar (lambda (record) (list (history-record-order record) (getf record :stored-at)))
          (getf (projection state) :records)))

(defun history-expired-keys (steps)
  "How many steps of STEPS replaced a record by a new one of its name."
  (count-if (lambda (step)
              (let ((before (history-record-names (second step))))
                (some (lambda (record)
                        (let ((older (assoc (first record) before :test #'string=)))
                          (and older (/= (second older) (second record)))))
                      (history-record-names (third step)))))
            steps))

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

(defun history-run? (step)
  "True when STEP is a maintenance run, which HISTORY-RUN-SOUND? judges."
  (eq :maintain (caar step)))

(defun history-finalization? (step)
  "True when STEP ended a deletion, which HISTORY-FINALIZATION-SOUND? judges."
  (and (assoc :kac-08 (fifth step)) t))

(defun history-appended (step)
  "The events that STEP appended."
  (multiple-value-bind (before after) (history-parts step :events)
    (if (history-run? step) '() (nthcdr (length before) after))))

(defun history-after-a-run (artifact now period-ms expired?)
  "A list of what a run at NOW leaves of ARTIFACT, a session or a token that has EXPIRED? or not: nothing
once it has been ineffective for more than PERIOD-MS, and else itself, revoked now when it had expired and
nobody had ended it. A setup token is not revoked: its table has no such step."
  (let* ((ended-at (history-ended-at artifact))
         (setup-token? (and (member :consumed-at artifact) t)))
    (cond ((and ended-at (> (- now ended-at) period-ms)) '())
          ((and expired? (not setup-token?) (null (getf artifact :revoked-at)))
           (list (append (alexandria:remove-from-plist artifact :revoked-at) (list :revoked-at now))))
          (t (list artifact)))))

(defun history-run-sound? (step)
  "What the run STEP left, told row by row from the rows and the times of before."
  (destructuring-bind ((name &key retention-days absolute-ms idle-ms) state-before state-after
                       outcome effects)
      step
    (declare (ignore name outcome effects))
    (let ((now (state-now state-before))
          (period-ms (* retention-days +history-day-ms+)))
      (flet ((left? (part function)
               (multiple-value-bind (before after) (history-parts step part)
                 (equal (alexandria:mappend function before) after)))
             (token (token)
               (history-after-a-run token now period-ms
                                    (and (getf token :expires-at)
                                         (>= now (getf token :expires-at))))))
        (and (= now (state-now state-after))
             (left? :accounts #'list)
             (left? :generations #'list)
             (left? :events (lambda (event)
                              (when (<= (- now (getf event :at)) period-ms) (list event))))
             (left? :sessions
                    (lambda (session)
                      (history-after-a-run
                       session now period-ms
                       (or (>= (- now (getf session :issued-at)) absolute-ms)
                           (>= (- now (getf session :last-used-at)) idle-ms)))))
             (left? :setup-tokens #'token)
             (left? :api-tokens #'token)
             (left? :records (lambda (record)
                               (when (< (- now (getf record :stored-at)) +history-day-ms+)
                                 (list record)))))))))

(defun history-generations-sound? (step)
  "Only a start that is not refused changes the accepted generations, and then to the keys it was given."
  (multiple-value-bind (before after) (history-parts step :generations)
    (if (eq :booted (history-outcome step))
        (destructuring-bind (&key session-keys token-keys &allow-other-keys) (rest (first step))
          (and (null (set-exclusive-or (append session-keys token-keys)
                                       (mapcar (lambda (row) (getf row :key)) after)
                                       :test #'string=))
               (every (lambda (row)
                        (let ((old (find (getf row :key) before :key (lambda (row) (getf row :key))
                                                                :test #'string=)))
                          (= (getf row :accepted-at)
                             (if old (getf old :accepted-at) (state-now (second step))))))
                      after)
               (eq (and (equal before after) t)
                   (not (member :generations (history-written step))))))
        (equal before after))))

(defun history-accounts-sound? (step)
  "One account at most changes, the one that the command names, and only when an effect says so."
  (destructuring-bind (name &key subject login-name setup-token &allow-other-keys) (first step)
    (multiple-value-bind (before after) (history-parts step :accounts)
      (if (intersection '(:account :permissions :password) (history-written step))
          (let ((changed (set-difference after before :test #'equal)))
            (and (= 1 (length changed))
                 (case name
                   (:sign-in (string= login-name (getf (first changed) :login-name)))
                   (:redeem (string= (getf (first changed) :subject)
                                     (getf (history-artifact (second step) :setup-tokens setup-token)
                                           :subject)))
                   (t (string= subject (getf (first changed) :subject))))))
          (equal before after)))))

(defun history-sessions-sound? (step)
  "SES-01 adds one session, and SES-03 one beside the change of the one it replaces. SES-02, SES-04
and SES-10 change the one presented, and SES-05 those of the subject. Nothing else touches any."
  (destructuring-bind ((name &key session new-session subject &allow-other-keys) state-before
                       state-after
                       outcome effects)
      step
    (declare (ignore name state-after outcome))
    (multiple-value-bind (before after) (history-parts step :sessions)
      (let ((changed (set-difference after before :test #'equal)))
        (cond ((not (member :session (history-written step))) (equal before after))
              ;; a redemption names a setup token, and no subject
              ((assoc :pst-02 effects)
               (let ((owner (getf (history-artifact state-before :setup-tokens
                                                    (getf (rest (first step)) :setup-token))
                                  :subject)))
                 (every (lambda (each) (string= owner (getf each :subject))) changed)))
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

(defun history-token-changes (step part)
  "Two values: the tokens of PART that STEP added, and those it changed, as they are after it."
  (multiple-value-bind (before after) (history-parts step part)
    (let ((changed (set-difference after before :test #'equal)))
      (flet ((old? (token)
               (find (getf token :id) before :key (lambda (each) (getf each :id)) :test #'string=)))
        (values (remove-if #'old? changed) (remove-if-not #'old? changed))))))

(defun history-tokens-sound? (step)
  "Nothing is ever removed, one token at most is added, by the command that names it, and only what the
effects say changes: by TOK-02 and TOK-04 the token named, by TOK-03 the one replaced, by PST-02 the one
redeemed, and by TOK-05 and PST-04 those of the subject."
  (destructuring-bind ((name &key subject token new-token setup-token &allow-other-keys)
                       state-before state-after outcome effects)
      step
    (declare (ignore name state-before state-after outcome))
    (flet ((sound? (part written added-id changed-id bulk)
             (multiple-value-bind (before after) (history-parts step part)
               (multiple-value-bind (added changed) (history-token-changes step part)
                 (flet ((ids (tokens) (mapcar (lambda (each) (getf each :id)) tokens)))
                   (and (= (length after) (+ (length before) (length added)))
                        (equal (ids added) (and added-id (list added-id)))
                        (if (member written (history-written step))
                            (or added changed)
                            (equal before after))
                        (if (assoc bulk effects)
                            (every (lambda (each) (string= subject (getf each :subject))) changed)
                            (equal (ids changed) (and changed-id (list changed-id))))))))))
      (and (sound? :setup-tokens :setup-token
                   (and (assoc :pst-01 effects) setup-token) (and (assoc :pst-02 effects) setup-token)
                   :pst-04)
           (sound? :api-tokens :api-token
                   (cond ((assoc :tok-01 effects) token) ((assoc :tok-03 effects) new-token))
                   (and (or (assoc :tok-03 effects) (assoc :tok-04 effects)
                            (equal '(:tok-02 :api-token) (assoc :tok-02 effects)))
                        token)
                   :tok-05)))))

(defun history-records-sound? (step)
  "A record is stored, now and under the key of the request, when an effect says so, and nothing else
changes any."
  (multiple-value-bind (before after) (history-parts step :records)
    (let ((new (set-difference after before :test #'equal)))
      (if (member :record (history-written step))
          (and (= 1 (length new))
               (= (state-now (second step)) (getf (first new) :stored-at))
               (equal (getf (rest (first step)) :key) (getf (first new) :key))
               (eq (caar step) (getf (first new) :operation))
               (null (set-difference (mapcar #'history-record-order before)
                                     (mapcar #'history-record-order after) :test #'string=)))
          (equal before after)))))

(defun history-events-sound? (step)
  "But for a run, the events of before stay as they were, and each AUD-01 appends one, at this moment."
  (multiple-value-bind (before after) (history-parts step :events)
    (let ((start (mismatch before after :test #'equal))
          (count (count :aud-01 (fifth step) :key #'first)))
      (and (= (length after) (+ (length before) count))
           (or (null start) (= start (length before)))
           (every (lambda (event) (= (state-now (second step)) (getf event :at)))
                  (nthcdr (length before) after))))))

(defun history-deletions-sound? (step)
  "The operations change when an effect says so, and no tombstone but by a finalization. A receipt is made by
a call only, one, and none is ever removed."
  (let ((name (caar step)))
    (flet ((kept? (part)
             (multiple-value-bind (before after) (history-parts step part)
               (null (set-difference before after :test #'equal))))
           (same? (part) (multiple-value-bind (before after) (history-parts step part)
                           (equal before after))))
      (and (or (member :deletion (history-written step)) (same? :deletions))
           (or (history-finalization? step) (same? :tombstones))
           (kept? :tombstones)
           (if (and (eq :run-deletion name) (eq :call (first (third (fourth step)))))
               (kept? :receipts)
               (same? :receipts))))))

(defun history-finalization-sound? (step)
  "KAC-08: of the subject of the deletion that STEP finalized nothing is left but its tombstone, its events and
the operation, and of anybody else everything is as it was."
  (let* ((state (second step))
         (operation (second (third (fourth step))))
         (subject (getf (find operation (history-deletions state)
                              :key (lambda (each) (getf each :id)) :test #'string=)
                        :subject)))
    (flet ((without-the-subject? (part &rest keys)
             (multiple-value-bind (before after) (history-parts step part)
               (equal after (remove-if (lambda (row)
                                         (some (lambda (key) (equal subject (getf row key))) keys))
                                       before)))))
      (and subject
           (eq :deletion-pending (history-account-state state subject))
           (without-the-subject? :accounts :subject)
           (without-the-subject? :sessions :subject)
           (without-the-subject? :setup-tokens :subject)
           (without-the-subject? :api-tokens :subject)
           (without-the-subject? :records :caller :about)
           (multiple-value-bind (before after) (history-parts step :tombstones)
             (equal (set-difference after before :test #'equal)
                    (list (list :subject subject :operation operation :deleted-at (state-now state)))))
           (history-events-sound? step)
           (history-generations-sound? step)
           (history-deletions-sound? step)))))

(define-test a-finalization-removes-the-account-and-nothing-of-another
  ;; KAC-08 with PWD-06, SES-09, TOK-09, PST-05 and IDM-02, told from the rows
  (true (history-property
         "what a finalization leaves"
         (lambda (history)
           (every #'history-finalization-sound?
                  (remove-if-not #'history-finalization? (history-trail history)))))))

(define-test a-step-changes-only-what-its-effects-name
  (dolist (part (list #'history-accounts-sound? #'history-sessions-sound?
                      #'history-tokens-sound? #'history-records-sound?
                      #'history-events-sound? #'history-generations-sound?
                      #'history-deletions-sound?))
    (true (history-property
           "a refusal and a read change nothing; what changes is what the effects name"
           (lambda (history)
             (every part (remove-if (lambda (step)
                                      (or (history-run? step) (history-finalization? step)))
                                    (history-trail history))))))))

(define-test a-run-leaves-what-each-row-says-it-must
  ;; AUD-02, SES-07, SES-10, TOK-07, TOK-10, PST-05, IDM-01. WATCHED: an event kept that is one
  ;; millisecond past its period; the floor of a session from its issue; a record kept at 24 hours
  (true (history-property
         "a run removes and revokes what the rows and the times say, and nothing else"
         (lambda (history)
           (every #'history-run-sound?
                  (remove-if-not #'history-run? (history-trail history)))))))

(define-test what-a-person-does-to-sessions-and-the-password-moves-no-revision
  ;; the state model's invariant 9
  (true (history-property
         "what is done to sessions and to a password changes a password at most"
         (lambda (history)
           (every (lambda (step)
                    (or (not (member (first (first step))
                                     '(:sign-in :authenticate :rotate-session :revoke-session
                                       :change-password :redeem :create-token :rotate-token
                                       :revoke-token :authenticate-token :issue-setup-token)))
                        (multiple-value-bind (before after) (history-parts step :accounts)
                          (flet ((bare (account)
                                   (alexandria:remove-from-plist account :password)))
                            (equal (mapcar #'bare before) (mapcar #'bare after))))))
                  (history-trail history))))))

(defun history-ended-stay? (step ended after)
  "True when each of ENDED, sessions or tokens from before STEP, is in AFTER as it was. A run or a
finalization may have removed it, but not changed it."
  (every (lambda (artifact)
           (let ((now (find (getf artifact :id) after :key (lambda (each) (getf each :id))
                                                      :test #'string=)))
             (if now
                 (equal artifact now)
                 (or (history-run? step) (history-finalization? step)))))
         ended))

(define-test a-revoked-session-never-changes-and-never-passes
  ;; the state model's invariants 3, 4 and 27
  (true (history-property
         "revocation is terminal"
         (lambda (history)
           (every (lambda (step)
                    (multiple-value-bind (before after) (history-parts step :sessions)
                      (let ((revoked (remove nil before
                                             :key (lambda (each) (getf each :revoked-at)))))
                        (and (history-ended-stay? step revoked after)
                             (not (and (eq :authenticated (history-outcome step))
                                       (find (getf (rest (first step)) :session) revoked
                                             :key (lambda (each) (getf each :id))
                                             :test #'string=)))))))
                  (history-trail history))))))

(defun history-event-due? (step)
  "True when a transition of STEP is one whose rule says \"append one audit event\"."
  (some (lambda (effect)
          (member (first effect) '(:kac-01 :kac-03 :kac-05 :kac-06 :pwd-01 :pwd-03 :pwd-04 :pwd-07
                                   :ses-01 :ses-03 :ses-04 :pst-01 :tok-01 :tok-03 :tok-04
                                   :key-02 :key-03 :replaced-key
                                   :kac-07 :kac-08 :del-06)))
        (fifth step)))

(defun history-actor (step)
  "Who acted in STEP: the principal that the command names, else the owner of what it presents."
  (destructuring-bind (name &key subject actor login-name &allow-other-keys) (first step)
    (ecase name
      ((:create-admin :redeem :boot :run-deletion) nil)
      ((:provision-subject :replace-subject :revoke-session :disable-subject :enable-subject
        :issue-setup-token :revoke-token :request-deletion :resume-deletion)
       actor)
      ((:rotate-session :change-password :create-token :rotate-token :request-own-deletion) subject)
      (:sign-in (account-subject (find login-name (state-accounts (second step))
                                       :key #'account-login-name :test #'string=))))))

(define-test each-command-that-changes-something-has-its-event-with-its-actor-and-request
  (true (history-property
         "an event for each transition that names one, by who acted, and none beside"
         (lambda (history)
           (every (lambda (step)
                    (let ((new (history-appended step)))
                      (if (history-event-due? step)
                          (and new
                               (every (lambda (event)
                                        (and (equal (history-actor step) (getf event :actor))
                                             (equal (getf (rest (first step)) :request)
                                                    (getf event :request))))
                                      new))
                          (null new))))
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
  ;; rotation names is ROTATION-EVENT-RESOURCE's to say, so this counts those. A run removes sessions
  ;; and events, so both are gathered along the way
  (true (history-property
         "sessions against events and accounts"
         (lambda (history)
           (let* ((trail (history-trail history))
                  (events (alexandria:mappend #'history-appended trail))
                  (last (projection (history-end history)))
                  (accounts (getf last :accounts))
                  (active (getf last :sessions))
                  (sessions (remove-duplicates
                             (alexandria:mappend (lambda (step)
                                                   (nth-value 1 (history-parts step :sessions)))
                                                 trail)
                             :key (lambda (session) (getf session :id)) :test #'string=)))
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
                           active))))))))

(define-test no-history-removes-the-last-counted-administrator
  ;; the state model's invariant 18
  (true (history-property
         "a counted administrator remains once there was one"
         (lambda (history)
           (every (lambda (step)
                    (or (null (counted-administrators (second step)))
                        (counted-administrators (third step))))
                  (history-trail history))))))

(define-test nobody-signs-in-to-an-account-that-is-being-deleted-or-is-deleted
  ;; "a deletion-pending account accepts no credential", and the state model's invariant 39: a subject that is
  ;; deleted is never one of an account again. Which subjects are being deleted is told from the commands
  (true (history-property
         "no credential from the admission on, and one operation for a subject"
         (lambda (history)
           (let ((admitted (make-hash-table :test 'equal)))
             (every (lambda (step)
                      (destructuring-bind (name &key subject login-name &allow-other-keys) (first step)
                        (prog1
                            (case (history-outcome step)
                              (:signed-in
                               (not (gethash (account-subject
                                              (find login-name (state-accounts (second step))
                                                    :key #'account-login-name :test #'string=))
                                             admitted)))
                              ((:authenticated :token-authenticated)
                               (not (gethash (getf (rest (fourth step)) :subject) admitted)))
                              (:created (not (gethash subject admitted)))
                              (:deletion-accepted
                               (or (eq :resume-deletion name) (not (gethash subject admitted))))
                              (t t))
                          (when (assoc :kac-07 (fifth step))
                            (setf (gethash subject admitted) t)))))
                    (history-trail history)))))))

(define-test nothing-from-before-a-disabling-ever-passes-again
  ;; FL-KOS-LIFE-01, and the state model's invariants 2 and 3. Which artifacts there were is taken from
  ;; the state after the disabling and not from their revocation
  (true (history-property
         "no session, API token or setup token works that a disabling or an admission ended, then or later"
         (lambda (history)
           (null (nth-value 1 (history-ended-by-disabling (history-trail history))))))))

(define-test a-disabled-account-has-nothing-active
  ;; KAC-05 with SES-05, TOK-05 and PST-04
  (true (history-property
         "what is active belongs to an active account"
         (lambda (history)
           (let ((state (history-end history)))
             (every (lambda (part)
                      (every (lambda (artifact)
                               (eq :active (history-account-state state (getf artifact :subject))))
                             (history-active (getf (projection state) part))))
                    '(:sessions :api-tokens :setup-tokens)))))))

(define-test a-token-that-has-ended-never-changes-and-never-passes
  ;; the state model's invariants 4 and 27; "Terminal states: consumed, revoked"
  (true (history-property
         "consumption and revocation are terminal"
         (lambda (history)
           (every (lambda (step)
                    (every (lambda (part argument)
                             (multiple-value-bind (before after) (history-parts step part)
                               (let ((ended (set-difference before (history-active before)
                                                            :test #'equal)))
                                 (and (history-ended-stay? step ended after)
                                      (not (and (member (history-outcome step)
                                                        '(:redeemed :token-authenticated
                                                          :token-rotated))
                                                (find (getf (rest (first step)) argument) ended
                                                      :key (lambda (each) (getf each :id))
                                                      :test #'equal)))))))
                           '(:setup-tokens :api-tokens) '(:setup-token :token)))
                  (history-trail history))))))

(define-test nothing-passes-at-its-expiry-or-later
  ;; TOK-02, PST-02: "unexpired"
  (true (history-property
         "a token works before its expiry only"
         (lambda (history)
           (every (lambda (step)
                    (destructuring-bind (&key token setup-token &allow-other-keys)
                        (rest (first step))
                      (let ((used (case (history-outcome step)
                                    (:redeemed
                                     (history-artifact (second step) :setup-tokens setup-token))
                                    ((:token-authenticated :token-rotated)
                                     (history-artifact (second step) :api-tokens token)))))
                        (or (null used) (null (getf used :expires-at))
                            (< (state-now (second step)) (getf used :expires-at))))))
                  (history-trail history))))))

(define-test one-setup-token-of-an-account-is-active-at-most
  ;; PST-01 with PST-04
  (true (history-property
         "a newer setup token revokes the older one"
         (lambda (history)
           (every (lambda (step)
                    (let ((active (mapcar (lambda (token) (getf token :subject))
                                          (history-active (history-setup-tokens (third step))))))
                      (= (length active) (length (remove-duplicates active :test #'string=)))))
                  (history-trail history))))))

(define-test the-permissions-of-a-token-are-within-its-grant-and-the-membership
  ;; the state model's invariant 8. The grant is the one the token was made with, by the trail
  (true (history-property
         "a token gives what it was granted and the account still holds, and all of it"
         (lambda (history)
           (let ((grants (make-hash-table :test 'equal)))
             (every (lambda (step)
                      (destructuring-bind (&key token new-token permissions &allow-other-keys)
                          (rest (first step))
                        (case (history-outcome step)
                          (:token-created (setf (gethash token grants) permissions) t)
                          (:token-rotated
                           (setf (gethash new-token grants) (gethash token grants)) t)
                          (:token-authenticated
                           (destructuring-bind (&key subject permissions &allow-other-keys)
                               (rest (fourth step))
                             (null (set-exclusive-or
                                    permissions
                                    (intersection (gethash token grants)
                                                  (account-permissions
                                                   (find subject (state-accounts (second step))
                                                         :key #'account-subject :test #'string=))
                                                  :test #'string=)
                                    :test #'string=))))
                          (t t))))
                    (history-trail history)))))))

(defun history-live-tokens (state subject)
  "How many API tokens of SUBJECT are neither revoked nor expired in STATE."
  (count-if (lambda (token)
              (and (string= subject (getf token :subject))
                   (or (null (getf token :expires-at))
                       (< (state-now state) (getf token :expires-at)))))
            (history-active (history-api-tokens state))))

(define-test no-account-has-more-live-tokens-than-the-maximum-by-a-creation-or-a-rotation
  ;; the state model's invariant 20: "as a result of TOK-01"; a clock set back may revive some
  (true (history-property
         "a creation stays within the maximum, and a rotation changes no count"
         (lambda (history)
           (every (lambda (step)
                    (let ((subject (getf (rest (first step)) :subject)))
                      (case (history-outcome step)
                        (:token-created (<= (history-live-tokens (third step) subject)
                                            +history-token-maximum+))
                        (:token-rotated (= (history-live-tokens (second step) subject)
                                           (history-live-tokens (third step) subject)))
                        (t t))))
                  (history-trail history))))))

(define-test a-rotated-token-is-its-predecessor-but-for-its-identity
  ;; TOK-03: "carries over the old token's label, fixed grant, and expires_at"
  (true (history-property
         "label, grant and expiry are carried over, and the last use is not"
         (lambda (history)
           (every (lambda (step)
                    (or (not (eq :token-rotated (history-outcome step)))
                        (destructuring-bind (&key token new-token &allow-other-keys)
                            (rest (first step))
                          (let ((old (history-artifact (second step) :api-tokens token))
                                (new (history-artifact (third step) :api-tokens new-token)))
                            (and (null (getf new :last-used-at))
                                 (= (state-now (second step)) (getf new :issued-at))
                                 (every (lambda (key) (equal (getf old key) (getf new key)))
                                        '(:subject :label :permissions :expires-at)))))))
                  (history-trail history))))))

(defun history-request-name (name subject actor token key operation)
  "What a KEY is scoped to in the command NAME: who asks, for what, and of what. NIL for a command that
takes no key."
  (case name
    (:provision-subject (list actor name key))
    (:issue-setup-token (list actor name subject key))
    (:create-token (list subject name key))
    (:rotate-token (list subject name token key))
    (:request-deletion (list actor name subject key))
    (:resume-deletion (list actor name operation key))))

(defun history-request-about (step)
  "The accounts that a record of STEP goes with (IDM-02): the caller's and the one that it is about."
  (destructuring-bind (name &key subject actor operation &allow-other-keys) (first step)
    (ecase name
      ((:provision-subject :issue-setup-token) (list actor subject))
      ((:create-token :rotate-token) (list subject))
      ;; a deleted account has a record about nobody
      (:request-deletion (list actor (and (history-account-state (second step) subject) subject)))
      (:resume-deletion (list actor
                              (getf (find operation (history-deletions (second step))
                                          :key (lambda (each) (getf each :id)) :test #'string=)
                                    :subject))))))

(defun history-forget-deleted! (step made-at about)
  "The keys of MADE-AT that the finalization STEP took with the account are free again."
  (when (history-finalization? step)
    (let ((gone (set-difference (getf (projection (third step)) :tombstones)
                                (getf (projection (second step)) :tombstones) :test #'equal)))
      (maphash (lambda (id subjects)
                 (when (member (getf (first gone) :subject) subjects :test #'equal)
                   (remhash id made-at)))
               about))))

(define-test one-key-makes-one-thing-inside-its-window
  ;; ADR 0003, and the state model's invariant 28. The name of a request is taken from the command. The
  ;; identifier of an operation that is a command's own argument names nothing: it is what would be made
  (true (history-property
         "no second success under a key within 24 hours, and none refused after"
         (lambda (history)
           (let ((made-at (make-hash-table :test 'equal))
                 (about (make-hash-table :test 'equal)))
             (every (lambda (step)
                      (history-forget-deleted! step made-at about)
                      (destructuring-bind (name &key key subject actor token operation
                                           &allow-other-keys)
                          (first step)
                        (let* ((id (history-request-name name subject actor token key operation))
                               (now (state-now (second step)))
                               (last (and key id (gethash id made-at)))
                               (inside? (and last (< (- now last) 86400000))))
                          (case (history-outcome step)
                            ((:created :setup-token-issued :token-created :token-rotated
                              :deletion-accepted :existing-operation)
                             (when (and key id)
                               (setf (gethash id made-at) now
                                     (gethash id about) (history-request-about step)))
                             (not inside?))
                            ((:replayed :credential-secret-not-replayable :idempotency-key-reused)
                             inside?)
                            (t t)))))
                    (history-trail history)))))))

(define-test a-changed-or-reset-password-leaves-every-api-token
  ;; the state model's invariant 7; PWD-04, "API tokens remain unchanged"
  (true (history-property
         "a password change and a redemption touch no API token, and end every session"
         (lambda (history)
           (every (lambda (step)
                    (or (not (member (history-outcome step) '(:password-changed :redeemed)))
                        (multiple-value-bind (before after) (history-parts step :api-tokens)
                          (let ((changed (find :password-changed
                                               (last (getf (projection (third step)) :events))
                                               :key (lambda (event) (getf event :kind)))))
                            (and (equal before after)
                                 (null (history-active-sessions (third step)
                                                                (getf changed :subject))))))))
                  (history-trail history))))))

(defparameter *history-tables*
  '("tombstones" "deletion_participants" "deletion_operations" "audit_events" "sessions"
    "password_setup_tokens" "api_token_permissions" "api_tokens"
    "idempotency_record_subjects" "idempotency_records" "account_permissions" "password_credentials"
    "accounts" "verifier_key_generations")
  "Every table of Koseki, in an order in which they can be emptied.")

(define-test the-schema-holds-every-state-and-the-verifier-agrees
  ;; The rows are the model's own, by STORE-STATE!, and no production write is in them
  (with-database (path)
    (true (history-property
           "the state of a history is stored, read back and sound"
           (lambda (history)
             (let* ((state (history-end history))
                    (receipts (getf (projection state) :receipts)))
               (with-connection (connection path)
                 (with-write-transaction (connection)
                   (dolist (table *history-tables*)
                     (execute! connection (format nil "DELETE FROM ~A" table)))
                   (store-state! connection state))
                 (and (equal (projection state) (state-in-database connection :receipts receipts))
                      (equal (if (no-active-admin? state) '("no-active-admin") '())
                             (mapcar #'finding-name (verify-invariants path)))))))
           :cases 60))))

;;; Maintenance and starts

(defparameter *history-run*
  (list :maintain :retention-days +history-retention-days+ :absolute-ms 2592000000 :idle-ms 604800000)
  "A run under the default lifetimes.")

(define-test a-second-run-in-the-same-moment-changes-nothing
  ;; "each run is idempotent"
  (true (history-property
         "a run repeated"
         (lambda (history)
           (multiple-value-bind (once first) (run-command (history-end history) *history-run*)
             (multiple-value-bind (twice second) (run-command once *history-run*)
               (and (eq :maintained (first first))
                    (every (lambda (value) (eql 0 value))
                           (remove-if #'keywordp (rest second)))
                    (equal (projection once) (projection twice)))))))))

(defun history-answer-kept? (state command)
  "True when COMMAND answers in STATE what it answers after a run in the same moment, under the lifetimes
that the command is judged by. A row that the run removed is not found, where it was unchanged or not
effective: the one difference that is due."
  (destructuring-bind (&key (absolute-ms 2592000000) (idle-ms 604800000) token session
                       &allow-other-keys)
      (rest command)
    (let* ((run (list :maintain :retention-days +history-retention-days+ :absolute-ms absolute-ms
                                :idle-ms idle-ms))
           (after (run-command state run))
           (without (nth-value 1 (run-command state command)))
           (with (nth-value 1 (run-command after command))))
      (or (equal without with)
          (and (eq :not-found with)
               (member without '(:unchanged :token-not-effective))
               (if token
                   (null (history-artifact after :api-tokens token))
                   (null (history-artifact after :sessions session))))))))

(define-test a-run-changes-no-answer-of-the-same-moment
  ;; "cleanup removes only rows that can no longer authenticate, and SES-10 and TOK-10 revoke only rows
  ;; that are already expired"; "no replay still needs the row". The dependents of a start too.
  ;; WATCHED: a run that revokes a session one millisecond early; that removes a record in its window
  (true (history-property
         "every command but the reading of the events answers as if no run had been"
         (lambda (history)
           (every (lambda (step)
                    (or (member (caar step) '(:maintain :list-events))
                        (history-answer-kept? (second step) (first step))))
                  (history-trail history))))))

(defun history-live? (artifact now absolute-ms idle-ms)
  "True when ARTIFACT, a session or a token, can still be used at NOW, by its row and the lifetimes."
  (and (null (getf artifact :revoked-at))
       (null (getf artifact :consumed-at))
       (let ((expires-at (getf artifact :expires-at)))
         (or (null expires-at) (< now expires-at)))
       (or (not (eq :missing (getf artifact :expires-at :missing)))
           (and (< (- now (getf artifact :issued-at)) absolute-ms)
                (< (- now (getf artifact :last-used-at)) idle-ms)))))

(defun history-lost-uses (step)
  "What depends on a generation that the start STEP does not accept, as the refusal lists it, told from
the rows."
  (destructuring-bind (&key session-keys token-keys absolute-ms idle-ms) (rest (first step))
    (let ((state (second step)))
      (flet ((lost (parts keys)
               (mapcar (lambda (part)
                         (mapcar (lambda (artifact) (getf artifact :generation))
                                 (remove-if (lambda (artifact)
                                              (or (not (history-live? artifact (state-now state)
                                                                      absolute-ms idle-ms))
                                                  (member (getf artifact :generation) keys
                                                          :key #'history-label :test #'string=)))
                                            (and part (getf (projection state) part)))))
                       parts)))
        (alexandria:mappend
         (lambda (purpose lost)
           (mapcar (lambda (label)
                     (list* purpose label (mapcar (lambda (each) (count label each :test #'string=))
                                                  lost)))
                   (sort (remove-duplicates (alexandria:mappend #'copy-list lost) :test #'string=)
                         #'string<)))
         '(:session :token)
         (list (lost '(:sessions nil nil) session-keys)
               (lost '(nil :api-tokens :setup-tokens) token-keys)))))))

(define-test a-start-is-refused-when-something-live-would-lose-its-key-and-only-then
  ;; KEY-04, and the state model's invariant 16. WATCHED: setup tokens left out of what depends; an
  ;; expired session counted
  (true (history-property
         "a start against what is live"
         (lambda (history)
           (every (lambda (step)
                    (or (not (eq :boot (caar step)))
                        (let ((lost (history-lost-uses step)))
                          (case (history-outcome step)
                            (:booted (null lost))
                            (:verifier-generation-in-use
                             (and lost (equal lost (rest (fourth step)))
                                  (equal (projection (second step)) (projection (third step)))))
                            (:verifier-keys-invalid
                             (equal (projection (second step)) (projection (third step))))))))
                  (history-trail history))))))

(defun history-key-uses (steps)
  "For each step of STEPS, one history, that presents a session or a token with its own secret while it is
live: whether its key is accepted, and whether it passed. The key is the one that was current when it was
made, by the commands."
  (let ((made-by (make-hash-table :test 'equal))
        (keys (list :session '("s2") :token '("t2")))
        (uses '()))
    (dolist (step steps (nreverse uses))
      (destructuring-bind ((name &key session token setup-token new-session new-token session-keys
                             token-keys evidence (absolute-ms 0) (idle-ms 0) &allow-other-keys)
                           before after outcome effects)
          step
        (declare (ignore after outcome effects))
        (flet ((made! (id purpose)
                 (setf (gethash id made-by) (first (getf keys purpose))))
               (used! (id part purpose passed)
                 (let ((artifact (history-artifact before part id)))
                   (when (and artifact (eq :right evidence)
                              (history-live? artifact (state-now before) absolute-ms idle-ms))
                     (push (list (and (member (gethash id made-by) (getf keys purpose)
                                              :test #'string=)
                                      t)
                                 (and (member (history-outcome step) passed) t))
                           uses)))))
          (case (history-outcome step)
            (:signed-in (made! session :session))
            (:rotated (made! new-session :session))
            (:setup-token-issued (made! setup-token :token))
            (:token-created (made! token :token))
            (:token-rotated (made! new-token :token))
            (:booted (setf keys (list :session session-keys :token token-keys))))
          (case name
            (:authenticate (used! session :sessions :session '(:authenticated :forbidden)))
            (:authenticate-token (used! token :api-tokens :token '(:token-authenticated)))
            (:redeem (used! setup-token :setup-tokens :token
                            '(:redeemed :password-policy-rejected)))))))))

(define-test what-is-live-passes-while-its-key-is-accepted-and-only-then
  ;; "at most current and previous verifier generations authenticate artifacts". A password that the
  ;; policy refuses is refused before the token is looked at, so that answer proves nothing.
  ;; WATCHED: a model that verifies under any key
  (true (history-property
         "a live credential against the accepted keys"
         (lambda (history)
           (every (lambda (use) (eq (first use) (second use)))
                  (history-key-uses
                   (remove :password-policy-rejected (history-trail history)
                           :key #'history-outcome)))))))

(define-test the-events-that-are-read-are-those-that-were-asked-for
  (true (history-property
         "a list of events against the events"
         (lambda (history)
           (every (lambda (step)
                    (or (not (eq :list-events (caar step)))
                        (destructuring-bind (&key subject kind from until limit) (rest (first step))
                          (declare (ignore limit))
                          (let ((read (rest (fourth step))))
                            (flet ((asked? (event)
                                     (destructuring-bind (&key ((:subject about)) ((:kind word)) at
                                                          &allow-other-keys)
                                         event
                                       (not (or (and subject (not (equal subject about)))
                                                (and kind (not (eq kind word)))
                                                (and from (> from at))
                                                (and until (> at until)))))))
                              (and (every #'asked? read)
                                   (= (length read)
                                      (count-if #'asked? (history-parts step :events)))))))))
                  (history-trail history))))))

(defun history-run-cases (step)
  "What the run STEP met, as a list of words, told from the rows and the times alone."
  (destructuring-bind ((name &key retention-days absolute-ms idle-ms) before after outcome effects)
      step
    (declare (ignore name after outcome effects))
    (let ((now (state-now before))
          (period-ms (* retention-days +history-day-ms+)))
      (labels ((age (what time)
                 (let ((left (- (+ time period-ms) now)))
                   (cond ((zerop left) (list what :at-its-period))
                         ((= -1 left) (list what :just-past-its-period)))))
               (expiry (what left)
                 (cond ((zerop left) (list what :expires-now))
                       ((= 1 left) (list what :almost-expired))
                       ((plusp left) (list what :live))
                       (t (list what :expired))))
               (artifact-case (what artifact)
                 (cond ((history-ended-at artifact)
                        (or (age what (history-ended-at artifact))
                            (when (and (getf artifact :expires-at)
                                       (null (getf artifact :revoked-at)))
                              (expiry what (- (getf artifact :expires-at) now)))))
                       ((getf artifact :last-used-at)
                        (when (eq what :session)
                          (expiry what (- (min (+ (getf artifact :issued-at) absolute-ms)
                                               (+ (getf artifact :last-used-at) idle-ms))
                                          now))))
                       (t (list what :never-expires)))))
        (destructuring-bind (&key sessions setup-tokens api-tokens records events &allow-other-keys)
            (projection before)
          (remove-duplicates
           (remove nil
                   (append (mapcar (lambda (event) (age :event (getf event :at))) events)
                           (mapcar (lambda (each) (artifact-case :session each)) sessions)
                           (mapcar (lambda (each) (artifact-case :setup-token each)) setup-tokens)
                           (mapcar (lambda (each) (artifact-case :api-token each)) api-tokens)
                           (mapcar (lambda (record)
                                     (expiry :record (- (+ (getf record :stored-at)
                                                           +history-day-ms+)
                                                        now)))
                                   records)))
           :test #'equal))))))

(defun history-start-cases (step)
  "What the start STEP met: its outcome, and with a refusal what depended, or the transitions."
  (case (history-outcome step)
    (:booted (append (if (rest (fourth step)) '(:warned))
                     (if (fifth step)
                         (remove :aud-01 (mapcar #'first (fifth step)))
                         '(:ordinary-restart))))
    (:verifier-generation-in-use
     (remove-duplicates
      (alexandria:mappend (lambda (use)
                            (destructuring-bind (purpose label sessions api-tokens setup-tokens) use
                              (declare (ignore purpose label))
                              (append (when (plusp sessions) '(:for-a-session))
                                      (when (plusp api-tokens) '(:for-an-api-token))
                                      (when (plusp setup-tokens) '(:for-a-setup-token)))))
                          (rest (fourth step)))))
    (t (list (history-outcome step)))))

(defun history-revived-tries (steps)
  "How many steps of STEPS, one history, present with its own secret a session that a run revoked and that
is within the lifetimes of the command."
  (let ((revoked (make-hash-table :test 'equal)))
    (count-if (lambda (step)
                (destructuring-bind ((name &key session evidence absolute-ms idle-ms
                                      &allow-other-keys)
                                     before after outcome effects)
                    step
                  (declare (ignore outcome effects))
                  (when (eq :maintain name)
                    (dolist (each (history-active (history-sessions before)))
                      (let ((now (history-artifact after :sessions (getf each :id))))
                        (when (and now (getf now :revoked-at))
                          (setf (gethash (getf each :id) revoked) each)))))
                  (let ((then (and (eq :authenticate name) (eq :right evidence)
                                   (gethash session revoked))))
                    (and then (history-live? then (state-now before) absolute-ms idle-ms)))))
              steps)))

(defparameter *history-deletion-cases*
  '(:del-02 :del-03 :del-04 :del-06 :del-07 :del-08 :del-09 :del-10 :died-after-a-purge :died-at-rest
    :free :charged-retry :charged-terminal :unavailable-twice :two-at-once :lease-almost-over
    :stalled-with-a-lease :a-finalization-failed :a-released-name-again :sign-in-while-pending :sign-in-when-deleted
    :a-record-goes :a-session-goes :a-token-goes :a-setup-token-goes)
  "What a history of deletions may meet, each in the words of HISTORY-DELETION-CASES.")

(defun history-deletion-cases (step)
  "What is true of the deletions at STEP, as a list of words."
  (destructuring-bind ((name &key login-name by &allow-other-keys) before after outcome effects) step
    (let* ((recoveries (and (member name '(:run-deletion :recover-deletions)) (second outcome)))
           (work (and (eq :run-deletion name) (third outcome)))
           (deletions (history-deletions before))
           (open (remove :completed deletions :key (lambda (each) (getf each :state))))
           (kinds (mapcar #'first effects)))
      (flet ((event-of? (kind subject)
               (some (lambda (event)
                       (and (eq kind (getf event :kind)) (equal subject (getf event :subject))))
                     (getf (projection before) :events))))
        (remove nil
                (append
                 (mapcar (lambda (kind) (find kind '(:del-02 :del-03 :del-04 :del-06 :del-07 :del-08
                                                     :del-09 :del-10)))
                         kinds)
                 (mapcar #'second recoveries)
                 (list
                  (and (eq :died (third work)) :died-after-a-purge)
                  (and (eq :end-worker name) (assoc :crash effects) :died-at-rest)
                  (and (eq :call (first work)) (eq :blocked (third work)) :unavailable-twice)
                  (and work (rest open) :two-at-once)
                  (and work (some (lambda (each)
                                    (eql (1+ (state-now before)) (getf each :expires-at)))
                                  deletions)
                       :lease-almost-over)
                  (and (eq :stall by) (find :leased open :key (lambda (each) (getf each :state)))
                       :stalled-with-a-lease)
                  (and (eq :finalize (first work)) (member (third work) '(:retry :blocked))
                       :a-finalization-failed)
                  (and (eq :created (history-outcome step))
                       (some (lambda (deletion) (eq :completed (getf deletion :state))) deletions)
                       :a-released-name-again)
                  (and (eq :sign-in name)
                       (eq :deletion-pending
                           (let ((account (find login-name (state-accounts before)
                                                :key #'account-login-name :test #'string=)))
                             (and account (account-state account))))
                       :sign-in-while-pending)
                  (and (eq :sign-in name) (eq :authentication-failed outcome)
                       (some (lambda (tombstone)
                               (event-of? :session-issued (getf tombstone :subject)))
                             (getf (projection before) :tombstones))
                       :sign-in-when-deleted)
                  (and (assoc :idm-02 effects) :a-record-goes)
                  (and (assoc :ses-09 effects) :a-session-goes)
                  (and (assoc :tok-09 effects) :a-token-goes)
                  (and (assoc :kac-08 effects) (assoc :pst-05 effects) after
                       :a-setup-token-goes))))))))

(define-test the-histories-try-each-case-of-a-deletion-often-enough
  (let* ((steps (history-steps 1 *history-deletion-commands* +history-token-length+))
         (cases (history-tally (alexandria:mappend #'history-deletion-cases steps)))
         (outcomes (history-tally (mapcar (lambda (step) (list (caar step) (history-outcome step)))
                                          steps))))
    (dolist (case *history-deletion-cases*)
      ;; a deletion that a process has died with again and again, and one that lasts longer than a token
      (true (<= (if (member case '(:charged-terminal :a-token-goes)) 3 10) (funcall cases case))
            "~S came ~D times" case (funcall cases case)))
    (dolist (case (append
                   (alexandria:map-product #'list '(:replace-subject :issue-setup-token)
                                           '(:account-state-conflict))
                   '((:request-deletion :deletion-accepted) (:request-deletion :existing-operation)
                     (:request-deletion :replayed) (:request-deletion :account-not-found)
                     (:request-deletion :last-admin)
                     (:request-own-deletion :deletion-accepted) (:request-own-deletion :last-admin)
                     (:request-own-deletion :authentication-failed)
                     (:request-own-deletion :current-password-rejected)
                     (:read-deletion :deletion) (:read-deletion :operation-not-found)
                     (:read-subject :deleted-account)
                     (:resume-deletion :deletion-accepted) (:resume-deletion :operation-not-blocked)
                     (:resume-deletion :operation-not-found))))
      (true (<= 10 (funcall outcomes case)) "~S came ~D times" case (funcall outcomes case)))
    (true (<= 3 (funcall outcomes '(:resume-deletion :replayed))))))

(define-test the-histories-try-each-case-of-maintenance-and-of-a-start-often-enough
  (let* ((steps (history-steps 1 *history-maintenance-commands* +history-token-length+))
         (runs (remove-if-not #'history-run? steps))
         (met (history-tally (alexandria:mappend #'history-run-cases runs)))
         (parts (history-tally (alexandria:mappend (lambda (step) (mapcar #'first (fifth step)))
                                                   runs)))
         (starts (history-tally (alexandria:mappend #'history-start-cases
                                                    (remove :boot steps :key #'caar
                                                                        :test-not #'eq))))
         (uses (history-tally (history-key-uses steps)))
         (events (remove :list-events steps :key #'caar :test-not #'eq)))
    (flet ((at-least (minimum tally cases)
             (dolist (case cases)
               (true (<= minimum (funcall tally case)) "~S came ~D times, not ~D" case
                     (funcall tally case) minimum))))
      ;; WATCHED: with the retention left out of the clock's targets some of these came too seldom
      (at-least 5 met
                (append (alexandria:map-product #'list '(:event :session :setup-token :api-token)
                                                '(:at-its-period :just-past-its-period))
                        (alexandria:map-product #'list '(:session :setup-token :api-token :record)
                                                '(:live :almost-expired :expires-now :expired))))
      (at-least 50 parts '(:aud-02 :ses-10 :tok-10 :pst-05 :ses-07 :tok-07 :idm-01))
      (at-least 10 starts '(:key-01 :key-02 :key-03 :replaced-key :warned :ordinary-restart
                            :verifier-keys-invalid :for-a-session :for-an-api-token
                            :for-a-setup-token))
      (at-least 20 uses '((t t) (nil nil)))
      (true (<= 10 (history-revived-tries steps)) "~D were tried" (history-revived-tries steps))
      (true (<= 50 (count-if #'rest events :key #'fourth))))))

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
      (mapcan (lambda (entry)
                (list (car entry)
                      (if (eq :sessions (car entry)) (mapcar #'kept (cdr entry)) (cdr entry))))
              (alexandria:plist-alist projection)))))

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

(defun history-tokens-kept (state)
  "The projection of STATE as a system shows it whose disabling leaves the API tokens active."
  (let* ((projection (projection state))
         (disablings (mapcar (lambda (event) (list (getf event :subject) (getf event :at)))
                             (remove :account-disabled (getf projection :events)
                                     :key (lambda (event) (getf event :kind)) :test-not #'eq))))
    (flet ((kept (token)
             (if (member (list (getf token :subject) (getf token :revoked-at)) disablings
                         :test #'equal)
                 (append (alexandria:remove-from-plist token :revoked-at) '(:revoked-at nil))
                 token)))
      (append (list :api-tokens (mapcar #'kept (getf projection :api-tokens)))
              (alexandria:remove-from-plist projection :api-tokens)))))

(defun history-tokens-first (state)
  "The projection of STATE in the order of HISTORY-TOKENS-KEPT."
  (let ((projection (projection state)))
    (append (list :api-tokens (getf projection :api-tokens))
            (alexandria:remove-from-plist projection :api-tokens))))

(define-test a-fault-of-the-tokens-is-shrunk-to-the-few-commands-that-show-it
  (flet ((agrees? (history)
           (nlet next ((state (initial-state +history-start-ms+)) (commands history))
             (cond ((not (equal (history-tokens-first state) (history-tokens-kept state))) nil)
                   ((endp commands) t)
                   (t (next (values (run-command state (first commands))) (rest commands)))))))
    (multiple-value-bind (passed? failure)
        (let ((*error-output* (make-broadcast-stream)))
          (check-property "a disabling that keeps the API tokens"
                          (gen-history *history-token-commands* +history-token-length+) #'agrees?
                          :seed 3))
      (false passed?)
      (let ((shrunk (konbini.lib.test-support:property-failure-shrunk failure)))
        ;; an account with a password, its sign-in and its token, a second administrator without whom
        ;; it could not be disabled, and the disabling
        (true (<= 5 (length shrunk) 9) "~S" shrunk)
        ;; each of them is needed
        (dotimes (index (length shrunk))
          (true (agrees? (append (subseq shrunk 0 index) (nthcdr (1+ index) shrunk)))
                "~S is not needed" (nth index shrunk)))
        (is eq :disable-subject (first (alexandria:lastcar shrunk)))
        (true (find :create-token shrunk :key #'first))))))

(define-test a-run-that-deletes-a-live-session-is-shrunk-to-the-commands-that-show-it
  ;; the planted fault: the runs of a system remove live sessions too
  (flet ((agrees? (history)
           (let ((state (initial-state +history-start-ms+))
                 (gone '()))
             (flet ((sessions () (getf (projection state) :sessions)))
               (every (lambda (command)
                        (setf state (values (run-command state command)))
                        (when (eq :maintain (first command))
                          (setf gone (append (mapcar (lambda (session) (getf session :id))
                                                     (history-active (sessions)))
                                             gone)))
                        ;; the sessions of the system
                        (equal (sessions)
                               (remove-if (lambda (session)
                                            (member (getf session :id) gone :test #'string=))
                                          (sessions))))
                      history)))))
    (multiple-value-bind (passed? failure)
        (let ((*error-output* (make-broadcast-stream)))
          (check-property "a run that deletes a live session"
                          (gen-history *history-maintenance-commands* +history-token-length+)
                          #'agrees? :seed 1))
      (false passed?)
      (let ((shrunk (konbini.lib.test-support:property-failure-shrunk failure)))
        ;; an account with a password, its session and the run
        (is equal '(:create-admin :sign-in :maintain) (mapcar #'first shrunk) "~S" shrunk)))))

(define-test a-finalization-that-leaves-a-session-is-shrunk-to-the-commands-that-show-it
  ;; the planted fault: the sessions of a system outlive their account (SES-09 left out)
  (flet ((agrees? (history)
           (let ((state (initial-state +history-start-ms+))
                 (left '()))
             (every (lambda (command)
                      (multiple-value-bind (next outcome effects) (run-command state command)
                        (declare (ignore outcome))
                        (when (assoc :kac-08 effects)
                          (setf left (append left (set-difference (history-sessions state)
                                                                  (history-sessions next)
                                                                  :test #'equal))))
                        (setf state next)
                        ;; what the system shows beside the model
                        (null left)))
                    history))))
    (multiple-value-bind (passed? failure)
        (let ((*error-output* (make-broadcast-stream)))
          (check-property "a finalization that leaves a session"
                          (gen-history *history-deletion-commands* +history-token-length+)
                          #'agrees? :seed 1))
      (false passed?)
      (let ((shrunk (konbini.lib.test-support:property-failure-shrunk failure)))
        ;; an account that signed in, another administrator, the request, a claim, a purge and the
        ;; finalization; a passing of time when a first try failed
        (true (<= 6 (length shrunk) 9) "~S" shrunk)
        (dotimes (index (length shrunk))
          (true (agrees? (append (subseq shrunk 0 index) (nthcdr (1+ index) shrunk)))
                "~S is not needed" (nth index shrunk)))
        (is eq :run-deletion (first (alexandria:lastcar shrunk)))
        (true (find :sign-in shrunk :key #'first))
        (true (intersection '(:request-deletion :request-own-deletion) (mapcar #'first shrunk)))))))

(define-test a-mismatch-says-what-is-needed-to-run-it-again
  (let ((report (handler-case (multiple-value-bind (apply! observe)
                                  (history-model-as-system :change (constantly :wrong))
                                (replay-history! *history-example* apply! observe)
                                "no mismatch")
                  (history-mismatch (condition) (princ-to-string condition)))))
    (dolist (part (list +model-version+ "step 1" ":CREATE-ADMIN" ":CREATED" ":WRONG"
                        (loaded-sqlite-version) (lisp-implementation-version)))
      (true (search part report) "~A is not in the report" part))))
