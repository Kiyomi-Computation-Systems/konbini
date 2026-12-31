(in-package #:konbini.service.koseki.tests)

;;;; The reference model against the sentences of the state model. An example names its
;;;; transition.

(defun model-after (&rest commands)
  "The state after COMMANDS, from the empty state at time 1000."
  (reduce (lambda (state command) (values (run-command state command)))
          commands :initial-value (initial-state 1000)))

(defun model-step (state &rest command)
  "The outcome and the effects of COMMAND in STATE, and the projection after it."
  (multiple-value-bind (next outcome effects) (run-command state command)
    (list outcome effects (projection next))))

(defun model-accounts (state) (getf (projection state) :accounts))
(defun model-sessions (state) (getf (projection state) :sessions))
(defun model-events (state) (getf (projection state) :events))

(defun model-event (kind at &key subject resource actor request)
  (list :kind kind :outcome :succeeded :subject subject :resource resource :actor actor
        :request request :at at))

(defun model-admin (subject login-name)
  (list :create-admin :subject subject :login-name login-name :phc "$argon2id$1"))

(defun model-user (subject login-name &rest permissions)
  (list :provision-subject :subject subject :login-name login-name :display-name "A name"
                           :permissions permissions))

(defun model-refused (state outcome &rest command)
  "Assert that COMMAND ends in OUTCOME in STATE, with no effect and the state unchanged."
  (multiple-value-bind (next actual effects) (run-command state command)
    (is eq outcome actual "~S" command)
    (is equal '() effects)
    (is eq state next)))

(define-test kac-01-with-pwd-01-creates-an-administrator-with-a-password
  (is equal '(:created
              ;; one event for the two transitions (ADR 0014, "First administrator", step 5), and
              ;; no actor, since no account acted
              ((:kac-01 :account :permissions) (:pwd-01 :password) (:aud-01 :event))
              (:accounts
               ((:subject "s-1" :login-name "hana" :display-name "hana" :permissions ("admin")
                 :state :active :revision 1 :created-at 1000 :updated-at 1000
                 :password ("$argon2id$1" 1)))
               :sessions ()
               :events
               ((:kind :account-provisioned :outcome :succeeded :subject "s-1" :resource nil
                 :actor nil :request nil :at 1000))))
      (apply #'model-step (initial-state 1000) (model-admin "s-1" "hana")))
  ;; MD-LIF-118: the login name unless a display name is given
  (is equal "Hana"
      (getf (first (model-accounts
                    (model-after (append (model-admin "s-1" "hana") '(:display-name "Hana")))))
            :display-name)))

(define-test kac-01-over-the-api-starts-without-a-password
  (is equal '(:created ((:kac-01 :account) (:aud-01 :event))
              (:accounts
               ((:subject "s-1" :login-name "hana" :display-name "A name" :permissions ()
                 :state :active :revision 1 :created-at 1000 :updated-at 1000 :password nil))
               :sessions ()
               :events
               ((:kind :account-provisioned :outcome :succeeded :subject "s-1" :resource nil
                 :actor "s-0" :request "r-1" :at 1000))))
      (apply #'model-step (initial-state 1000)
             (append (model-user "s-1" "hana") '(:actor "s-0" :request "r-1"))))
  (is equal '((:kac-01 :account :permissions) (:aud-01 :event))
      (second (apply #'model-step (initial-state 1000) (model-user "s-1" "hana" "admin")))))

(define-test a-held-login-name-is-refused-whatever-the-state-of-its-account
  (dolist (state (list (model-after (model-admin "s-1" "hana") (model-user "s-2" "taro"))
                       (model-after (model-admin "s-1" "yuki") (model-user "s-2" "hana")
                                    '(:disable-subject :subject "s-2" :expected-revision 1))))
    (apply #'model-refused state :login-name-conflict (model-user "s-3" "hana"))
    (apply #'model-refused state :login-name-conflict (model-admin "s-3" "hana"))))

(define-test kac-02-reads-and-changes-nothing
  (let ((state (model-after (model-admin "s-1" "hana"))))
    ;; the representation has nothing of the password
    (is equal (list '(:account :subject "s-1" :login-name "hana" :display-name "hana"
                      :permissions ("admin") :state :active :revision 1 :created-at 1000
                      :updated-at 1000)
                    '((:kac-02)) (projection state))
        (model-step state :read-subject :subject "s-1"))
    (model-refused state :account-not-found :read-subject :subject "s-2")))

(define-test kac-03-replaces-what-is-named-and-advances-the-revision-once
  (let ((state (model-after (model-admin "s-1" "hana") (model-user "s-2" "taro")
                            '(:advance-clock :by-ms 5))))
    (flet ((after (&rest changes)
             (destructuring-bind (outcome effects (&key accounts events &allow-other-keys))
                 (model-step state :replace-subject :subject "s-1" :expected-revision 1
                                                    :changes changes :actor "s-2" :request "r-1")
               (is eq :updated outcome)
               ;; "append one audit event": about the account, by the principal
               (is equal (append (model-events state)
                                 (list (model-event :account-changed 1005 :subject "s-1"
                                                                          :actor "s-2"
                                                                          :request "r-1")))
                   events)
               (is equal (second (model-accounts state)) (second accounts))
               (list effects (first accounts)))))
      (is equal '(((:kac-03 :account) (:aud-01 :event))
                  (:subject "s-1" :login-name "new" :display-name "New" :permissions ("admin")
                   :state :active :revision 2 :created-at 1000 :updated-at 1005
                   :password ("$argon2id$1" 1)))
          (after :login-name "new" :display-name "New"))
      (is equal '((:kac-03 :account :permissions) (:aud-01 :event))
          (first (after :permissions '("reader" "admin")))))
    ;; the old name is free again
    (is eq :created
        (first (apply #'model-step
                      (run-command state '(:replace-subject :subject "s-1" :expected-revision 1
                                           :changes (:login-name "new")))
                      (model-user "s-3" "hana"))))))

(define-test kac-04-an-identical-replacement-writes-nothing
  (let ((state (model-after (model-user "s-1" "hana" "admin" "reader")
                            '(:advance-clock :by-ms 5))))
    (dolist (changes '(() (:login-name "hana") (:display-name "A name")
                       ;; membership is a set
                       (:permissions ("reader" "admin"))))
      (is equal (list :unchanged '((:kac-04)) (projection state))
          (model-step state :replace-subject :subject "s-1" :expected-revision 1
                                             :changes changes)))
    (is equal (list :unchanged '((:kac-04)) (projection state))
        (model-step state :enable-subject :subject "s-1" :expected-revision 1))
    (let ((disabled (run-command state '(:disable-subject :subject "s-1"
                                         :expected-revision 1))))
      (is equal (list :unchanged '((:kac-04)) (projection disabled))
          (model-step disabled :disable-subject :subject "s-1" :expected-revision 2)))))

(define-test kac-05-and-kac-06-change-the-state-and-keep-the-password
  (let* ((state (model-after (model-admin "s-1" "hana") (model-admin "s-2" "taro")
                             '(:advance-clock :by-ms 5)))
         (disabled (run-command state '(:disable-subject :subject "s-2" :expected-revision 1))))
    (is equal '(:disabled ((:kac-05 :account)))
        (subseq (model-step state :disable-subject :subject "s-2" :expected-revision 1) 0 2))
    (is equal '(:subject "s-2" :login-name "taro" :display-name "taro" :permissions ("admin")
                :state :disabled :revision 2 :created-at 1000 :updated-at 1005
                :password ("$argon2id$1" 1))
        (second (model-accounts disabled)))
    (destructuring-bind (outcome effects (&key accounts &allow-other-keys))
        (model-step disabled :enable-subject :subject "s-2" :expected-revision 2)
      (is equal '(:enabled ((:kac-06 :account))) (list outcome effects))
      (is eq :active (getf (second accounts) :state))
      (is = 3 (getf (second accounts) :revision)))))

(define-test a-stale-revision-and-an-unknown-subject-are-refused-first
  ;; ADR 0003's order, and the matrix: lookup, revision, then the rest
  (let ((state (model-after (model-admin "s-1" "hana") (model-user "s-2" "taro"))))
    (dolist (name '(:replace-subject :disable-subject :enable-subject))
      (flet ((refused (outcome subject revision &rest changes)
               (apply #'model-refused state outcome name :subject subject
                      :expected-revision revision
                      (when (eq name :replace-subject) (list :changes changes)))))
        (refused :account-not-found "s-9" 1)
        ;; also when nothing would change, the name is held, or the last administrator goes
        (refused :revision-precondition-failed "s-1" 2)
        (refused :revision-precondition-failed "s-1" 0 :login-name "taro")
        (refused :revision-precondition-failed "s-1" 2 :permissions '())))))

(define-test the-last-counted-administrator-is-kept
  ;; "Last-administrator guard": s-2 holds admin and has no password, s-3 is disabled
  (let ((state (model-after (model-admin "s-1" "hana") (model-user "s-2" "taro" "admin")
                            (model-admin "s-3" "yuki")
                            '(:disable-subject :subject "s-3" :expected-revision 1))))
    (is equal '("s-1") (mapcar #'account-subject (counted-administrators state)))
    (model-refused state :last-admin :disable-subject :subject "s-1" :expected-revision 1)
    (model-refused state :last-admin :replace-subject :subject "s-1" :expected-revision 1
                                                      :changes '(:permissions ()))
    ;; the claim is checked before the guard (KAC-03)
    (model-refused state :login-name-conflict
                   :replace-subject :subject "s-1" :expected-revision 1
                                    :changes '(:login-name "taro" :permissions ()))
    ;; what removes no counted administrator is allowed
    (is eq :updated (first (model-step state :replace-subject
                                       :subject "s-1" :expected-revision 1
                                       :changes '(:display-name "Hana"))))
    (is eq :disabled (first (model-step state :disable-subject :subject "s-2"
                                                               :expected-revision 1)))
    (is eq :updated (first (model-step state :replace-subject :subject "s-3"
                                       :expected-revision 2 :changes '(:permissions ()))))
    ;; and with a second counted administrator the first may go
    (is eq :disabled
        (first (model-step (run-command state '(:enable-subject :subject "s-3"
                                                :expected-revision 2))
                           :disable-subject :subject "s-1" :expected-revision 1)))))

;;; Signing in

(defparameter *model-current-phc* "$argon2id$v=19$m=65536,t=3,p=4$c2FsdA$dGFn")
(defparameter *model-obsolete-phc* "$argon2id$v=19$m=65536,t=2,p=1$c2FsdA$dGFn")

(defun model-sign-in (login-name session &rest options)
  "A sign-in with the right password unless OPTIONS say otherwise."
  (append (list :sign-in :login-name login-name :session session) options
          '(:password :right :new-phc "a new hash" :request "r-1")))

(defun model-hana (&optional (phc *model-current-phc*))
  "The administrator hana with the hash PHC, made at time 1000; it is 1005 now."
  (model-after (list :create-admin :subject "s-1" :login-name "hana" :phc phc)
               '(:advance-clock :by-ms 5)))

(define-test pwd-02-with-ses-01-issues-a-session-and-one-event
  (let ((before (model-hana)))
    (destructuring-bind (outcome effects (&key accounts sessions events))
        (apply #'model-step before (model-sign-in "hana" "e-1"))
      (is eq :signed-in outcome)
      (is equal '((:pwd-02) (:ses-01 :session) (:aud-01 :event)) effects)
      ;; "preserve credential and account revisions"
      (is equal (model-accounts before) accounts)
      ;; "last-used time equal to the issue time", "current key generation"
      (is equal '((:id "e-1" :subject "s-1" :generation "s2" :issued-at 1005 :last-used-at 1005
                   :revoked-at nil))
          sessions)
      (is equal (list (model-event :account-provisioned 1000 :subject "s-1")
                      (model-event :session-issued 1005 :subject "s-1" :resource "e-1"
                                                        :actor "s-1" :request "r-1"))
          events))
    ;; "No replay": a second sign-in is a second session, and the first stays
    (is equal '("e-1" "e-2")
        (mapcar (lambda (session) (getf session :id))
                (model-sessions (reduce (lambda (state command)
                                          (values (run-command state command)))
                                        (list (model-sign-in "hana" "e-2")
                                              (model-sign-in "hana" "e-1"))
                                        :initial-value before))))))

(define-test pwd-03-replaces-an-obsolete-hash-once-and-moves-no-revision
  (let ((before (model-hana *model-obsolete-phc*)))
    (destructuring-bind (outcome effects (&key accounts sessions events))
        (apply #'model-step before (model-sign-in "hana" "e-1" :new-phc *model-current-phc*))
      (is eq :signed-in outcome)
      (is equal '((:pwd-03 :password) (:aud-01 :event) (:ses-01 :session) (:aud-01 :event))
          effects)
      (is equal '(:subject "s-1" :login-name "hana" :display-name "hana" :permissions ("admin")
                  :state :active :revision 1 :created-at 1000 :updated-at 1000)
          (alexandria:remove-from-plist (first accounts) :password))
      (is equal (list *model-current-phc* 2) (getf (first accounts) :password))
      (is = 1 (length sessions))
      (is equal (list (model-event :password-rehashed 1005 :subject "s-1" :actor "s-1"
                                                           :request "r-1")
                      (model-event :session-issued 1005 :subject "s-1" :resource "e-1"
                                                        :actor "s-1" :request "r-1"))
          (rest events)))
    ;; "an obsolete-profile login rehashes exactly once" (ADR 0004)
    (is equal '((:pwd-02) (:ses-01 :session) (:aud-01 :event))
        (second (apply #'model-step
                       (run-command before (model-sign-in "hana" "e-1"
                                                          :new-phc *model-current-phc*))
                       (model-sign-in "hana" "e-2"))))))

(define-test pwd-05-changes-nothing-and-does-not-say-which-guard-failed
  (let ((state (model-after (list :create-admin :subject "s-1" :login-name "hana"
                                                :phc *model-obsolete-phc*)
                            (list :create-admin :subject "s-2" :login-name "taro"
                                                :phc *model-current-phc*)
                            (model-user "s-3" "yuki")
                            '(:disable-subject :subject "s-2" :expected-revision 1))))
    (dolist (command (list (model-sign-in "nobody" "e-1")
                           (model-sign-in "yuki" "e-1")
                           (model-sign-in "taro" "e-1")
                           (model-sign-in "hana" "e-1" :password :wrong)
                           ;; guard 2: a password blocklisted since it was set
                           (model-sign-in "hana" "e-1" :password :right-and-blocked)))
      (multiple-value-bind (next outcome effects) (run-command state command)
        (is eq :authentication-failed outcome "~S" command)
        (is equal '((:pwd-05)) effects)
        (is eq state next)))))

;;; Presenting a session

(defun model-present (&rest options)
  "The session e-1 presented soundly, with lifetimes of 200 and 100 seconds unless OPTIONS say
otherwise."
  (append '(:authenticate) options
          '(:session "e-1" :evidence :right :csrf-passes? t :absolute-ms 200000
            :idle-ms 100000)))

(defun model-later (state by-ms) (values (run-command state (list :advance-clock :by-ms by-ms))))

(defun model-in ()
  "hana signed in at 1005 with the session e-1."
  (values (run-command (model-hana) (model-sign-in "hana" "e-1"))))

(defparameter *model-context* '(:authenticated :subject "s-1" :permissions ("admin")))

(define-test ses-02-touches-after-more-than-sixty-seconds-only
  (let ((state (model-later (model-in) 60000)))
    (is equal (list *model-context* '((:ses-02)) (projection state))
        (apply #'model-step state (model-present))))
  (let ((state (model-later (model-in) 60001)))
    (destructuring-bind (outcome effects (&key accounts sessions events))
        (apply #'model-step state (model-present))
      (is equal *model-context* outcome)
      (is equal '((:ses-02 :session)) effects)
      ;; "changes neither session identity nor account revision", and no event
      (is equal (model-accounts state) accounts)
      (is equal (model-events state) events)
      (is equal '((:id "e-1" :subject "s-1" :generation "s2" :issued-at 1005
                   :last-used-at 61006 :revoked-at nil))
          sessions)))
  ;; "The value never moves backwards": a clock set back
  (let ((state (model-later (model-in) -500)))
    (is equal (list *model-context* '((:ses-02)) (projection state))
        (apply #'model-step state (model-present)))))

(define-test ses-02-gives-the-permissions-of-this-moment
  (let ((state (model-after (model-admin "s-1" "hana") (model-admin "s-2" "taro")
                            (model-sign-in "hana" "e-1")
                            '(:replace-subject :subject "s-1" :expected-revision 1
                              :changes (:permissions ())))))
    (is equal '(:authenticated :subject "s-1" :permissions ())
        (first (apply #'model-step state (model-present))))))

(define-test ses-10-revokes-at-the-idle-and-at-the-absolute-lifetime-and-not-before
  (flet ((outcome-at (state now &rest options)
           (let ((state (model-later state (- now (state-now state)))))
             (destructuring-bind (outcome effects parts)
                 (apply #'model-step state (apply #'model-present options))
               (cond ((equal *model-context* outcome) :good)
                     (t (is eq :authentication-failed outcome)
                        (is equal '((:ses-06) (:ses-10 :session)) effects)
                        ;; revoked now, and nothing else changes; no event (SES-10)
                        (is equal (list :accounts (model-accounts state)
                                        :sessions (list (append (list :id "e-1" :subject "s-1"
                                                                      :generation "s2")
                                                                (subseq (first (model-sessions
                                                                                state))
                                                                        6 10)
                                                                (list :revoked-at now)))
                                        :events (model-events state))
                            parts)
                        :expired))))))
    ;; issued and last used at 1005: the idle lifetime of 100 s ends first
    (is eq :good (outcome-at (model-in) 101004))
    (is eq :expired (outcome-at (model-in) 101005))
    ;; used at 91005 and 181005, so the absolute lifetime of 200 s ends first
    (let ((used (reduce (lambda (state now)
                          (values (run-command (model-later state (- now (state-now state)))
                                               (model-present))))
                        '(91005 181005) :initial-value (model-in))))
      (is = 181005 (getf (first (model-sessions used)) :last-used-at))
      (is eq :good (outcome-at used 201004))
      (is eq :expired (outcome-at used 201005))
      ;; expiry is judged before the evidence of CSRF
      (is eq :expired (outcome-at used 201005 :csrf-passes? nil)))
    ;; the lifetimes are those of the running process: a longer one extends a session that
    ;; nobody has presented since
    (is eq :good (outcome-at (model-in) 101005 :idle-ms 100001))))

(define-test a-revoked-session-is-terminal
  ;; the state model's invariant 27: a longer lifetime does not revive it
  (let ((state (values (run-command (model-later (model-in) 100000) (model-present)))))
    (is equal (list :authentication-failed '((:ses-06)) (projection state))
        (apply #'model-step state (model-present :absolute-ms 900000 :idle-ms 900000)))))

(define-test ses-06-refuses-and-writes-nothing-unless-expiry-is-what-failed
  (dolist (state (list (model-in) (model-later (model-in) 500000)))
    (dolist (options '((:session "e-9") (:evidence :wrong-secret) (:evidence :unaccepted-key)))
      (is equal (list :authentication-failed '((:ses-06)) (projection state))
          (apply #'model-step state (apply #'model-present options))))))

(define-test a-csrf-failure-is-forbidden-and-is-no-use-of-the-session
  ;; SES-02, and decision 23: no touch on a refusal
  (let ((state (model-later (model-in) 60001)))
    (is equal (list :forbidden '() (projection state))
        (apply #'model-step state (model-present :csrf-passes? nil)))))

(define-test kac-05-revokes-the-sessions-and-kac-06-restores-none
  ;; SES-05: every active one of the subject, and none twice. Invariant 3
  (let* ((state (reduce (lambda (state command) (values (run-command state command)))
                        (list (model-sign-in "taro" "e-1")
                              '(:advance-clock :by-ms 100000)
                              (model-present)
                              (model-sign-in "taro" "e-2") (model-sign-in "taro" "e-3")
                              (model-sign-in "hana" "e-4")
                              '(:advance-clock :by-ms 1))
                        :initial-value (model-after (model-admin "s-1" "hana")
                                                    (model-admin "s-2" "taro"))))
         (disabled (run-command state '(:disable-subject :subject "s-2" :expected-revision 1))))
    (flet ((revocations (state)
             (mapcar (lambda (session) (list (getf session :id) (getf session :revoked-at)))
                     (model-sessions state))))
      (is equal '(("e-1" 101000) ("e-2" nil) ("e-3" nil) ("e-4" nil)) (revocations state))
      (is equal '(:disabled ((:kac-05 :account) (:ses-05 :session)))
          (subseq (model-step state :disable-subject :subject "s-2" :expected-revision 1) 0 2))
      (is equal '(("e-1" 101000) ("e-2" 101001) ("e-3" 101001) ("e-4" nil))
          (revocations disabled))
      (is equal (model-sessions disabled)
          (model-sessions (run-command disabled '(:enable-subject :subject "s-2"
                                                  :expected-revision 2)))))))

;;; What a signed-in owner does

(defun model-run (state &rest commands)
  (reduce (lambda (state command) (values (run-command state command)))
          commands :initial-value state))

(defun model-owner (name &rest options)
  "The command NAME of s-1 for its session e-1, with lifetimes of 200 and 100 seconds unless OPTIONS
say otherwise."
  (append (list name) options
          '(:session "e-1" :subject "s-1" :absolute-ms 200000 :idle-ms 100000 :request "r-2")))

(defun model-rotate (&rest options)
  (append (apply #'model-owner :rotate-session options) '(:new-session "e-2")))

(defun model-revoke (&rest options)
  (append (apply #'model-owner :revoke-session options) '(:actor "s-1")))

(defun model-change (&rest options)
  (append (apply #'model-owner :change-password options)
          '(:current :right :new-phc "a new hash")))

(define-test ses-03-replaces-the-session-and-copies-its-issue-time
  (let ((state (model-later (model-in) 50000)))
    (destructuring-bind (outcome effects (&key accounts sessions events))
        (apply #'model-step state (model-rotate))
      (is equal '(:rotated :permissions ("admin") :issued-at 1005) outcome)
      (is equal '((:ses-03 :session) (:aud-01 :event)) effects)
      (is equal (model-accounts state) accounts)
      (is equal '((:id "e-1" :subject "s-1" :generation "s2" :issued-at 1005 :last-used-at 1005
                   :revoked-at 51005)
                  (:id "e-2" :subject "s-1" :generation "s2" :issued-at 1005 :last-used-at 51005
                   :revoked-at nil))
          sessions)
      ;; the event names the new session (question 1 of the batch, open with the owner)
      (is equal (append (model-events state)
                        (list (model-event :session-rotated 51005 :subject "s-1" :resource "e-2"
                                                                  :actor "s-1" :request "r-2")))
          events))
    ;; "a retry carries the old, now revoked, session"
    (model-refused (model-run state (model-rotate)) :authentication-failed
                   :rotate-session :session "e-1" :subject "s-1" :new-session "e-3"
                                   :absolute-ms 200000 :idle-ms 100000)))

(define-test a-chain-of-rotations-ends-at-the-absolute-lifetime-of-its-sign-in
  ;; the state model's invariant 32: issued at 1005, absolute 200 s
  (let ((chain (model-run (model-later (model-in) 90000) (model-rotate)
                          '(:advance-clock :by-ms 90000)
                          (model-rotate :session "e-2" :new-session "e-3")
                          '(:advance-clock :by-ms 19999))))
    (is = 201004 (state-now chain))
    (is equal *model-context* (first (apply #'model-step chain (model-present :session "e-3"))))
    (is eq :rotated
        (first (first (apply #'model-step chain
                             (model-rotate :session "e-3" :new-session "e-4")))))
    (let ((ended (model-later chain 1)))
      (is eq :authentication-failed
          (first (apply #'model-step ended (model-present :session "e-3"))))
      (apply #'model-refused ended :authentication-failed
             (model-rotate :session "e-3" :new-session "e-4")))))

(define-test ses-03-is-refused-without-a-live-session-of-the-subject
  (dolist (refused (list (cons (model-in) '(:session "e-9"))
                         (cons (model-in) '(:subject "s-2"))
                         ;; idle at 101005; no write: SES-10 is the authentication's
                         (cons (model-later (model-in) 100000) '())
                         (cons (model-run (model-in) (model-revoke)) '())))
    (apply #'model-refused (first refused) :authentication-failed
           (apply #'model-rotate (rest refused)))))

(define-test ses-04-revokes-one-session-once
  (let ((state (model-later (model-run (model-in) (model-sign-in "hana" "e-2")) 5)))
    (destructuring-bind (outcome effects (&key accounts sessions events))
        (apply #'model-step state (model-revoke :actor "s-0"))
      (is eq :revoked outcome)
      (is equal '((:ses-04 :session) (:aud-01 :event)) effects)
      (is equal (model-accounts state) accounts)
      (is equal '(("e-1" 1010) ("e-2" nil))
          (mapcar (lambda (session) (list (getf session :id) (getf session :revoked-at)))
                  sessions))
      (is equal (append (model-events state)
                        (list (model-event :session-revoked 1010 :subject "s-1" :resource "e-1"
                                                                 :actor "s-0" :request "r-2")))
          events))
    ;; sign-out is this transition: the session does not pass afterwards, the other does
    (let ((signed-out (model-run state (model-revoke))))
      (is eq :authentication-failed (first (apply #'model-step signed-out (model-present))))
      (is equal *model-context*
          (first (apply #'model-step signed-out (model-present :session "e-2"))))
      ;; "already revoked ... returns unchanged with no write"
      (apply #'model-refused (model-later signed-out 5) :unchanged (model-revoke)))
    ;; "or expired": at the idle lifetime, not one millisecond before
    (is eq :revoked (first (apply #'model-step (model-later state 99994) (model-revoke))))
    (apply #'model-refused (model-later state 99995) :unchanged (model-revoke))
    ;; "an absent or foreign identifier returns not-found"
    (apply #'model-refused state :not-found (model-revoke :session "e-9"))
    (apply #'model-refused state :not-found (model-revoke :subject "s-2"))
    ;; a foreign one that has ended is told apart from an absent one no more
    (apply #'model-refused (model-run state (model-revoke)) :not-found
           (model-revoke :subject "s-2"))))

(define-test pwd-07-installs-the-hash-and-ends-every-session
  (let ((state (model-run (model-after (list :create-admin :subject "s-1" :login-name "hana"
                                                           :phc *model-current-phc*)
                                       (list :create-admin :subject "s-2" :login-name "taro"
                                                           :phc *model-current-phc*))
                          (model-sign-in "hana" "e-1") (model-sign-in "hana" "e-2")
                          (model-sign-in "taro" "e-3") (model-sign-in "hana" "e-4")
                          (model-revoke :session "e-4")
                          '(:advance-clock :by-ms 5))))
    (destructuring-bind (outcome effects (&key accounts sessions events))
        (apply #'model-step state (model-change))
      (is eq :password-changed outcome)
      (is equal '((:pwd-07 :password) (:ses-05 :session) (:aud-01 :event)) effects)
      (is equal '("a new hash" 2) (getf (first accounts) :password))
      ;; invariant 9: neither the revision nor the time of the change
      (is equal (alexandria:remove-from-plist (first (model-accounts state)) :password)
          (alexandria:remove-from-plist (first accounts) :password))
      (is equal (second (model-accounts state)) (second accounts))
      ;; the asking session too, no other account's, and none is issued
      (is equal '(("e-1" 1005) ("e-2" 1005) ("e-3" nil) ("e-4" 1000))
          (mapcar (lambda (session) (list (getf session :id) (getf session :revoked-at)))
                  sessions))
      (is equal (append (model-events state)
                        (list (model-event :password-changed 1005 :subject "s-1" :actor "s-1"
                                                                  :request "r-2")))
          events))
    ;; "a retry after success carries a revoked session and gets authentication-failed"
    (is equal '(:authentication-failed ((:pwd-05)))
        (subseq (apply #'model-step (model-run state (model-change)) (model-change)) 0 2))))

(define-test pwd-05-in-a-password-change-changes-nothing
  (let ((state (model-run (model-in) (model-user "s-2" "taro"))))
    (flet ((refused (state outcome &rest options)
             (is equal (list outcome '((:pwd-05)) (projection state))
                 (apply #'model-step state (apply #'model-change options)))))
      (refused state :current-password-rejected :current :wrong)
      (refused state :current-password-rejected :current :right-and-blocked)
      (refused state :authentication-failed :session "e-9")
      (refused (model-later state 100000) :authentication-failed)
      ;; the password is judged before the transaction that finds the session ended
      (refused (model-later state 100000) :current-password-rejected :current :wrong)
      ;; no account, and one without a password: nothing is there to verify
      (refused state :authentication-failed :subject "s-9" :current :wrong)
      (refused state :authentication-failed :subject "s-2" :current :wrong))))

(define-test two-administrators-who-demote-each-other-leave-one
  ;; "Race outcomes": the second finds its target is the last administrator
  (let ((state (model-run (model-after (model-admin "s-1" "hana") (model-admin "s-2" "taro"))
                          '(:replace-subject :subject "s-2" :expected-revision 1 :actor "s-1"
                            :changes (:permissions ())))))
    (is equal '("s-1") (mapcar #'account-subject (counted-administrators state)))
    (model-refused state :last-admin :replace-subject :subject "s-1" :expected-revision 1
                                                      :actor "s-2" :changes '(:permissions ()))))

(define-test no-active-administrator-is-a-condition-of-a-database-with-accounts
  (false (no-active-admin? (initial-state 0)))
  (true (no-active-admin? (model-after (model-user "s-1" "hana" "admin"))))
  (false (no-active-admin? (model-after (model-admin "s-1" "hana")))))

(define-test the-model-uses-nothing-of-konbini
  ;; the verification plan: "must be independently implemented"
  (let ((package (find-package '#:konbini.service.koseki.model.tests)))
    (is equal (list (find-package '#:common-lisp)) (package-use-list package))
    (do-symbols (symbol package)
      (let ((home (package-name (symbol-package symbol))))
        (when (and (search "KONBINI" home) (not (string= home (package-name package))))
          (true nil "~S comes from ~A" symbol home)))))
  ;; nor by a qualified name or a string
  (let ((text (alexandria:read-file-into-string
               (asdf:system-relative-pathname "konbini.service.koseki" "tests/model.lisp"))))
    (is = 1 (nlet next ((start 0) (count 0))
              (let ((found (search "konbini" text :start2 start :test #'char-equal)))
                (if found (next (1+ found) (1+ count)) count))))
    (is eql (length "(in-package #:") (search "konbini.service.koseki.model.tests)" text))))
