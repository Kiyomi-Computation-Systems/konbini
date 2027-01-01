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
               :sessions () :setup-tokens () :api-tokens () :records () :generations ()
               :deletions () :tombstones () :receipts ()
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
               :sessions () :setup-tokens () :api-tokens () :records () :generations ()
               :deletions () :tombstones () :receipts ()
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
    (is equal '(:disabled ((:kac-05 :account) (:aud-01 :event)))
        (subseq (model-step state :disable-subject :subject "s-2" :expected-revision 1) 0 2))
    (is equal '(:subject "s-2" :login-name "taro" :display-name "taro" :permissions ("admin")
                :state :disabled :revision 2 :created-at 1000 :updated-at 1005
                :password ("$argon2id$1" 1))
        (second (model-accounts disabled)))
    (destructuring-bind (outcome effects (&key accounts &allow-other-keys))
        (model-step disabled :enable-subject :subject "s-2" :expected-revision 2)
      (is equal '(:enabled ((:kac-06 :account) (:aud-01 :event))) (list outcome effects))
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
    (destructuring-bind (outcome effects (&key accounts sessions events &allow-other-keys))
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
    (destructuring-bind (outcome effects (&key accounts sessions events &allow-other-keys))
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
    (destructuring-bind (outcome effects (&key accounts sessions events &allow-other-keys))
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
                                        :setup-tokens '() :api-tokens '() :records '()
                                        :generations '() :deletions '() :tombstones '()
                                        :receipts '()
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
      (is equal '(:disabled ((:kac-05 :account) (:ses-05 :session) (:aud-01 :event)))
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
    (destructuring-bind (outcome effects (&key accounts sessions events &allow-other-keys))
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
    (destructuring-bind (outcome effects (&key accounts sessions events &allow-other-keys))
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
    (destructuring-bind (outcome effects (&key accounts sessions events &allow-other-keys))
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

;;; Setup tokens

(defun model-issue (setup-token &rest options)
  "The issue of SETUP-TOKEN for s-2 by s-1, good for 100 ms unless OPTIONS say otherwise."
  (append (list :issue-setup-token :setup-token setup-token) options
          '(:subject "s-2" :ttl-ms 100 :actor "s-1" :request "r-3")))

(defun model-redeem (setup-token &rest options)
  (append (list :redeem :setup-token setup-token) options
          '(:evidence :right :new-password :accepted :new-phc "a new hash" :request "r-4")))

(defun model-with-taro ()
  "MODEL-IN, and the account s-2, taro, without a password."
  (model-run (model-in) (model-user "s-2" "taro")))

(defun model-ends (state part)
  "The identifier, the consumption and the revocation of each thing of PART of STATE."
  (mapcar (lambda (thing)
            (list (getf thing :id) (getf thing :consumed-at) (getf thing :revoked-at)))
          (getf (projection state) part)))

(define-test pst-01-issues-one-active-setup-token-and-pst-04-ends-the-others
  (let* ((before (model-with-taro))
         (step (apply #'model-step before (model-issue "p-1")))
         (state (model-run before (model-issue "p-0" :subject "s-1") (model-issue "p-1")
                           '(:advance-clock :by-ms 200) (model-issue "p-2"))))
    (is equal '((:setup-token-issued :id "p-1" :subject "s-2" :generation "t2" :issued-at 1005
                 :expires-at 1105)
                ((:pst-01 :setup-token) (:aud-01 :event)))
        (subseq step 0 2))
    ;; "do not change the password, sessions, or API tokens"
    (is equal (append (alexandria:remove-from-plist (projection before) :setup-tokens :events)
                      (list :setup-tokens
                            '((:id "p-1" :subject "s-2" :generation "t2" :issued-at 1005
                               :expires-at 1105 :consumed-at nil :revoked-at nil))))
        (append (alexandria:remove-from-plist (third step) :setup-tokens :events)
                (list :setup-tokens (getf (third step) :setup-tokens))))
    (is equal (model-event :setup-token-issued 1005 :subject "s-2" :resource "p-1" :actor "s-1"
                                                    :request "r-3")
        (alexandria:lastcar (getf (third step) :events)))
    ;; the expired one too, and none of another account
    (is equal '(("p-0" nil nil) ("p-1" nil 1205) ("p-2" nil nil)) (model-ends state :setup-tokens))
    (is equal '((:pst-01 :setup-token) (:pst-04 :setup-token) (:aud-01 :event))
        (second (apply #'model-step state (model-issue "p-3"))))))

(define-test pst-01-asks-for-an-active-account
  (let ((state (model-run (model-with-taro)
                          '(:disable-subject :subject "s-2" :expected-revision 1))))
    (apply #'model-refused state :account-state-conflict (model-issue "p-1"))
    (apply #'model-refused state :account-not-found (model-issue "p-1" :subject "s-9"))))

(define-test pst-02-with-pwd-01-gives-a-first-password
  (let ((state (model-run (model-with-taro) (model-issue "p-1") '(:advance-clock :by-ms 99))))
    (destructuring-bind (outcome effects (&key accounts setup-tokens sessions events
                                           &allow-other-keys))
        (apply #'model-step state (model-redeem "p-1"))
      (is eq :redeemed outcome)
      (is equal '((:pst-02 :setup-token) (:pwd-01 :password) (:aud-01 :event)) effects)
      ;; the revision and the time of the account's change stay
      (is equal (append (alexandria:remove-from-plist (second (model-accounts state)) :password)
                        '(:password ("a new hash" 1)))
          (second accounts))
      (is equal '(1104 nil) (list (getf (first setup-tokens) :consumed-at)
                                  (getf (first setup-tokens) :revoked-at)))
      (is equal (model-sessions state) sessions)
      ;; ADR 0012: no account acted
      (is equal (model-event :password-changed 1104 :subject "s-2" :resource "p-1" :request "r-4")
          (alexandria:lastcar events)))))

(define-test pst-02-with-pwd-04-replaces-the-password-and-ends-the-sessions-only
  (let* ((state (model-run (model-in) (model-token "a-1") (model-issue "p-1" :subject "s-1")))
         (step (apply #'model-step state (model-redeem "p-1"))))
    (is equal '((:pst-02 :setup-token) (:pwd-04 :password) (:ses-05 :session) (:aud-01 :event))
        (second step))
    (is equal '("a new hash" 2) (getf (first (getf (third step) :accounts)) :password))
    (is equal '(1005) (mapcar (lambda (session) (getf session :revoked-at))
                              (getf (third step) :sessions)))
    ;; "API tokens remain unchanged"
    (is equal (getf (projection state) :api-tokens) (getf (third step) :api-tokens))))

(define-test pst-03-refuses-every-other-token-and-changes-nothing
  (let ((state (model-run (model-with-taro) (model-issue "p-1") (model-issue "p-2"))))
    (flet ((refused (state outcome &rest arguments)
             (is equal (list outcome '((:pst-03)) (projection state))
                 (apply #'model-step state (apply #'model-redeem arguments))
                 "~S" arguments)))
      (refused state :authentication-failed "p-9")
      ;; replaced by a newer one
      (refused state :authentication-failed "p-1")
      (refused state :authentication-failed "p-2" :evidence :wrong-secret)
      (refused state :authentication-failed "p-2" :evidence :unaccepted-key)
      (refused state :password-policy-rejected "p-2" :new-password :blocked)
      (refused state :password-policy-rejected "p-9" :new-password :blocked)
      ;; at the expiry, and a second time
      (refused (model-run state '(:advance-clock :by-ms 100)) :authentication-failed "p-2")
      (refused (model-run state (model-redeem "p-2")) :authentication-failed "p-2")
      (let ((disabled (model-run state '(:disable-subject :subject "s-2" :expected-revision 1))))
        (refused disabled :authentication-failed "p-2")
        ;; and KAC-06 brings none back
        (refused (model-run disabled '(:enable-subject :subject "s-2" :expected-revision 2))
                 :authentication-failed "p-2")))))

;;; API tokens

(defun model-token (token &rest options)
  "The creation of TOKEN by MODEL-OWNER, with the permission admin and the maximum 2 unless OPTIONS say
otherwise."
  (append (list :create-token :token token)
          (rest (apply #'model-owner :create-token options))
          '(:permissions ("admin") :maximum 2)))

(defun model-rotate-token (token new-token &rest options)
  (list* :rotate-token :token token :new-token new-token
         (rest (apply #'model-owner :rotate-token options))))

(defun model-use (token &rest options)
  (append (list :authenticate-token :token token) options '(:evidence :right)))

(define-test tok-01-creates-a-token-of-the-owner
  (let* ((before (model-in))
         (view '(:id "a-1" :subject "s-1" :label "laptop" :permissions ("admin") :generation "t2"
                 :issued-at 1005 :last-used-at nil :expires-at 1006 :revoked-at nil))
         (step (apply #'model-step before
                      ;; the grant is a set
                      (model-token "a-1" :label "laptop" :expires-at 1006
                                         :permissions '("admin" "admin")))))
    (is equal (list (cons :token-created view) '((:tok-01 :api-token) (:aud-01 :event)))
        (subseq step 0 2))
    (is equal (list view) (getf (third step) :api-tokens))
    (is equal (model-event :api-token-issued 1005 :subject "s-1" :resource "a-1" :actor "s-1"
                                                  :request "r-2")
        (alexandria:lastcar (getf (third step) :events)))
    (is equal (model-accounts before) (getf (third step) :accounts))))

(define-test tok-01-refuses-in-the-order-of-its-guards
  (let* ((state (model-run (model-with-taro) (model-token "a-1") (model-token "a-2" :expires-at 1010)))
         (demoted (model-run (model-in) '(:create-admin :subject "s-3" :login-name "ren" :phc "x")
                             '(:replace-subject :subject "s-1" :expected-revision 1
                               :changes (:permissions ())))))
    (flet ((refused (state outcome &rest options)
             (apply #'model-refused state outcome (apply #'model-token "a-3" options))))
      ;; each has the later faults too
      (refused state :authentication-failed :session "e-9" :permissions '("reader") :expires-at 1005)
      (refused state :authentication-failed :subject "s-2" :permissions '("reader"))
      (refused state :authentication-failed :idle-ms 0)
      (refused state :permission-not-held :permissions '("reader") :expires-at 1005)
      (refused demoted :permission-not-held)
      (refused state :expiry-not-in-future :expires-at 1005)
      (refused state :api-token-limit-reached)
      (refused state :api-token-limit-reached :expires-at 1006))
    ;; an expired and a revoked one do not count
    (dolist (command '((:advance-clock :by-ms 5)
                       (:revoke-token :token "a-1" :subject "s-1" :actor "s-1")))
      (is eq :token-created
          (first (first (apply #'model-step (model-run state command) (model-token "a-3"))))))))

(define-test tok-02-gives-the-grant-that-the-account-still-holds
  (let ((state (model-run (model-in) (model-token "a-1"))))
    (is equal '((:token-authenticated :token "a-1" :subject "s-1" :permissions ("admin"))
                ((:tok-02 :api-token)))
        (subseq (apply #'model-step state (model-use "a-1")) 0 2))
    (flet ((last-use (state) (getf (first (getf (projection state) :api-tokens)) :last-used-at)))
      (let ((used (model-run state (model-use "a-1"))))
        (is = 1005 (last-use used))
        ;; as of a session: a write after more than a minute only
        (dolist (case '((60000 1005 ((:tok-02))) (60001 61006 ((:tok-02 :api-token)))))
          (destructuring-bind (by-ms last-used-at effects) case
            (let ((later (model-run used (list :advance-clock :by-ms by-ms))))
              (is equal effects (second (apply #'model-step later (model-use "a-1"))))
              (is = last-used-at (last-use (model-run later (model-use "a-1")))))))))
    ;; a permission gained later is not in the grant, and one that is lost gives nothing
    (dolist (case '((("admin" "reader") ("admin")) (("reader") ())))
      (destructuring-bind (membership effective) case
        (is equal effective
            (getf (rest (first (apply #'model-step
                                      (model-run state '(:create-admin :subject "s-3" :phc "x"
                                                         :login-name "ren")
                                                 (list :replace-subject
                                                       :subject "s-1" :expected-revision 1
                                                       :changes (list :permissions membership)))
                                      (model-use "a-1"))))
                  :permissions))))))

(define-test tok-06-refuses-and-writes-nothing
  (let ((state (model-run (model-in) '(:create-admin :subject "s-3" :login-name "ren" :phc "x")
                          (model-token "a-1" :expires-at 1105))))
    (flet ((refused (state &rest arguments)
             (is equal (list :authentication-failed '((:tok-06)) (projection state))
                 (apply #'model-step state (apply #'model-use arguments))
                 "~S" arguments)))
      (refused state "a-9")
      (refused state "a-1" :evidence :wrong-secret)
      (refused state "a-1" :evidence :unaccepted-key)
      ;; "an expired token is not revoked here"
      (refused (model-run state '(:advance-clock :by-ms 100)) "a-1")
      (is eq :token-authenticated
          (first (first (apply #'model-step (model-run state '(:advance-clock :by-ms 99))
                               (model-use "a-1")))))
      (refused (model-run state '(:revoke-token :token "a-1" :subject "s-1" :actor "s-1")) "a-1")
      (let ((disabled (model-run state '(:disable-subject :subject "s-1" :expected-revision 1))))
        (refused disabled "a-1")
        (refused (model-run disabled '(:enable-subject :subject "s-1" :expected-revision 2))
                 "a-1")))))

(define-test tok-03-replaces-the-token-and-carries-its-grant-over
  (let* ((state (model-run (model-in) '(:create-admin :subject "s-3" :login-name "ren" :phc "x")
                           (model-token "a-1" :label "laptop" :expires-at 1105)
                           (model-token "a-2") (model-use "a-1")
                           ;; the account holds the grant no longer, and has its two tokens
                           '(:replace-subject :subject "s-1" :expected-revision 1
                             :changes (:permissions ()))
                           '(:advance-clock :by-ms 5)))
         (view '(:id "a-3" :subject "s-1" :label "laptop" :permissions ("admin") :generation "t2"
                 :issued-at 1010 :last-used-at nil :expires-at 1105 :revoked-at nil))
         (step (apply #'model-step state (model-rotate-token "a-1" "a-3"))))
    (is equal (list (cons :token-rotated view) '((:tok-03 :api-token) (:aud-01 :event)))
        (subseq step 0 2))
    (is equal '(("a-1" 1010) ("a-2" nil) ("a-3" nil))
        (mapcar (lambda (token) (list (getf token :id) (getf token :revoked-at)))
                (getf (third step) :api-tokens)))
    (is equal view (third (getf (third step) :api-tokens)))
    ;; the event names the new one
    (is equal (model-event :api-token-rotated 1010 :subject "s-1" :resource "a-3" :actor "s-1"
                                                   :request "r-2")
        (alexandria:lastcar (getf (third step) :events)))
    (flet ((refused (state outcome token &rest options)
             (apply #'model-refused state outcome
                    (apply #'model-rotate-token token "a-4" options))))
      (refused state :authentication-failed "a-1" :session "e-9")
      (refused state :not-found "a-9")
      (refused (model-run state (model-sign-in "ren" "e-3")) :not-found "a-1"
               :subject "s-3" :session "e-3")
      (refused (model-run state '(:advance-clock :by-ms 95)) :token-not-effective "a-1")
      (refused (model-run state (model-rotate-token "a-1" "a-3")) :token-not-effective "a-1"))))

(define-test tok-04-revokes-one-token-once
  (let* ((state (model-run (model-with-taro) (model-token "a-1") (model-token "a-2" :expires-at 1105)))
         (revoke '(:revoke-token :token "a-1" :subject "s-1" :actor "s-3" :request "r-5"))
         (revoked (model-run state revoke)))
    (is equal '(:revoked ((:tok-04 :api-token) (:aud-01 :event)))
        (subseq (apply #'model-step state revoke) 0 2))
    (is equal '(("a-1" nil 1005) ("a-2" nil nil)) (model-ends revoked :api-tokens))
    (is equal (model-event :api-token-revoked 1005 :subject "s-1" :resource "a-1" :actor "s-3"
                                                   :request "r-5")
        (alexandria:lastcar (model-events revoked)))
    (apply #'model-refused (model-run revoked '(:advance-clock :by-ms 1)) :unchanged revoke)
    (model-refused (model-run state '(:advance-clock :by-ms 100)) :unchanged
                   :revoke-token :token "a-2" :subject "s-1" :actor "s-1")
    (model-refused state :not-found :revoke-token :token "a-1" :subject "s-2" :actor "s-1")
    (model-refused state :not-found :revoke-token :token "a-9" :subject "s-1" :actor "s-1")))

(define-test kac-05-revokes-the-tokens-of-the-account-only
  (let* ((state (model-run (model-in) '(:create-admin :subject "s-3" :login-name "ren" :phc "x")
                           (model-token "a-1") (model-issue "p-1" :subject "s-1")
                           (model-issue "p-3" :subject "s-3")
                           '(:advance-clock :by-ms 200)))
         (disable '(:disable-subject :subject "s-1" :expected-revision 1))
         (disabled (model-run state disable)))
    (is equal '(:disabled ((:kac-05 :account) (:ses-05 :session) (:tok-05 :api-token)
                           (:pst-04 :setup-token) (:aud-01 :event)))
        (subseq (apply #'model-step state disable) 0 2))
    (is equal '(("a-1" nil 1205)) (model-ends disabled :api-tokens))
    ;; the expired one too
    (is equal '(("p-1" nil 1205) ("p-3" nil nil)) (model-ends disabled :setup-tokens))))

;;; Idempotency keys (ADR 0003)

(define-test a-keyed-success-is-stored-and-its-repetition-answers-for-it
  (let* ((state (model-with-taro))
         (key '(:key "k-1"))
         (token (append (model-token "a-1") key))
         (issue (append (model-issue "p-1") key))
         (user (append (model-user "s-4" "ren") key '(:actor "s-1")))
         (after (model-run state token issue user)))
    (is equal '((:tok-01 :api-token) (:aud-01 :event) (:adr-0003 :record))
        (second (apply #'model-step state token)))
    ;; the three share the key, and are three operations
    (is equal '((:caller "s-1" :operation :create-token :target nil :key "k-1" :stored-at 1005
                 :about nil)
                (:caller "s-1" :operation :issue-setup-token :target "s-2" :key "k-1"
                 :stored-at 1005 :about "s-2")
                (:caller "s-1" :operation :provision-subject :target nil :key "k-1"
                 :stored-at 1005 :about "s-4"))
        (getf (projection after) :records))
    (flet ((repeated (outcome effects state command)
             (is equal (list outcome effects (projection state))
                 (apply #'model-step state command))))
      ;; TOK-08 and PST-06: safe metadata; the created identifier of the second is used by nobody
      (repeated '(:credential-secret-not-replayable "a-1") '((:tok-08)) after
                (append (model-token "a-7") key))
      (repeated '(:credential-secret-not-replayable "p-1") '((:pst-06)) after
                (append (model-issue "p-7") key))
      (repeated '(:replayed "s-4") '((:adr-0003)) after
                (append (model-user "s-7" "ren") key '(:actor "s-1")))
      (repeated :idempotency-key-reused '() after
                (append (model-token "a-7" :label "other") key))
      ;; the last millisecond of the window
      (repeated '(:credential-secret-not-replayable "a-1") '((:tok-08))
                (model-run after '(:advance-clock :by-ms 86399999))
                (append (model-token "a-7") key)))
    ;; and the first after it: a new request, whose record takes the place of the old one
    (is equal '((:setup-token-issued "p-7") 3)
        (destructuring-bind (outcome effects projection)
            (apply #'model-step (model-run after '(:advance-clock :by-ms 86400000))
                   (append (model-issue "p-7") key))
          (declare (ignore effects))
          (list (list (first outcome) (getf (rest outcome) :id))
                (length (getf projection :records)))))))

(define-test a-keyed-refusal-stores-nothing
  (let ((state (model-with-taro)))
    (dolist (command (list (append (model-token "a-1" :session "e-9") '(:key "k-1"))
                           (append (model-issue "p-1" :subject "s-9") '(:key "k-1"))
                           (append (model-user "s-4" "taro") '(:key "k-1" :actor "s-1"))
                           (append (model-rotate-token "a-9" "a-1") '(:key "k-1"))))
      (is eq state (run-command state command)))))

;;; Maintenance, starts and the audit list. The histories try them at every boundary, against a second
;;; formulation; here is each rule once, by hand

(defun model-maintain (&rest options)
  "A run with a retention of 30 days and lifetimes of 200 and 100 seconds unless OPTIONS say otherwise."
  (append '(:maintain) options '(:retention-days 30 :absolute-ms 200000 :idle-ms 100000)))

(define-test a-run-revokes-what-has-expired-and-removes-it-a-period-later
  ;; SES-10, then SES-07: "a session is ineffective from its revocation time, not from the expiry of
  ;; its lifetimes"
  (let* ((period-ms (* 30 86400000))
         ;; expired for longer than the period, and nobody saw it
         (state (model-later (model-in) (+ 100000 period-ms 1)))
         (now (state-now state)))
    (destructuring-bind (outcome effects parts) (apply #'model-step state (model-maintain))
      ;; the events are gone, and no new one says so
      (is equal '(:maintained :audit-events 2 :expired-sessions 1 :expired-api-tokens 0
                  :setup-tokens 0 :sessions 0 :api-tokens 0 :idempotency-records 0)
          outcome)
      (is equal '((:aud-02 :event) (:ses-10 :session)) effects)
      (is equal '() (getf parts :events))
      (is equal (list now) (mapcar (lambda (session) (getf session :revoked-at))
                                   (getf parts :sessions)))
      (is equal (model-accounts state) (getf parts :accounts)))
    (let ((after (model-later (model-run state (model-maintain)) period-ms)))
      (is eq :maintained (first (first (apply #'model-step after (model-maintain)))))
      (is = 1 (length (model-sessions (model-run after (model-maintain)))))
      (is = 0 (length (model-sessions (model-run (model-later after 1) (model-maintain))))))))

(define-test a-run-removes-a-record-at-twenty-four-hours-with-whom-it-is-about
  ;; IDM-01
  (let ((state (model-run (model-in)
                          (append (model-user "s-2" "taro") '(:key "k-1" :actor "s-1")))))
    (flet ((records (by-ms)
             (getf (projection (model-run (model-later state by-ms) (model-maintain))) :records)))
      (is = 1 (length (records 86399999)))
      (is equal '() (records 86400000)))))

(defun model-boot (session-keys token-keys &rest options)
  "A start with those keys and lifetimes of 200 and 100 seconds unless OPTIONS say otherwise."
  (append (list :boot :session-keys session-keys :token-keys token-keys) options
          '(:absolute-ms 200000 :idle-ms 100000)))

(define-test a-start-stores-what-it-accepts-and-says-what-changed
  (let* ((first (model-run (model-in) (model-boot '("s2") '("t2"))))
         (later (model-later first 5)))
    (flet ((rows (state)
             (mapcar (lambda (row)
                       (list (getf row :purpose) (getf row :key) (getf row :accepted-at)))
                     (getf (projection state) :generations)))
           (new-events (state) (nthcdr 2 (model-events state))))
      ;; KEY-01
      (is equal '((:session "s2" 1005) (:token "t2" 1005)) (rows first))
      (is equal '() (new-events first))
      ;; "is valid and changes nothing"
      (is equal (list '(:booted) '() (projection later))
          (apply #'model-step later (model-boot '("s2") '("t2"))))
      ;; KEY-02 for one purpose, one event about nobody
      (destructuring-bind (outcome effects parts)
          (apply #'model-step later (model-boot '("s3" "s2") '("t2")))
        (declare (ignore parts))
        (is equal '(:booted) outcome)
        (is equal '((:key-02 :generations) (:aud-01 :event)) effects))
      (let ((rotated (model-run later (model-boot '("s3" "s2") '("t2")))))
        (is equal '((:session "s2" 1005) (:session "s3" 1010) (:token "t2" 1005)) (rows rotated))
        (is equal (list (model-event :verifier-key-changed 1010)) (new-events rotated))
        ;; "retired prematurely", and the last moment of it
        (is equal (list '(:verifier-generation-in-use (:session "s2" 1 0 0)) '((:key-04))
                        (projection rotated))
            (apply #'model-step rotated (model-boot '("s3") '("t2"))))
        (is equal '((:booted) ((:key-03 :generations) (:aud-01 :event)))
            (subseq (apply #'model-step (model-later rotated 99995) (model-boot '("s3") '("t2")))
                    0 2)))
      ;; the owner's answer 8A, and "ambiguous"
      (is equal '((:booted (:token "t2")) ((:replaced-key :generations) (:aud-01 :event)))
          (subseq (apply #'model-step later (model-boot '("s2") '("t2~b"))) 0 2))
      (is equal (list :verifier-keys-invalid '((:key-04)) (projection later))
          (apply #'model-step later (model-boot '("s2") '("t2" "t2~b")))))))

(define-test the-events-are-listed-by-every-filter-with-both-ends
  (let* ((state (model-run (model-with-taro) '(:advance-clock :by-ms 5)
                           (model-issue "p-1")))
         (events (model-events state)))
    (flet ((listed (&rest filters)
             (destructuring-bind (outcome effects parts)
                 (apply #'model-step state :list-events (append filters '(:limit 2)))
               (is equal '() effects)
               (is equal (projection state) parts)
               (is eq :events (first outcome))
               (mapcar (lambda (event) (position event events :test #'eq)) (rest outcome)))))
      (is equal '(0 1 2 3) (listed))
      (is equal '(2 3) (listed :subject "s-2"))
      (is equal '(1) (listed :kind :session-issued))
      (is equal '(1 2 3) (listed :from 1005))
      (is equal '(0 1 2) (listed :until 1005))
      (is equal '(2) (listed :subject "s-2" :from 1005 :until 1005))
      (is equal '() (listed :subject "s-9")))))

(define-test no-active-administrator-is-a-condition-of-a-database-with-accounts
  (false (no-active-admin? (initial-state 0)))
  (true (no-active-admin? (model-after (model-user "s-1" "hana" "admin"))))
  (false (no-active-admin? (model-after (model-admin "s-1" "hana")))))

;;; Deletion

(defun model-delete (&rest options)
  "The request of s-1 to delete s-2, by the operation d-1, unless OPTIONS say otherwise."
  (append (list :request-deletion) options
          '(:subject "s-2" :operation "d-1" :actor "s-1" :key nil :request "r-5")))

(defun model-look (&rest options)
  (append (list :run-deletion) options '(:answer :purged :commits? t :dies? nil)))

(defun model-pair (&rest commands)
  "hana, who is signed in, and taro, who is too with a token, and COMMANDS after that."
  (apply #'model-run (model-in) '(:create-admin :subject "s-2" :login-name "taro" :phc "x")
         (model-sign-in "taro" "e-2") commands))

(defun model-deletion (state)
  "The one deletion of STATE as (STATE PROCESS-RECOVERIES FINALIZATION-FAILURES)."
  (let ((deletion (first (getf (projection state) :deletions))))
    (mapcar (lambda (key) (getf deletion key))
            '(:state :process-recoveries :finalization-failures))))

(define-test kac-07-ends-what-gives-access-and-keeps-the-name
  (let ((state (model-pair)))
    (destructuring-bind (outcome effects (&key accounts sessions deletions events &allow-other-keys))
        (apply #'model-step state (model-delete))
      (is equal '(:deletion-accepted "d-1") outcome)
      (is equal '((:kac-07 :account :permissions) (:del-01 :deletion) (:ses-05 :session)
                  (:aud-01 :event))
          effects)
      (is equal '("taro" :deletion-pending () 2)
          (mapcar (lambda (key) (getf (second accounts) key))
                  '(:login-name :state :permissions :revision)))
      (is equal '(nil 1005) (mapcar (lambda (each) (getf each :revoked-at)) sessions))
      (is = 1 (length deletions))
      (is equal (model-event :deletion-requested 1005 :subject "s-2" :resource "d-1" :actor "s-1"
                                                      :request "r-5")
          (alexandria:lastcar events)))
    (let ((pending (model-run state (model-delete))))
      (apply #'model-refused pending :account-state-conflict
             '(:disable-subject :subject "s-2" :expected-revision 2))
      (is eq :login-name-conflict (first (apply #'model-step pending (model-user "s-3" "taro"))))
      (is eq :authentication-failed
          (first (apply #'model-step pending (model-sign-in "taro" "e-3"))))
      ;; KAC-10
      (is equal '(:existing-operation "d-1")
          (first (apply #'model-step pending (model-delete :operation "d-2")))))))

(define-test kac-07-leaves-the-last-administrator
  (let ((state (model-run (model-in) (model-user "s-2" "taro"))))
    (is eq :last-admin (first (apply #'model-step state (model-delete :subject "s-1"))))
    (is eq :account-not-found (first (apply #'model-step state (model-delete :subject "s-9"))))))

(define-test a-deletion-goes-from-its-claim-to-the-tombstone
  (let ((finalized (model-pair (model-delete) (model-look) (model-look) (model-look))))
    (destructuring-bind (&key accounts sessions tombstones receipts events &allow-other-keys)
        (projection finalized)
      (is equal '("s-1") (mapcar (lambda (each) (getf each :subject)) accounts))
      (is equal '("s-1") (mapcar (lambda (each) (getf each :subject)) sessions))
      (is equal '((:subject "s-2" :operation "d-1" :deleted-at 1005)) tombstones)
      (is = 1 (length receipts))
      (is equal (model-event :deletion-finalized 1005 :subject "s-2" :resource "d-1")
          (alexandria:lastcar events)))
    (is equal '(:completed 0 0) (model-deletion finalized))
    ;; the name is free, the subject is not one again
    (is eq :created (first (apply #'model-step finalized (model-user "s-3" "taro"))))
    (is equal '(:deleted-account :subject "s-2" :deleted-at 1005)
        (first (model-step finalized :read-subject :subject "s-2")))))

(define-test a-process-that-dies-with-a-deletion-is-recovered-when-its-lease-ends
  ;; DEL-07: free for a process that ended, and nothing before the expiry
  (let* ((died (model-pair (model-delete) (model-look) (model-look :dies? t)))
         (expires-at (getf (first (getf (projection died) :deletions)) :expires-at)))
    (is equal '(:leased 0 0) (model-deletion died))
    (is equal '(:worked () nil)
        (first (apply #'model-step (model-later died (- expires-at 1006)) (model-look))))
    (let ((after (model-later died (- expires-at 1005))))
      (is equal '(:retry 1 0) (model-deletion (model-run after '(:recover-deletions))))
      ;; the purge is repeated and its receipt is not
      (let ((end (model-run after (model-look) (model-look) (model-look))))
        (is eq :completed (first (model-deletion end)))
        (is = 1 (length (getf (projection end) :receipts)))))))

(define-test a-drained-deletion-is-released-and-nothing-is-counted
  (is equal '(:retry 0 0)
      (model-deletion (model-pair (model-delete) (model-look) '(:end-worker :by :drain)))))

(define-test a-deletion-that-cannot-be-finalized-is-blocked-and-resumed
  ;; two tries are all there are here
  (let* ((fails (model-look :commits? nil))
         (once (model-pair (model-delete) (model-look) (model-look) fails))
         (blocked (model-run once '(:advance-clock :by-ms 3600000) (model-look) fails)))
    (is equal '(:retry 0 1) (model-deletion once))
    (is equal '(:blocked 0 2) (model-deletion blocked))
    (is = 2 (length (model-accounts blocked)))
    (destructuring-bind (outcome effects (&key events &allow-other-keys))
        (model-step blocked :resume-deletion :operation "d-1" :actor "s-1" :key nil :request "r-6")
      (is equal '(:deletion-accepted "d-1") outcome)
      (is equal '((:del-06 :deletion) (:aud-01 :event)) effects)
      (is eq :deletion-resumed (getf (alexandria:lastcar events) :kind)))
    (is eq :operation-not-blocked
        (first (model-step once :resume-deletion :operation "d-1" :actor "s-1" :key nil
                                                 :request "r-6")))))

(define-test the-model-uses-nothing-of-konbini
  ;; the verification plan: "must be independently implemented". The model is two packages, and the first
  ;; names the second
  (flet ((home (symbol) (package-name (symbol-package symbol)))
         (text (file)
           (alexandria:read-file-into-string
            (asdf:system-relative-pathname "konbini.service.koseki" file)))
         (named (word text)
           (nlet next ((start 0) (count 0))
             (let ((found (search word text :start2 start :test #'char-equal)))
               (if found (next (1+ found) (1+ count)) count)))))
    (dolist (name '(#:konbini.service.koseki.model.tests #:konbini.service.koseki.deletion-model.tests))
      (let ((package (find-package name)))
        (is equal (list (find-package '#:common-lisp)) (package-use-list package))
        (do-symbols (symbol package)
          (when (and (search "KONBINI" (home symbol))
                     (not (member (home symbol)
                                  '("KONBINI.SERVICE.KOSEKI.MODEL.TESTS"
                                    "KONBINI.SERVICE.KOSEKI.DELETION-MODEL.TESTS")
                                  :test #'string=)))
            (true nil "~S comes from ~A" symbol (home symbol))))))
    ;; nor by a qualified name or a string
    (let ((model (text "tests/model.lisp"))
          (work (text "tests/deletion-model.lisp")))
      (is = (1+ (named "konbini.service.koseki.deletion-model.tests:" model)) (named "konbini" model))
      (is = 1 (named "konbini" work))
      (is eql (length "(in-package #:") (search "konbini.service.koseki.model.tests)" model))
      (true (search "(in-package #:konbini.service.koseki.deletion-model.tests)" work)))))

