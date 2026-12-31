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
              ((:kac-01 :account :permissions) (:pwd-01 :password))
              ((:subject "s-1" :login-name "hana" :display-name "hana" :permissions ("admin")
                :state :active :revision 1 :created-at 1000 :updated-at 1000
                :password ("$argon2id$1" 1))))
      (apply #'model-step (initial-state 1000) (model-admin "s-1" "hana")))
  ;; MD-LIF-118: the login name unless a display name is given
  (is equal "Hana"
      (getf (first (third (apply #'model-step (initial-state 1000)
                                 (append (model-admin "s-1" "hana") '(:display-name "Hana")))))
            :display-name)))

(define-test kac-01-over-the-api-starts-without-a-password
  (is equal '(:created ((:kac-01 :account))
              ((:subject "s-1" :login-name "hana" :display-name "A name" :permissions ()
                :state :active :revision 1 :created-at 1000 :updated-at 1000 :password nil)))
      (apply #'model-step (initial-state 1000) (model-user "s-1" "hana")))
  (is equal '((:kac-01 :account :permissions))
      (second (apply #'model-step (initial-state 1000) (model-user "s-1" "hana" "admin")))))

(define-test a-held-login-name-is-refused-whatever-the-state-of-its-account
  (dolist (state (list (model-after (model-admin "s-1" "hana") (model-user "s-2" "taro"))
                       (model-after (model-admin "s-1" "yuki") (model-user "s-2" "hana")
                                    '(:disable-subject :subject "s-2" :expected-revision 1))))
    (apply #'model-refused state :login-name-conflict (model-user "s-3" "hana"))
    (apply #'model-refused state :login-name-conflict (model-admin "s-3" "hana"))))

(define-test kac-02-reads-and-changes-nothing
  (let ((state (model-after (model-admin "s-1" "hana"))))
    (is equal (list :account '((:kac-02)) (projection state))
        (model-step state :read-subject :subject "s-1"))
    (model-refused state :account-not-found :read-subject :subject "s-2")))

(define-test kac-03-replaces-what-is-named-and-advances-the-revision-once
  (let ((state (model-after (model-admin "s-1" "hana") (model-user "s-2" "taro")
                            '(:advance-clock :by-ms 5))))
    (flet ((after (&rest changes)
             (destructuring-bind (outcome effects accounts)
                 (model-step state :replace-subject :subject "s-1" :expected-revision 1
                                                    :changes changes)
               (is eq :updated outcome)
               (is equal (second (projection state)) (second accounts))
               (list effects (first accounts)))))
      (is equal '(((:kac-03 :account))
                  (:subject "s-1" :login-name "new" :display-name "New" :permissions ("admin")
                   :state :active :revision 2 :created-at 1000 :updated-at 1005
                   :password ("$argon2id$1" 1)))
          (after :login-name "new" :display-name "New"))
      (is equal '((:kac-03 :account :permissions))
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
        (second (projection disabled)))
    (destructuring-bind (outcome effects accounts)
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
