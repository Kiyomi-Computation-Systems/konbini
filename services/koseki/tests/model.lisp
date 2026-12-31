(in-package #:konbini.service.koseki.model.tests)

;;;; The accounts of the reference model. A package that adds a transition adds a method of
;;;; APPLY-COMMAND, and a slot of STATE for a machine that is not here yet. Each rule names its
;;;; transition of the Koseki state model.
;;;;
;;;; Not here, each with the package that adds it: principals and what is refused to an API
;;;; token, the validation and normalization of names, every use of a password after its
;;;; enrollment, setup tokens, sessions, API tokens, keys, audit events, idempotency, and
;;;; deletion with the states deletion-pending and deleted.

(alexandria:define-constant +model-version+ "koseki-reference-model/1" :test #'equal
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

(defstruct (state (:copier nil))
  "NOW in milliseconds, and ACCOUNTS in the order of their creation."
  (now 0 :read-only t)
  (accounts '() :read-only t))

(defun initial-state (now)
  "No account, at the time NOW."
  (make-state :now now))

(defun projection (state)
  "What is compared with a system under test: a property list for each account, in the order
of the subject."
  (mapcar (lambda (account)
            (list :subject (account-subject account) :login-name (account-login-name account)
                  :display-name (account-display-name account)
                  :permissions (account-permissions account) :state (account-state account)
                  :revision (account-revision account) :created-at (account-created-at account)
                  :updated-at (account-updated-at account)
                  :password (account-password account)))
          (sort (copy-list (state-accounts state)) #'string< :key #'account-subject)))

(defun account-named (state subject)
  "The account of SUBJECT, or NIL."
  (find subject (state-accounts state) :key #'account-subject :test #'string=))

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

;;; The next state

(defun state-with (state account)
  "STATE with ACCOUNT in the place of the one with its subject, or added."
  (make-state :now (state-now state)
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

;;; The commands

(defgeneric apply-command (name state arguments)
  (:documentation "The step of the command NAME with ARGUMENTS, a property list, in STATE: the
next state, the outcome, and the effects, a list of the transitions applied, each a list of its
name and what it wrote. They commit together. What no effect names must not change."))

(defun run-command (state command)
  "The step of COMMAND, a list of a name and its arguments, as APPLY-COMMAND returns it."
  (apply-command (first command) state (rest command)))

(defun created (state &key subject login-name display-name permissions password)
  "KAC-01, with PWD-01 when there is a PASSWORD."
  (assert (null (account-named state subject)) () "A new subject is never one in use.")
  (if (login-name-held? state login-name subject)
      (values state :login-name-conflict '())
      (let ((permissions (permission-set permissions)))
        (values (state-with state (make-account
                                     :subject subject :login-name login-name
                                     :display-name display-name :permissions permissions
                                     :created-at (state-now state) :updated-at (state-now state)
                                     :password (and password (list password 1))))
                :created
                (list* (if permissions '(:kac-01 :account :permissions) '(:kac-01 :account))
                       (and password '((:pwd-01 :password))))))))

(defmethod apply-command ((name (eql :create-admin)) state arguments)
  "The operator command: an administrator with a password."
  (destructuring-bind (&key subject login-name (display-name login-name) phc) arguments
    (created state :subject subject :login-name login-name :display-name display-name
                   :permissions '("admin") :password phc)))

(defmethod apply-command ((name (eql :provision-subject)) state arguments)
  "An account made through the API has no password."
  (destructuring-bind (&key subject login-name display-name permissions) arguments
    (created state :subject subject :login-name login-name :display-name display-name
                   :permissions permissions)))

(defmethod apply-command ((name (eql :read-subject)) state arguments)
  "KAC-02."
  (destructuring-bind (&key subject) arguments
    (if (account-named state subject)
        (values state :account '((:kac-02)))
        (values state :account-not-found '()))))

(defun call-with-current-account (state subject expected-revision function)
  "Call FUNCTION with the account of SUBJECT once it is found and EXPECTED-REVISION is its
own; otherwise the refusal. An account deletion-pending would be refused next."
  (let ((account (account-named state subject)))
    (cond ((null account) (values state :account-not-found '()))
          ((/= expected-revision (account-revision account))
           (values state :revision-precondition-failed '()))
          (t (funcall function account)))))

(defun replaced (state account login-name display-name permissions)
  "KAC-03, or KAC-04 when nothing differs. The claim is checked before the guard."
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
          (t (values (state-with state
                       (changed-account state account :login-name login-name
                                                      :display-name display-name
                                                      :permissions permissions))
                     :updated
                     (if (equal permissions (account-permissions account))
                         '((:kac-03 :account))
                         '((:kac-03 :account :permissions))))))))

(defmethod apply-command ((name (eql :replace-subject)) state arguments)
  "CHANGES has the members of the patch; one that is absent stays as it is."
  (destructuring-bind (&key subject expected-revision changes) arguments
    (call-with-current-account
     state subject expected-revision
     (lambda (account)
       (destructuring-bind (&key (login-name (account-login-name account))
                              (display-name (account-display-name account))
                              (permissions (account-permissions account)))
           changes
         (replaced state account login-name display-name permissions))))))

(defmethod apply-command ((name (eql :disable-subject)) state arguments)
  "KAC-05, or KAC-04 for an account that is disabled."
  (destructuring-bind (&key subject expected-revision) arguments
    (call-with-current-account
     state subject expected-revision
     (lambda (account)
       (cond ((eq :disabled (account-state account)) (values state :unchanged '((:kac-04))))
             ((last-administrator? state account) (values state :last-admin '()))
             (t (values (state-with state
                          (changed-account state account :state-name :disabled))
                        :disabled '((:kac-05 :account)))))))))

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

(defmethod apply-command ((name (eql :advance-clock)) state arguments)
  "Time passes and nothing else happens."
  (destructuring-bind (&key by-ms) arguments
    (values (make-state :now (+ (state-now state) by-ms) :accounts (state-accounts state))
            :advanced '())))
