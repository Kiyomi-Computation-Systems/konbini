(in-package #:konbini.service.koseki)

;;;; An account as a value, and what a replacement of it may do (KAC-03, KAC-04; ADR 0014,
;;;; "Administration API"). Pure.

(defstruct (account (:copier nil))
  "An account as it is stored, with neither its password nor anything of its sessions. PERMISSIONS
are keywords, sorted by their stored texts. STATE is :ACTIVE, :DISABLED or :DELETION-PENDING.
REVISION is what a client's If-Match is held against. Times are Unix milliseconds. It prints its
type and its subject only."
  (subject "" :type string :read-only t)
  (login-name "" :type string :read-only t)
  (display-name "" :type string :read-only t)
  (permissions '() :type list :read-only t)
  (state :active :type (member :active :disabled :deletion-pending) :read-only t)
  (revision 1 :type (integer 1) :read-only t)
  (created-at 0 :type integer :read-only t)
  (updated-at 0 :type integer :read-only t))

(defmethod print-object ((account account) stream)
  (print-unreadable-object (account stream)
    (format stream "ACCOUNT ~A" (account-subject account))))

(defmethod describe-object ((account account) stream)
  "As PRINT-OBJECT: the default description would show the names."
  (format stream "~&~S~%" account))

(defstruct (deleted-account (:copier nil))
  "What is left of a deleted account (ADR 0012, \"Finalization\"): its SUBJECT and when its deletion was
completed, in Unix milliseconds. It is no ACCOUNT, so that no code takes it for one."
  (subject "" :type string :read-only t)
  (deleted-at 0 :type integer :read-only t))

(defun last-administrator? (&key (counted? (alexandria:required-argument :counted?))
                              (others (alexandria:required-argument :others)))
  "True when the target of a transition is the last administrator there is: COUNTED?, a generalized
boolean, says that the target is active, holds admin and has a password, and OTHERS, a count, how
many other accounts are so. True when COUNTED? and OTHERS is 0. An administrator without a password
is counted on neither side (the state model, the guard that KAC-03, KAC-05, KAC-07 and KAC-09
share)."
  (%require-unprinted others '(integer 0))
  (and counted? (zerop others)))

(defun %changes? (value)
  "True when VALUE is a property list of the changes that JUDGE-REPLACEMENT takes."
  (and (alexandria:proper-list-p value)
       (evenp (length value))
       (every (lambda (change)
                (case (car change)
                  ((:login-name :display-name) (stringp (cdr change)))
                  (:permissions (and (alexandria:proper-list-p (cdr change))
                                     (every #'keywordp (cdr change))))))
              (alexandria:plist-alist value))))

(defun %permissions-differ? (account changes)
  "True when CHANGES names permissions that are not, as a set, those of ACCOUNT."
  (let ((permissions (account-permissions account)))
    (not (alexandria:set-equal permissions (getf changes :permissions permissions)))))

(defun %changed? (account changes)
  "True when a member of CHANGES differs from ACCOUNT. One that is absent does not."
  (let ((login-name (account-login-name account))
        (display-name (account-display-name account)))
    (or (string/= login-name (getf changes :login-name login-name))
        (string/= display-name (getf changes :display-name display-name))
        (%permissions-differ? account changes))))

(defun judge-replacement (&key (account (alexandria:required-argument :account))
                            (current? (alexandria:required-argument :current?))
                            (changes (alexandria:required-argument :changes))
                            (name-held? (alexandria:required-argument :name-held?))
                            (last-administrator?
                             (alexandria:required-argument :last-administrator?)))
  "What becomes of a replacement (KAC-03, KAC-04), from facts, the first that holds of:

  :NOT-FOUND            ACCOUNT is NIL
  :STALE                not CURRENT?: the client's entity tag is not that of the account now
  :STATE-CONFLICT       the account is deletion-pending
  :UNCHANGED            no member of CHANGES differs from ACCOUNT
  :LOGIN-NAME-CONFLICT  NAME-HELD?: another account, in any state, holds the new login name
  :LAST-ADMIN           LAST-ADMINISTRATOR? and CHANGES names :PERMISSIONS without :ADMIN
  :UPDATED

ACCOUNT is an ACCOUNT or NIL. CHANGES is a property list of :LOGIN-NAME, :DISPLAY-NAME and
:PERMISSIONS, any of them absent, with the names normalized already; the permissions are compared as
sets, so an order or a repetition is no change. The other three are generalized booleans. Each
argument has no default: one left out is an error. A disabled account is replaced as an active one."
  (%require-unprinted account '(or null account))
  (%require-unprinted changes '(satisfies %changes?))
  (cond ((null account) :not-found)
        ((not current?) :stale)
        ((eq :deletion-pending (account-state account)) :state-conflict)
        ((not (%changed? account changes)) :unchanged)
        (name-held? :login-name-conflict)
        ((and last-administrator?
              (not (member :admin (getf changes :permissions '(:admin)))))
         :last-admin)
        (t :updated)))
