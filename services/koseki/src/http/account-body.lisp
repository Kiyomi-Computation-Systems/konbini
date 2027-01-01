(in-package #:konbini.service.koseki.http)

;;;; The representation Account of the wire (ADR 0014, "Public API"), and that of a deleted account
;;;; ("Accounts in every state"). Pure.

(alexandria:define-constant +account-state-words+
    '((:active . "active") (:disabled . "disabled") (:deletion-pending . "deletion_pending"))
  :test #'equal
  :documentation "Each state of an account and its word on the wire.")

(defun account-body (account)
  "The JSON object of ACCOUNT, in this order, and no other member:

  id            its subject
  login_name    as it is stored, normalized
  display_name  likewise; never null
  permissions   an array of the stored texts, sorted
  state         \"active\", \"disabled\" or \"deletion_pending\" (snake_case, not the stored text)
  created_at    RFC 3339 in UTC with milliseconds (FORMAT-WIRE-TIMESTAMP)
  updated_at    likewise

The same under /me and under the administration. It has neither the revision nor a word of a
password. An ACCOUNT that is none is a TYPE-ERROR that does not hold it."
  (%require-unprinted account 'account)
  (flet ((word (value words) (cdr (assoc value words))))
    (json-object-from-alist
     (list (cons "id" (account-subject account))
           (cons "login_name" (account-login-name account))
           (cons "display_name" (account-display-name account))
           (cons "permissions"
                 (json-array-from-list (mapcar (lambda (permission)
                                                 (word permission +stored-permissions+))
                                               (account-permissions account))))
           (cons "state" (word (account-state account) +account-state-words+))
           (cons "created_at" (format-wire-timestamp (account-created-at account)))
           (cons "updated_at" (format-wire-timestamp (account-updated-at account)))))))

(defun deleted-account-body (subject deleted-at)
  "The JSON object of the deleted account SUBJECT, in this order, and no other member:

  id          SUBJECT
  state       \"deleted\"
  deleted_at  DELETED-AT, the Unix milliseconds of its tombstone, as the times of ACCOUNT-BODY

It has no entity tag, since no revision is stored."
  (%require-unprinted subject '(satisfies uuidv7?))
  (%require-unprinted deleted-at 'integer)
  (json-object-from-alist (list (cons "id" subject)
                                (cons "state" "deleted")
                                (cons "deleted_at" (format-wire-timestamp deleted-at)))))

(defun listed-account-body (item)
  "The JSON object of ITEM of LIST-ACCOUNTS: ACCOUNT-BODY, or DELETED-ACCOUNT-BODY of a DELETED-ACCOUNT."
  (if (typep item 'deleted-account)
      (deleted-account-body (deleted-account-subject item) (deleted-account-deleted-at item))
      (account-body item)))

(defun listed-account-subject (item)
  "The subject of ITEM of LIST-ACCOUNTS."
  (if (typep item 'deleted-account) (deleted-account-subject item) (account-subject item)))

(defun account-entity-tag (account)
  "The strong entity tag of ACCOUNT: MAKE-ENTITY-TAG of \"accounts.account\", its subject and its
revision, so the tag read at /me is good for the administration's PATCH and the other way round, and
a password change, which the representation does not show, does not move it."
  (%require-unprinted account 'account)
  (make-entity-tag "accounts.account" (account-subject account) (account-revision account)))
