(in-package #:konbini.service.koseki.tests)

;;;; A deleted account in the lists and the answers (WP36): src/account-records.lisp and
;;;; src/http/account-body.lisp. A tombstone is a value of its own, a DELETED-ACCOUNT, so that no code can
;;;; take it for an ACCOUNT.

(define-test accounts-and-tombstones-are-one-list-newest-first
  ;; ADR 0014 AC 52; the owner's answer 1A. The tombstone is the middle one of three.
  ;; THE DEFECT TO PLANT: the two lists joined end to end; the limit inside each half alone
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :subject (invariant-uuid 1) :login-name "hana")
      (store-account! connection :subject (invariant-uuid 3) :login-name "ren")
      (deletion-add! connection :subject (invariant-uuid 2) :state "completed" :participants '())
      (execute! connection "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, 5)"
                (invariant-uuid 2) +deletion-id+)
      (flet ((listed (&rest arguments)
               (mapcar (lambda (item)
                         (if (typep item 'deleted-account)
                             (list :deleted (deleted-account-subject item)
                                   (deleted-account-deleted-at item))
                             (konbini.service.koseki:account-subject item)))
                       (apply #'list-accounts connection arguments)))
             (deleted () (list :deleted (invariant-uuid 2) 5)))
        (is equal (list (invariant-uuid 3) (deleted) (invariant-uuid 1)) (listed :limit 5))
        (is equal (list (invariant-uuid 3) (deleted)) (listed :limit 2))
        (is equal (list (invariant-uuid 1)) (listed :after (invariant-uuid 2) :limit 5))
        ;; a name finds no tombstone
        (is equal (list (invariant-uuid 1)) (listed :login-name "hana" :limit 5))))))
