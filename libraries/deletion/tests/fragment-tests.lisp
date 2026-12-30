(in-package #:konbini.lib.deletion.tests)

;;;; The table as a migration fragment (ADR 0005, "Library migration fragments").

(define-test the-fixture-registry-consumes-both-fragments
  (let ((fragment (deletion-receipt-fragment)))
    (is equal "konbini.lib.deletion" (migration-fragment-name fragment))
    (is equal '() (migration-fragment-findings (fixture-registry) fragment))
    (is equal '() (migration-fragment-findings (fixture-registry) (idempotency-fragment)))
    ;; the check had something to judge
    (let ((others (remove "0003-receipts" (registry-migrations (fixture-registry))
                          :key #'migration-id :test #'equal)))
      (is = 2 (length others))
      (is equal '(:fragment-not-consumed)
          (mapcar #'fragment-finding-kind
                  (migration-fragment-findings (make-registry "fixture" others) fragment))))))

(define-test the-fragment-creates-and-never-if-not-exists
  (let ((statements (migration-fragment-statements (deletion-receipt-fragment) 1)))
    (is = 1 (length statements))
    (is eql 0 (search "CREATE TABLE deletion_receipts (" (first statements)))))

(define-test a-receipt-holds-the-subject-and-the-operation-and-nothing-else
  ;; ADR 0012, "Participant purge, receipt, and fence": "and no other data"
  (with-connections (connection)
    (flet ((insert (subject operation)
             (handler-case
                 (progn (execute! connection "INSERT INTO deletion_receipts VALUES (?, ?)"
                                  subject operation)
                        :stored)
               (database-error () :refused))))
      ;; the row is written by position, so the table has two columns and no third
      (is eq :stored (insert "s-1" "op-1"))
      (is equal '(("s-1" "op-1")) (receipt-rows connection))
      ;; unique by subject, not by operation
      (is eq :refused (insert "s-1" "op-2"))
      (is eq :stored (insert "s-2" "op-1"))
      (is eq :refused (insert nil "op-1"))
      (is eq :refused (insert "s-3" nil))
      (is eq :refused (insert "s-3" (coerce #(1 2) '(vector (unsigned-byte 8))))))))
