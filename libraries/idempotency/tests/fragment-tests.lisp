(in-package #:konbini.lib.idempotency.tests)

;;;; The table as a migration fragment (ADR 0005, "Library migration fragments").

(define-test the-fixture-registry-consumes-the-fragment
  (let ((fragment (idempotency-fragment)))
    (is equal "konbini.lib.idempotency" (migration-fragment-name fragment))
    (is equal '() (migration-fragment-findings (fixture-registry) fragment))
    ;; the check above had something to judge: the same registry without the
    ;; fragment's migration has a finding
    (let ((others (remove "0002-idempotency" (registry-migrations (fixture-registry))
                          :key #'konbini.lib.sqlite:migration-id :test #'equal)))
      (is = 1 (length others))
      (is equal '(:fragment-not-consumed)
          (mapcar #'fragment-finding-kind
                  (migration-fragment-findings (make-registry "fixture" others) fragment))))))

(define-test the-fragment-creates-and-never-if-not-exists
  (let ((statements (migration-fragment-statements (idempotency-fragment) 1)))
    (is = 2 (length statements))
    (dolist (statement statements)
      (is eql 0 (search "CREATE " statement))
      (false (search "IF NOT EXISTS" (string-upcase statement))))))

(define-test the-table-refuses-a-row-that-the-library-would-not-write
  (with-connections (connection)
    (flet ((insert (&key (digest (make-array 32 :element-type '(unsigned-byte 8)
                                                :initial-element 0))
                      (status 200) (media-type nil) (body nil) (key "k") (stored-at 0))
             (handler-case
                 (progn
                   (execute! connection "INSERT INTO idempotency_records VALUES ('s', 'POST', '/p', 'o', ?, ?, ?, ?, '', ?, ?)"
                             key digest stored-at status media-type body)
                   :stored)
               (konbini.lib.sqlite:database-error () :refused))))
      (is eq :stored (insert))
      (is eq :refused (insert))
      (is eq :stored (insert :key "k2" :media-type "a/b" :body (octets-of)))
      (is eq :refused (insert :key "k3" :digest (octets-of 1 2)))
      (is eq :refused (insert :key "k3" :status 199))
      (is eq :refused (insert :key "k3" :status 600))
      (is eq :refused (insert :key "k3" :media-type "a/b"))
      (is eq :refused (insert :key "k3" :body (octets-of 1)))
      (is eq :refused (insert :key nil))
      (is eq :refused (insert :key "k3" :stored-at "now")))))
