(in-package #:konbini.service.koseki.tests)

;;;; POST /me/deletion without the application (WP34): src/http/own-deletion-route.lisp. The answers over
;;;; HTTP are in the application's koseki-deletion-tests.lisp.

(define-test the-body-of-an-own-deletion-is-the-present-password-alone
  ;; ADR 0014, "Public API". A refused body never reaches the budget, and no issue holds a value.
  ;; THE DEFECT TO PLANT: a missing member passed as NIL
  (flet ((judged (text)
           (multiple-value-list
            (funcall (own-deletion-validator) nil '() (parse-json (utf-8 text))))))
    (is equal (list :pass "canary~~~password~~~")
        (judged "{\"current_password\":\"canary~~~password~~~\"}"))
    (dolist (text '("{}" "{\"current_password\":5}" "{\"current_password\":\"a\",\"reason\":\"b\"}"))
      (is eq :refuse (first (judged text)) "~A" text))))

(define-test an-own-deletion-ends-the-session-and-hashes-once
  ;; KAC-09; ADR 0012 AC 2; the settlement of ADR 0014 AC 21.
  ;; THE DEFECT TO PLANT: the ticket kept after an accepted request
  (with-sign-in-world (world)
    (let ((connection (world-connection world))
          (service (world-service world)))
      (store-account! connection :phc (store-phc (world-fake world)))
      (store-session! connection (koseki-verifier-keys service) (store-credential))
      (setf (fake-argon2-calls (world-fake world)) '())
      (let ((budget (koseki-attempt-budget service)))
        (is eq :accepted
            (values (delete-own-account! service
                                         (reserve-attempt! budget "10.0.0.1" :login-name "hana")
                                         :subject +store-subject+
                                         :session-id *canary-credential-id*
                                         :current (make-password *store-password*)
                                         :request-id +store-request-id+)))
        (is = 0 (tracked-entry-count budget)))
      (is = 1 (length (fake-argon2-calls (world-fake world))))
      (is equal "deletion-pending" (values (query-value connection "SELECT state FROM accounts")))
      (is equal "owner" (values (query-value connection
                                             "SELECT requested_by FROM deletion_operations"))))))
