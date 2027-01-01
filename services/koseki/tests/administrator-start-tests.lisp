(in-package #:konbini.service.koseki.tests)

;;;; The warning of a start whose database has accounts and no administrator who can sign in (ADR
;;;; 0014, "First administrator", AC 18 and 44). The application asks for it, after the reconciliation of
;;;; deletions (ADR 0007; WP38): the start of the service itself says nothing.

(defun administrator-start-events (path)
  "The codes, levels and fields of the events of a start on the database at PATH and of what the
application calls after it, without those of the accepted key generations, which are of KEY-BOOT-TESTS. The
start alone gives none."
  (let ((recorder (make-log-recorder)))
    (with-started-service (service ledger (service-of (slice-for path)
                                                      :log-event (recorder-function recorder)))
      (false (find "no_active_admin" (recorded-events recorder) :key #'event-code :test #'string=))
      (with-connection (connection path)
        (is eq nil (warn-without-administrator! service connection)))
      (mapcar (lambda (event) (list (event-code event) (event-level event) (event-fields event)))
              (remove "verifier_generations_changed" (recorded-events recorder)
                      :key #'event-code :test #'string=)))))

(define-test a-start-whose-only-administrator-has-no-password-warns-once-and-goes-on
  ;; WATCHED: count an administrator without a password
  (with-database (path)
    (is equal '() (administrator-start-events path) "an empty database is not warned of")
    (with-connection (connection path) (store-account! connection :permissions '("admin")))
    (is equal '(("no_active_admin" :warn ())) (administrator-start-events path))))

(define-test a-start-warns-of-every-database-without-an-administrator-who-can-sign-in
  ;; ADR 0014, AC 18 and 44: "The event holds no subject identifier". WATCHED: the check skipped; the
  ;; warning given whatever it says
  (dolist (row (list '(1 "disabled" ("admin") t) '(1 "deletion-pending" ("admin") t)
                     '(1 "active" () t) '(1 "active" ("admin") nil)
                     '(0 "active" ("admin") t)))
    (destructuring-bind (warnings state permissions password?) row
      (with-database (path)
        (with-connection (connection path)
          (store-account! connection :state state :permissions permissions
                                     :phc (and password? (history-phc 1))))
        (is equal (make-list warnings :initial-element '("no_active_admin" :warn ()))
            (administrator-start-events path) "~S" row)))))

(define-test a-database-that-cannot-say-who-administers-is-an-error-for-the-caller
  ;; the application fails the start for it (RECONCILE-AT-START!)
  (with-database (path)
    (let ((service (service-at path)))
      (with-connection (connection path)
        (sb-int:encapsulate 'active-administrator-check 'administrator-start
                            (lambda (function connection)
                              (declare (ignore function connection))
                              (error 'operation-aborted)))
        (unwind-protect (fail (warn-without-administrator! service connection) 'operation-aborted)
          (sb-int:unencapsulate 'active-administrator-check 'administrator-start))))))
