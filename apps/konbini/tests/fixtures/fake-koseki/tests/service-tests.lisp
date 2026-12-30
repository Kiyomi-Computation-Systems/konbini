(in-package #:konbini.service.fake-koseki.tests)

;;;; The service without HTTP.

(define-test the-service-declares-no-key-of-its-own
  (is equal '() (fake-koseki-declarations "fake-koseki")))

(define-test the-registry-names-the-service-and-is-fresh
  (false (eq (fake-koseki-registry) (fake-koseki-registry)))
  (is equal "fake-koseki" (konbini.lib.sqlite:registry-service (fake-koseki-registry)))
  (is equal '("0001-accounts" "0002-credentials")
      (mapcar #'konbini.lib.sqlite:migration-id
              (konbini.lib.sqlite:registry-migrations (fake-koseki-registry)))))

(define-test construction-has-no-side-effect
  (with-temporary-directory (directory)
    (service-at (concatenate 'string directory "app.db"))
    (is equal '() (uiop:directory-files directory))))

(define-test preflight-requires-a-migrated-database
  (with-temporary-directory (directory)
    (let ((path (concatenate 'string directory "app.db")))
      (fail (preflight-service! (service-at path) (open-context))
          'konbini.lib.sqlite:database-unavailable)
      (is equal '() (uiop:directory-files directory)))
    (let ((path (migrated-database directory)))
      (is eq nil (multiple-value-list (preflight-service! (service-at path) (open-context)))))))

(define-test preflight-refuses-a-database-without-the-history
  (with-temporary-directory (directory)
    (let* ((path (concatenate 'string directory "app.db"))
           (connection (konbini.lib.sqlite:open-connection! path :migration)))
      (unwind-protect (konbini.lib.sqlite:execute! connection "CREATE TABLE other (x)")
        (konbini.lib.sqlite:close-connection! connection))
      (fail (preflight-service! (service-at path) (open-context))))))

(define-test preflight-refuses-a-database-with-a-pending-migration
  (with-temporary-directory (directory)
    (let ((path (concatenate 'string directory "app.db")))
      (konbini.lib.sqlite:migrate-database!
       (konbini.lib.sqlite:acquire-database-lock! path)
       (konbini.lib.sqlite:make-registry "fake-koseki" '())
       (constantly "2026-01-01T00:00:00Z") "test")
      (fail (preflight-service! (service-at path) (open-context))
          'konbini.service.fake-koseki::fake-koseki-history-not-current))))

(define-test health-follows-the-start-and-the-release
  (with-temporary-directory (directory)
    (let ((service (service-at (migrated-database directory)))
          (ledger (make-handle-ledger)))
      (is equal '(:not-started) (health-reasons (service-health service)))
      (start-service! service (open-context) ledger)
      (true (health-ready? (service-health service)))
      (is equal '(:request-pool :readiness-probe) (ledger-held-kinds ledger))
      (drain-service! service)
      (stop-service! service (open-context))
      (release-handles! ledger)
      (is equal '() (ledger-held-kinds ledger))
      (is equal '(:not-started) (health-reasons (service-health service)))
      (fail (account-count service) 'fake-koseki-not-started))))

(define-test an-attempt-is-counted-until-its-window-ends-or-it-is-refunded
  (with-temporary-directory (directory)
    (let ((service (service-at (concatenate 'string directory "app.db"))))
      (dotimes (index 3)
        (is eq nil (reserve-attempt! service '("ada" "192.0.2.4") (* 1000 index))))
      (is = 57 (reserve-attempt! service '("ada" "192.0.2.4") 3000))
      (is = 1 (reserve-attempt! service '("ada" "192.0.2.4") 59999))
      ;; another address has its own count
      (is eq nil (reserve-attempt! service '("ada" "192.0.2.5") 3000))
      (refund-attempt! service '("ada" "192.0.2.4"))
      (is eq nil (reserve-attempt! service '("ada" "192.0.2.4") 3000))
      (is = 57 (reserve-attempt! service '("ada" "192.0.2.4") 3000))
      (is eq nil (reserve-attempt! service '("ada" "192.0.2.4") 60000)))))

(define-test the-count-is-read-from-the-database
  (with-temporary-directory (directory)
    (let ((path (migrated-database directory)))
      (with-started-service (service path)
        (is = 0 (account-count service))
        (let ((connection (konbini.lib.sqlite:open-connection! path :migration)))
          (unwind-protect (konbini.lib.sqlite:execute!
                           connection "INSERT INTO accounts (id) VALUES ('a'), ('b')")
            (konbini.lib.sqlite:close-connection! connection)))
        (is = 2 (account-count service))))
    (fail (account-count (service-at (concatenate 'string directory "app.db")))
        'fake-koseki-not-started)))

(define-test add-account-writes-one-account-and-says-so-without-its-name
  (with-temporary-directory (directory)
    (let* ((path (migrated-database directory))
           (events '())
           (service (make-fake-koseki :name "fake-koseki" :configuration (slice-for path)
                                      :process-generation "generation-1"
                                      :wall-clock (constantly 7)
                                      :log-event (lambda (event) (push event events))))
           (connection (konbini.lib.sqlite:open-connection! path :worker)))
      (flet ((add (name secret)
               (multiple-value-list
                (add-account! service connection :login-name name
                              :password-ref (konbini.lib.config:make-secret-handle secret)))))
        (unwind-protect
             (progn
               (is equal '(:done) (add "ada" "one"))
               (is equal '(:refused "login_name_conflict") (add "ada" "two"))
               (is equal '(:done) (add "eve" "one"))
               (is equal '(("ada" "ada:one") ("eve" "eve:one"))
                   (konbini.lib.sqlite:query-rows
                    connection
                    "SELECT accounts.id, secret FROM accounts JOIN credentials ON subject_id = accounts.id ORDER BY 1")))
          (konbini.lib.sqlite:close-connection! connection)))
      (is equal '(("account_added" 7 ()) ("account_added" 7 ()))
          (mapcar (lambda (event)
                    (list (konbini.lib.logging:event-code event)
                          (konbini.lib.logging:event-time-ms event)
                          (konbini.lib.logging:event-fields event)))
                  events)))))
