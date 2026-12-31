(in-package #:konbini.service.fake-akaibu.tests)

;;;; The service without HTTP: construction, the lifecycle and the items.

(defparameter *id-1* "0190f5a1-7c3e-7b21-9d44-000000000001")
(defparameter *id-2* "0190f5a1-7c3e-7b21-9d44-000000000002")
(defparameter *id-3* "0190f5a1-7c3e-7b21-9d44-000000000003")
(defparameter *ada* +fixture-subject-id+)
(defparameter *bob* "00000000-0000-7000-8000-000000000009")
(defparameter *at* "2026-09-13T14:25:31.482Z")

(define-test the-service-declares-no-key-of-its-own
  (is equal '() (fake-akaibu-declarations "fake-akaibu")))

(define-test the-registry-names-the-service-and-is-fresh
  (false (eq (fake-akaibu-registry) (fake-akaibu-registry)))
  (is equal "fake-akaibu" (konbini.lib.sqlite:registry-service (fake-akaibu-registry)))
  (is equal '("0001-items" "0002-idempotency-records" "0003-deletion-receipts")
      (mapcar #'konbini.lib.sqlite:migration-id
              (konbini.lib.sqlite:registry-migrations (fake-akaibu-registry)))))

(define-test the-registry-consumes-the-fragment-of-the-idempotency-library
  (is equal '() (konbini.lib.sqlite:migration-fragment-findings
                 (fake-akaibu-registry) (konbini.lib.idempotency:idempotency-fragment))))

(define-test the-registry-consumes-the-fragment-of-the-deletion-library
  (is equal '() (konbini.lib.sqlite:migration-fragment-findings
                 (fake-akaibu-registry) (konbini.lib.deletion:deletion-receipt-fragment))))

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
       (konbini.lib.sqlite:make-registry "fake-akaibu" '())
       (constantly "2026-01-01T00:00:00Z") "test")
      (fail (preflight-service! (service-at path) (open-context))
          'konbini.service.fake-akaibu::fake-akaibu-history-not-current))))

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
      (fail (list-items service *ada* nil 10) 'fake-akaibu-not-started))))

(define-test items-are-refused-when-the-service-is-not-started
  (with-temporary-directory (directory)
    (let ((service (service-at (migrated-database directory))))
      (fail (list-items service *ada* nil 10) 'fake-akaibu-not-started)
      (fail (create-item! service *ada* *id-1* "a" nil *at*) 'fake-akaibu-not-started))))

(define-test an-item-is-created-and-found
  (with-temporary-directory (directory)
    (with-started-service (service (migrated-database directory))
      (is eq :created (create-item! service *ada* *id-1* "a" nil *at*))
      (let ((item (find-item service *ada* *id-1*)))
        (is equal (list *id-1* "a" nil 1 *at*)
            (list (item-id item) (item-title item) (item-note item) (item-revision item)
                  (item-created-at item))))
      (false (find-item service *ada* *id-2*)))))

(define-test a-second-item-of-one-title-is-not-created
  (with-temporary-directory (directory)
    (with-started-service (service (migrated-database directory))
      (create-item! service *ada* *id-1* "a" nil *at*)
      (is eq :title-taken (create-item! service *ada* *id-2* "a" "other" *at*))
      (false (find-item service *ada* *id-2*)))))

(define-test an-item-is-seen-and-changed-by-its-own-subject-only
  (with-temporary-directory (directory)
    (with-started-service (service (migrated-database directory))
      (create-item! service *ada* *id-1* "a" nil *at*)
      (false (find-item service *bob* *id-1*))
      (is equal '() (list-items service *bob* nil 10))
      (is eq :not-found (replace-item! service *bob* *id-1* (constantly t) "z" nil))
      ;; and a title is taken within a subject only
      (is eq :created (create-item! service *bob* *id-2* "a" nil *at*))
      (is equal (list *id-2*) (mapcar #'item-id (list-items service *bob* nil 10)))
      (is equal (list *id-1*) (mapcar #'item-id (list-items service *ada* nil 10)))
      (is equal "a" (item-title (find-item service *ada* *id-1*))))))

(define-test items-are-listed-by-identifier-after-a-position
  (with-temporary-directory (directory)
    (with-started-service (service (migrated-database directory))
      (create-item! service *ada* *id-2* "b" nil *at*)
      (create-item! service *ada* *id-3* "c" nil *at*)
      (create-item! service *ada* *id-1* "a" nil *at*)
      (is equal (list *id-1* *id-2*) (mapcar #'item-id (list-items service *ada* nil 2)))
      (is equal (list *id-3*) (mapcar #'item-id (list-items service *ada* *id-2* 2))))))

(define-test a-replacement-follows-the-revision
  (with-temporary-directory (directory)
    (with-started-service (service (migrated-database directory))
      (create-item! service *ada* *id-1* "a" "n" *at*)
      (create-item! service *ada* *id-2* "b" nil *at*)
      (is eq :not-found (replace-item! service *ada* *id-3* (constantly t) "z" nil))
      (is eq :stale (replace-item! service *ada* *id-1* (constantly nil) "z" nil))
      (is eq :title-taken (replace-item! service *ada* *id-1* (constantly t) "b" nil))
      (is equal "a" (item-title (find-item service *ada* *id-1*)))
      (multiple-value-bind (outcome item)
          (replace-item! service *ada* *id-1* (lambda (item) (= 1 (item-revision item))) "a" nil)
        (is eq :replaced outcome)
        (is equal '("a" nil 2) (list (item-title item) (item-note item) (item-revision item))))
      (is = 2 (item-revision (find-item service *ada* *id-1*))))))

;;; Concurrent writers: a check and its write are one transaction

(defconstant +writers+ 8)

(defun call-with-wide-service (path function)
  "Call FUNCTION with a started service whose pool holds a connection for each
writer."
  (let ((service (make-fake-akaibu
                  :name "fake-akaibu" :process-generation "generation-1"
                  :configuration (slice-for path :pool-size +writers+ :timeout-ms 5000)))
        (ledger (make-handle-ledger)))
    (start-service! service (open-context) ledger)
    (unwind-protect (funcall function service)
      (release-handles! ledger))))

(defun together (function)
  "Call FUNCTION, of a writer's number, on +WRITERS+ threads that start at once.
The list of the values, or the type of the error, of each."
  (let ((gate (sb-thread:make-semaphore)))
    (let ((threads (mapcar (lambda (number)
                             (sb-thread:make-thread
                              (lambda ()
                                (sb-thread:wait-on-semaphore gate :timeout 10)
                                (handler-case (values (funcall function number))
                                  (error (condition) (type-of condition))))))
                           (alexandria-iota +writers+))))
      (sb-thread:signal-semaphore gate +writers+)
      (mapcar (lambda (thread) (sb-thread:join-thread thread :timeout 30 :default :timeout))
              threads))))

(defun alexandria-iota (count)
  (let ((numbers '()))
    (dotimes (number count (nreverse numbers))
      (push number numbers))))

(define-test concurrent-creations-of-one-title-create-one-item
  (with-temporary-directory (directory)
    (call-with-wide-service
     (migrated-database directory)
     (lambda (service)
       (dotimes (round 40)
         (let ((outcomes (together
                          (lambda (number)
                            (create-item! service *ada* (format nil "~3,'0D-~D" round number)
                                          (format nil "title ~D" round) nil *at*)))))
           (is equal (list 1 (1- +writers+))
               (list (count :created outcomes) (count :title-taken outcomes))
               "round ~D: ~S" round outcomes)))))))

(define-test concurrent-replacements-of-one-revision-replace-once
  (with-temporary-directory (directory)
    (call-with-wide-service
     (migrated-database directory)
     (lambda (service)
       (create-item! service *ada* *id-1* "a" nil *at*)
       (let ((outcomes (together
                        (lambda (number)
                          (replace-item! service *ada* *id-1*
                                         (lambda (item)
                                           ;; hold the check open so that the
                                           ;; writers overlap
                                           (sleep 0.05)
                                           (= 1 (item-revision item)))
                                         (format nil "writer ~D" number) nil)))))
         (is equal (list 1 (1- +writers+))
             (list (count :replaced outcomes) (count :stale outcomes))
             "~S" outcomes)
         (is = 2 (item-revision (find-item service *ada* *id-1*))))))))

(define-test count-items-says-how-many-its-connection-reads
  (with-temporary-directory (directory)
    (let ((path (migrated-database directory))
          (events '()))
      (with-started-service (service path)
        (create-item! service *ada* *id-1* "a" nil *at*)
        (create-item! service *ada* *id-2* "b" nil *at*))
      (let ((service (make-fake-akaibu :name "fake-akaibu" :configuration (slice-for path)
                                       :process-generation "generation-1"
                                       :log-event (lambda (event) (push event events))))
            (connection (konbini.lib.sqlite:open-connection! path :verifier)))
        (unwind-protect (is eq :done (count-items! service connection))
          (konbini.lib.sqlite:close-connection! connection)))
      (is equal '(("items_counted" (("item_count" . 2))))
          (mapcar (lambda (event)
                    (list (konbini.lib.logging:event-code event)
                          (konbini.lib.logging:event-fields event)))
                  events)))))
