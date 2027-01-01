(in-package #:konbini.service.koseki.tests)

;;;; The steps of the lease of a deletion (WP35, WP37): src/deletion-leases.lisp.

(define-test a-count-above-a-lowered-limit-blocks-at-the-next-failure
  ;; ADR 0012, "at or above"; ADR 0007 AC 27: the limit was lowered between two runs.
  ;; THE DEFECT TO PLANT: = in the place of >=, by a policy made from the count, since the comparison is
  ;; the library's
  (with-deletion-database (connection)
    (deletion-add! connection :participants '(("archives" "unacknowledged" 5) "reader"))
    (deletion-lease! connection)
    (is equal '(:blocked "archives")
        (multiple-value-list
         (with-write-transaction (connection)
           (fail-deletion! connection (deletion-test-policy :limit 3)
                           :operation +deletion-id+ :build +deletion-build+
                           :reason "database_unavailable" :token +deletion-token+
                           :now (1+ +store-now+)))))
    (is equal '("blocked" 1 0 0 nil "database_unavailable" nil nil) (deletion-row connection))
    (is equal '(("archives" "unacknowledged" 6 nil) ("reader" "unacknowledged" 0 nil))
        (deletion-participant-rows connection))))

(define-test an-expired-lease-of-this-process-is-charged-and-one-of-an-earlier-is-free
  ;; DEL-07; ADR 0012 AC 22, 23. THE DEFECT TO PLANT: every expiry free
  (dolist (row '(("generation-1" (:charged-retry "archives") 0 1)
                 ("generation-0" (:free nil) 1 0)))
    (destructuring-bind (generation (outcome participant) recoveries failures) row
      (with-deletion-database (connection)
        (deletion-add! connection)
        (deletion-lease! connection :generation generation :expires-at (1+ +store-now+))
        (flet ((recover! (now)
                 (recover-deletions! connection (deletion-test-policy) :build +deletion-build+
                                                                       :generation "generation-1"
                                                                       :now now)))
          (is equal '() (recover! +store-now+))
          (is equal (list (list +deletion-id+ outcome participant)) (recover! (1+ +store-now+)))
          (is equal '() (recover! (1+ +store-now+))))
        (is = recoveries (query-value connection
                                      "SELECT process_recoveries FROM deletion_operations"))
        (is = failures (query-value connection
                                    "SELECT failures FROM deletion_participants WHERE participant = 'archives'"))))))

(define-test a-step-whose-lease-has-ended-writes-nothing
  ;; ADR 0012 AC 21; decision 31: at the expiry itself the lease is over.
  ;; THE DEFECT TO PLANT: the time left out of the condition
  (with-deletion-database (connection)
    (deletion-add! connection)
    (deletion-lease! connection)
    (flet ((acknowledge! (token now)
             (with-write-transaction (connection)
               (acknowledge-participant! connection (deletion-test-policy)
                                         :operation +deletion-id+ :participant "archives"
                                         :token token :now now))))
      (let ((before (list (deletion-row connection) (deletion-participant-rows connection))))
        (is eq :stale-lease (acknowledge! "another-token" (1+ +store-now+)))
        (is eq :stale-lease (acknowledge! +deletion-token+ (+ +store-now+ 300000)))
        (is equal before (list (deletion-row connection) (deletion-participant-rows connection))))
      (is eq :checkpointed (acknowledge! +deletion-token+ (+ +store-now+ 299999))))))
