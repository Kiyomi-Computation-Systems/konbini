(in-package #:konbini.service.koseki.tests)

;;;; The steps of the lease of a deletion (WP35, WP37): src/deletion-leases.lisp.

(define-test a-count-above-a-lowered-limit-blocks-at-the-next-failure
  ;; ADR 0012, "at or above"; ADR 0007 AC 27: the limit was lowered between two runs.
  ;; WATCHED: a count at or above the limit taken for 0, so that only the count that meets the limit
  ;; blocks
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
  ;; DEL-07; ADR 0012 AC 22, 23. WATCHED: every expiry free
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
  ;; WATCHED: the time left out of the condition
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

(define-test a-deletion-is-due-at-its-time-and-not-a-millisecond-before
  ;; DEL-02, "next-eligible time at or before now". WATCHED: due a second early
  (with-deletion-database (connection)
    (deletion-add! connection :next-due (1+ +store-now+))
    (false (deletion-due? connection +store-now+))
    (true (deletion-due? connection (1+ +store-now+)))))

(defparameter *leased-ahead* '((3600000 nil) (3600001 t))
  "How far ahead of now a stored instant is, and whether it counts as passed: the longest that a
legitimate wait can be, and a millisecond more (MD-LIF-128).")

(define-test a-due-time-more-than-an-hour-ahead-is-of-a-wrong-clock-and-is-due
  ;; DEL-02. WATCHED: the bound compared with >=; the bound left out of the SQL
  (dolist (row *leased-ahead*)
    (destructuring-bind (ahead due?) row
     (with-deletion-database (connection)
       (deletion-add! connection :next-due (+ +store-now+ ahead))
       (is eq due? (deletion-wait-over? (+ +store-now+ ahead) +store-now+) "~D" ahead)
       (is eq due? (deletion-due? connection +store-now+) "~D" ahead)
       (is equal (and due? +deletion-id+)
           (with-write-transaction (connection)
             (claim-deletion! connection (deletion-test-policy)
                              :build +deletion-build+ :token +deletion-token+
                              :generation "generation-1" :now +store-now+
                              :claims-open? (constantly t)))
           "~D" ahead)))))

(define-test a-lease-that-ends-more-than-an-hour-ahead-is-of-a-wrong-clock-and-has-ended
  ;; DEL-07. WATCHED: the bound compared with >=; the bound left out of the recovery
  (dolist (row *leased-ahead*)
    (destructuring-bind (ahead ended?) row
     (with-deletion-database (connection)
       (deletion-add! connection)
       (deletion-lease! connection :generation "generation-0" :expires-at (+ +store-now+ ahead))
       (is equal (if ended? (list (list +deletion-id+ :free nil)) '())
           (recover-deletions! connection (deletion-test-policy)
                               :build +deletion-build+ :generation "generation-1" :now +store-now+)
           "~D" ahead)))))

(define-test a-claim-does-not-wait-for-a-lease-that-ends-more-than-an-hour-ahead
  ;; "The worker holds at most one lease at a time": one of a wrong clock is none.
  ;; WATCHED: the bound left out of what the claim takes for held
  (dolist (row *leased-ahead*)
    (destructuring-bind (ahead ended?) row
     (with-deletion-database (connection)
       (deletion-add! connection)
       (let ((other (leased-another! connection 1)))
         (deletion-lease! connection :id other :token other :expires-at (+ +store-now+ ahead))
         (is equal (and ended? +deletion-id+) (leased-claim! connection +store-now+) "~D" ahead))))))

(define-test the-holder-of-a-lease-that-ends-far-ahead-still-writes
  ;; The fence is the token and the lease's own end, as before: only the claim and the recovery count the
  ;; bound. WATCHED: the bound put into the holder's steps
  (with-deletion-database (connection)
    (deletion-add! connection)
    (deletion-lease! connection :expires-at (+ +store-now+ 3600001))
    (is eq :checkpointed (leased-acknowledge! connection +store-now+))))

(defun leased-draw-ahead (source)
  "How far from now a stored instant is, in milliseconds: at an edge of the rule or anywhere, also past."
  (if (zerop (draw-below source 2))
      (draw-choice source '(-1 0 1 3599999 3600000 3600001))
      (- (draw-below source 40000000) 4000000)))

(define-test the-statement-of-the-claim-and-the-rule-agree-on-every-due-time
  ;; WATCHED: the bound left out of the SQL; another bound in one of the two
  (with-deletion-database (connection)
    (deletion-add! connection)
    (true (check-property
           "a due time and now" #'leased-draw-ahead
           (lambda (ahead)
             (execute! connection "UPDATE deletion_operations SET next_due_ms = ?" (+ +store-now+ ahead))
             (eq (deletion-wait-over? (+ +store-now+ ahead) +store-now+)
                 (deletion-due? connection +store-now+)))
           :cases 200))))

;;; The steps by short names. Helpers are prefixed LEASED-. Each call is a transaction of its own, as the
;;; worker's are, and the time is always an argument.

(defconstant +leased-life+ 300000 "A lease's life under DELETION-TEST-POLICY, in milliseconds.")

(defun leased-claim! (connection now &key (token +deletion-token+) (generation "generation-1")
                                       (build +deletion-build+) (claims-open? (constantly t)))
  (with-write-transaction (connection)
    (claim-deletion! connection (deletion-test-policy)
                     :build build :token token :generation generation :now now
                     :claims-open? claims-open?)))

(defun leased-acknowledge! (connection now &key (participant "archives") (token +deletion-token+))
  (with-write-transaction (connection)
    (acknowledge-participant! connection (deletion-test-policy)
                              :operation +deletion-id+ :participant participant :token token
                              :now now)))

(defun leased-not-in-build! (connection now &key (participant "archives") (token +deletion-token+))
  (with-write-transaction (connection)
    (record-not-in-build! connection (deletion-test-policy)
                          :operation +deletion-id+ :participant participant :token token :now now)))

(defun leased-fail! (connection now &key (build +deletion-build+) (token +deletion-token+)
                                      (policy (deletion-test-policy)))
  "A list of the two values of FAIL-DELETION!."
  (multiple-value-list
   (with-write-transaction (connection)
     (fail-deletion! connection policy :operation +deletion-id+ :build build
                                       :reason "database_unavailable" :token token :now now))))

(defun leased-release! (connection now &key (token +deletion-token+))
  (with-write-transaction (connection)
    (release-deletion! connection (deletion-test-policy)
                       :operation +deletion-id+ :token token :now now)))

(defun leased-recover! (connection now &key (generation "generation-1") (build +deletion-build+)
                                         (policy (deletion-test-policy)))
  (recover-deletions! connection policy :build build :generation generation :now now))

(defun leased-lease (connection &optional (id +deletion-id+))
  "(TOKEN EXPIRES-AT GENERATION) of the operation ID."
  (first (query-rows connection
                     "SELECT lease_token, lease_expires_at_ms, lease_generation FROM deletion_operations WHERE id = ?"
                     id)))

(defun leased-tables (connection)
  "Both tables whole, to say that nothing has changed."
  (list (deletion-table connection "deletion_operations")
        (deletion-table connection "deletion_participants")))

(defun leased-uuid (number)
  (format nil "0199d0c5-7a10-7c3e-9f14-~12,'0x" number))

(defun leased-another! (connection number &rest arguments)
  "The operation NUMBER of another account that is deletion-pending, as DELETION-ADD! makes it. Its
identifier."
  (let ((subject (format nil "0199d0c5-7a10-7c3e-9f15-~12,'0x" number)))
    (store-account! connection :subject subject :login-name (format nil "person-~D" number)
                               :state "deletion-pending")
    (apply #'deletion-add! connection :id (leased-uuid number) :subject subject arguments)
    (leased-uuid number)))

;;; DEL-02

(define-test a-claim-leases-the-operation-that-is-due
  ;; DEL-02, every effect. WATCHED: the process recoveries set to 0; the snapshot not stored; a
  ;; leased operation taken again
  (with-deletion-database (connection)
    (deletion-add! connection
                   :state "retry" :attempts 4 :finalization-failures 2 :process-recoveries 1
                   :next-due +store-now+ :reason "database_unavailable"
                   :participants '(("gone" "not_in_build" 0 5) ("reader" "not_in_build" 3 6)))
    (is eq nil (leased-claim! connection (1- +store-now+)))
    (is equal "retry" (first (deletion-row connection)))
    (is equal +deletion-id+ (leased-claim! connection +store-now+))
    (is equal (list "leased" 5 2 1 nil nil +deletion-token+ nil) (deletion-row connection))
    (is equal (list +deletion-token+ (+ +store-now+ +leased-life+) "generation-1")
        (leased-lease connection))
    (is equal '(("archives" "unacknowledged" 0 nil) ("gone" "not_in_build" 0 5)
                ("reader" "unacknowledged" 3 nil))
        (deletion-participant-rows connection))
    ;; it is leased: no claim takes it, of this process or another, and not once it has expired
    (let ((before (leased-tables connection)))
      (dolist (generation '("generation-1" "generation-2"))
        (dolist (now (list +store-now+ (+ +store-now+ (* 2 +leased-life+))))
          (is eq nil (leased-claim! connection now :generation generation :token "another"))))
      (is equal before (leased-tables connection)))))

(define-test a-claim-takes-only-what-waits-of-an-account-that-is-deletion-pending
  ;; DEL-02, "Guard". WATCHED: the state of the account left out of the query
  (dolist (state '("blocked" "completed"))
    (with-deletion-database (connection)
      (deletion-add! connection :state state)
      (is eq nil (leased-claim! connection (* 2 +store-now+)) "~A" state)))
  (dolist (state '("active" "disabled"))
    (with-deletion-database (connection)
      (deletion-add! connection)
      (execute! connection "UPDATE accounts SET state = ?" state)
      (is eq nil (leased-claim! connection +store-now+) "~A" state)
      (execute! connection "UPDATE accounts SET state = 'deletion-pending'")
      (is equal +deletion-id+ (leased-claim! connection +store-now+)))))

(define-test the-claim-gate-is-asked-last-and-inside-the-transaction
  ;; ADR 0007, "Drain and leased work"; ADR 0012 AC 24
  ;; WATCHED: the gate asked before the selection; its answer not looked at
  (with-deletion-database (connection)
    (let ((asked '()))
      (flet ((gate (answer)
               (lambda ()
                 (push (konbini.lib.sqlite:connection-in-write-transaction? connection) asked)
                 answer)))
        ;; nothing to claim: it is not asked
        (is eq nil (leased-claim! connection +store-now+ :claims-open? (gate t)))
        (is equal '() asked)
        (deletion-add! connection :participants '())
        (let ((before (leased-tables connection)))
          (is eq nil (leased-claim! connection +store-now+ :claims-open? (gate nil)))
          (is equal before (leased-tables connection)))
        (is equal +deletion-id+ (leased-claim! connection +store-now+ :claims-open? (gate t)))
        (is equal '(t t) asked)))))

(defun leased-add-six! (connection)
  "Six operations that are due, 1 to 6."
  ;; number, recoveries, and how long it has been due
  (dolist (row '((6 0 10) (2 0 20) (4 2 5) (3 1 5) (5 1 9) (1 0 10)))
    (destructuring-bind (number recoveries waited) row
      (leased-another! connection number :process-recoveries recoveries
                                         :next-due (- +store-now+ waited)))))

(define-test what-has-been-recovered-is-claimed-first-and-then-what-has-waited-longest
  ;; ADR 0012, "this only puts such an operation first"; ADR 0007, "Isolation of recovered work"
  ;; WATCHED: the order by the count of the recoveries, and not by whether there are any; the order
  ;; by the time alone; no identifier at the end, which only the run without the index showed
  (dolist (index? '(t nil))
    (with-deletion-database (connection)
      ;; the order is the statement's: the index has the identifiers in order already, and hides it
      (unless index? (execute! connection "DROP INDEX deletion_operations_due"))
      (leased-add-six! connection)
      (let ((expected (mapcar #'leased-uuid '(5 3 4 2 1 6))))
        (is equal expected
            (mapcar (lambda (id)
                      (prog1 (leased-claim! connection +store-now+)
                        ;; the next claim finds nothing held
                        (execute! connection
                                  "UPDATE deletion_operations SET state = 'blocked', reason = 'x', lease_token = NULL, lease_expires_at_ms = NULL, lease_generation = NULL WHERE id = ?"
                                  id)))
                    expected))))))

(define-test one-lease-of-a-process-at-a-time
  ;; "The worker holds at most one lease at a time." WATCHED: no look at the others; the lease of an
  ;; earlier process counted
  (dolist (row (list (list "generation-1" (1+ +store-now+) nil)
                     ;; at its expiry it is over, though nobody has recovered it
                     (list "generation-1" +store-now+ t)
                     (list "generation-0" (1+ +store-now+) t)))
    (destructuring-bind (generation expires-at claimed?) row
      (with-deletion-database (connection)
        (deletion-add! connection)
        (deletion-lease! connection :generation generation :expires-at expires-at)
        (let ((waiting (leased-another! connection 1)))
          (is equal (and claimed? waiting) (leased-claim! connection +store-now+ :token "another")
              "~S" row))))))

(define-test of-two-claims-at-once-one-has-the-operation
  ;; The second begins while the first has chosen and not yet written. It waits for the write lock and then
  ;; finds the operation leased. It is of another process, so that the rule of one lease does not help it.
  ;; WATCHED: a claim that selects what is leased too and passes over the outcome of the library
  (with-database (path)
    (with-connection (first path)
      (store-account! first :state "deletion-pending")
      (deletion-add! first)
      (let* ((begun (sb-thread:make-semaphore))
             (rival nil)
             (claimed
               (leased-claim!
                first +store-now+
                :claims-open?
                (lambda ()
                  (setf rival
                        (sb-thread:make-thread
                         (lambda ()
                           (with-connection (second path)
                             (sb-thread:signal-semaphore begun)
                             ;; kept out for good is as good as having found nothing
                             (handler-case (leased-claim! second +store-now+ :token "another"
                                                                             :generation "generation-2")
                               (database-busy () nil))))))
                  (true (sb-thread:wait-on-semaphore begun :timeout 60))
                  t))))
        (is equal +deletion-id+ claimed)
        (is eq nil (sb-thread:join-thread rival :timeout 60))
        (is equal (list +deletion-token+ (+ +store-now+ +leased-life+) "generation-1")
            (leased-lease first))
        (is = 1 (second (deletion-row first)))))))

;;; DEL-03 and DEL-05

(define-test an-acknowledgement-is-recorded-once-and-renews-the-lease
  ;; DEL-03, and the same step twice. WATCHED: the time of the first one overwritten; no renewal; the
  ;; process recoveries left; every participant acknowledged
  (with-deletion-database (connection)
    (deletion-add! connection :process-recoveries 2
                              :participants '(("archives" "unacknowledged" 4) "reader"))
    (deletion-lease! connection)
    (let ((first-time (+ +store-now+ 1000))
          (second-time (+ +store-now+ 2000))
          (expected '(("reader" "unacknowledged" 0 nil))))
      (push (list "archives" "acknowledged" 4 first-time) expected)
      (dolist (now (list first-time second-time))
        (is eq :checkpointed (leased-acknowledge! connection now))
        (is equal expected (deletion-participant-rows connection))
        (is equal (list "leased" 1 0 0 nil nil +deletion-token+ nil) (deletion-row connection))
        (is equal (list +deletion-token+ (+ now +leased-life+) "generation-1")
            (leased-lease connection)))
      ;; what has confirmed does not become not_in_build
      (is eq :checkpointed (leased-not-in-build! connection second-time))
      (is equal expected (deletion-participant-rows connection)))))

(define-test a-participant-that-the-build-lacks-is-recorded-once-without-a-renewal
  ;; DEL-05, and the same step twice. WATCHED: a renewal; the time of the first one overwritten; the
  ;; process recoveries left
  (with-deletion-database (connection)
    (deletion-add! connection :process-recoveries 2 :finalization-failures 1)
    (deletion-lease! connection)
    (dolist (now (list (+ +store-now+ 1000) (+ +store-now+ 2000)))
      (is eq :checkpointed (leased-not-in-build! connection now))
      (is equal (list (list "archives" "not_in_build" 0 (+ +store-now+ 1000))
                      '("reader" "unacknowledged" 0 nil))
          (deletion-participant-rows connection))
      (is equal (list "leased" 1 1 0 nil nil +deletion-token+ nil) (deletion-row connection))
      (is equal (list +deletion-token+ (+ +store-now+ +leased-life+) "generation-1")
          (leased-lease connection)))))

(define-test a-participant-that-the-operation-does-not-have-settles-nothing
  ;; DEL-03, "participant belongs to the snapshot". WATCHED: the participant not looked for, and the
  ;; step a success
  (with-deletion-database (connection)
    (deletion-add! connection)
    (deletion-lease! connection)
    (let ((before (leased-tables connection)))
      (fail (leased-acknowledge! connection +store-now+ :participant "weather") 'type-error)
      (fail (leased-not-in-build! connection +store-now+ :participant "weather") 'type-error)
      (is equal before (leased-tables connection)))))

;;; DEL-04 and DEL-10

(define-test a-failure-is-retried-after-its-pause-and-blocks-at-the-limit
  ;; DEL-04, DEL-10. WATCHED: the finalization's count raised too; the process recoveries left; the
  ;; attempt given back
  (dolist (row '((0 "retry" 60) (1 "retry" 120) (8 "retry" 3600) (9 "blocked" nil) (20 "blocked" nil)))
    (destructuring-bind (failures state pause) row
      (with-deletion-database (connection)
        (deletion-add! connection :process-recoveries 1 :finalization-failures 3
                                  :participants `(("archives" "acknowledged" 2 5)
                                                  ("gone" "unacknowledged" 1)
                                                  ("reader" "unacknowledged" ,failures)))
        (deletion-lease! connection)
        (is equal (list (if pause :retry :blocked) "reader")
            (leased-fail! connection (+ 7 +store-now+)))
        (is equal (list state 1 3 0 (and pause (+ 7 +store-now+ (* 1000 pause)))
                        "database_unavailable" nil nil)
            (deletion-row connection))
        (is equal `(("archives" "acknowledged" 2 5) ("gone" "unacknowledged" 1 nil)
                    ("reader" "unacknowledged" ,(1+ failures) nil))
            (deletion-participant-rows connection))
        ;; the same step again: the lease is over, and nothing is counted twice
        (is equal '(:stale-lease nil) (leased-fail! connection (+ 7 +store-now+)))
        (is = (1+ failures) (third (third (deletion-participant-rows connection))))))))

(define-test a-failure-with-nobody-left-to-call-is-the-finalization-s
  ;; ADR 0012, "What a failure is charged to"; AC 26, 27. WATCHED: one that is not in the build
  ;; charged; the finalization's count not raised
  (dolist (row '((0 :retry "retry") (9 :blocked "blocked")))
    (destructuring-bind (failures outcome state) row
      (with-deletion-database (connection)
        (let ((participants '(("archives" "acknowledged" 2 5) ("gone" "unacknowledged" 1 nil)
                              ("reader" "not_in_build" 3 6))))
          (deletion-add! connection :finalization-failures failures :participants participants)
          (deletion-lease! connection)
          (is equal (list outcome nil) (leased-fail! connection +store-now+))
          (is equal (list state (1+ failures))
              (list (first (deletion-row connection)) (third (deletion-row connection))))
          (is equal participants (deletion-participant-rows connection)))))))

(define-test the-reason-of-a-failure-is-a-word
  ;; WATCHED: any reason taken: an error's report would be shown to an administrator
  (with-deletion-database (connection)
    (deletion-add! connection)
    (deletion-lease! connection)
    (let ((before (leased-tables connection)))
      (dolist (reason (list "Cannot open /srv/archives.db" "" nil :busy))
        (fail (with-write-transaction (connection)
                (fail-deletion! connection (deletion-test-policy)
                                :operation +deletion-id+ :build +deletion-build+ :reason reason
                                :token +deletion-token+ :now +store-now+))
              'type-error))
      (is equal before (leased-tables connection)))))

;;; DEL-09

(define-test a-release-costs-nothing-and-is-due-at-once
  ;; DEL-09; ADR 0012 AC 24. WATCHED: the attempt given back; the process recoveries set to 0
  (with-deletion-database (connection)
    (let ((participants '(("archives" "acknowledged" 2 5) ("reader" "unacknowledged" 3 nil))))
      (deletion-add! connection :attempts 6 :finalization-failures 1 :process-recoveries 2
                                :participants participants)
      (deletion-lease! connection)
      (is eq :released (leased-release! connection (+ 9 +store-now+)))
      (is equal (list "retry" 7 1 2 (+ 9 +store-now+) nil nil nil) (deletion-row connection))
      (is equal participants (deletion-participant-rows connection))
      (is eq :stale-lease (leased-release! connection (+ 9 +store-now+)))
      (is equal +deletion-id+ (leased-claim! connection (+ 9 +store-now+) :token "another"
                                                                          :generation "generation-2")))))

;;; The fence

(define-test no-step-of-a-holder-writes-once-its-lease-has-ended
  ;; ADR 0012 AC 21; decision 31. The clock moves past the lease between the claim and the write, or
  ;; another has the operation. WATCHED: the time left out; the token left out
  (let ((steps (list (cons "acknowledge" #'leased-acknowledge!)
                     (cons "not in build" #'leased-not-in-build!)
                     (cons "fail" (lambda (&rest arguments)
                                    (first (apply #'leased-fail! arguments))))
                     (cons "release" #'leased-release!)))
        (expiry (+ +store-now+ +leased-life+)))
    (dolist (step steps)
      (destructuring-bind (name . function) step
        (with-deletion-database (connection)
          (deletion-add! connection)
          (flet ((is-stale (now token)
                   (let ((before (leased-tables connection)))
                     (is eq :stale-lease (funcall function connection now :token token) "~A" name)
                     (is equal before (leased-tables connection) "~A" name))))
            ;; not leased at all
            (is-stale +store-now+ +deletion-token+)
            (leased-claim! connection +store-now+)
            (is-stale +store-now+ "another")
            (is-stale expiry +deletion-token+)
            (is-stale (+ expiry 86400000) +deletion-token+)
            ;; recovered by another process and claimed again: the late holder changes nothing of it
            (leased-recover! connection expiry :generation "generation-2")
            (is-stale expiry +deletion-token+)
            (leased-claim! connection expiry :token "another" :generation "generation-2")
            (is-stale expiry +deletion-token+)
            ;; the last millisecond of a lease is the holder's
            (false (eq :stale-lease (funcall function connection (+ expiry +leased-life+ -1)
                                             :token "another")))))))
    ;; what is blocked or completed has no lease, is never due, and no step or recovery changes it
    (dolist (state '("blocked" "completed"))
      (with-deletion-database (connection)
        (deletion-add! connection :state state)
        (let ((before (leased-tables connection))
              (late (* 2 +store-now+)))
          (dolist (step steps)
            (is eq :stale-lease (funcall (cdr step) connection +store-now+) "~A ~A" state (car step)))
          (is eq nil (leased-claim! connection late))
          (is equal '() (leased-recover! connection late :generation "generation-2"))
          (is equal before (leased-tables connection) "~A" state)))))
  ;; an operation that is not there has no lease
  (with-deletion-database (connection)
    (is eq :stale-lease (leased-acknowledge! connection +store-now+))
    (is eq :stale-lease (leased-release! connection +store-now+))
    (is equal '(:stale-lease nil) (leased-fail! connection +store-now+))))

;;; DEL-07

(define-test a-recovery-is-free-up-to-its-limit-and-then-charged
  ;; ADR 0012 AC 22, 23, 26; ADR 0007 AC 26. Every lease expires while nobody runs, and each is found by the
  ;; next process. WATCHED: no bound; the recoveries set to 0 by a charged one; the attempts given
  ;; back; a charged retry without its reason
  (with-deletion-database (connection)
    (deletion-add! connection)
    (let ((policy (deletion-test-policy :limit 2)))
      (dolist (row '((1 (:free nil) "retry" 1 0 nil) (2 (:free nil) "retry" 2 0 nil)
                     (3 (:charged-retry "archives") "retry" 2 1 "lease_expired")
                     (4 (:charged-terminal "archives") "blocked" 2 2 "lease_expired")))
        (destructuring-bind (process outcome state recoveries failures reason) row
          ;; an hour and a half for each, so that what waits is due and what is leased has expired
          (let* ((claimed (+ +store-now+ (* process 5400000)))
                 (found (+ claimed +leased-life+ 7000))
                 (due (case (first outcome) (:free found) (:charged-retry (+ found 60000)))))
            (is equal +deletion-id+
                (leased-claim! connection claimed :generation (format nil "process-~D" process)))
            (is equal (list (cons +deletion-id+ outcome))
                (leased-recover! connection found :generation (format nil "process-~D" (1+ process))
                                                  :policy policy))
            (is equal (list state process 0 recoveries due reason nil nil) (deletion-row connection))
            (is equal `(("archives" "unacknowledged" ,failures nil)
                        ("reader" "unacknowledged" 0 nil))
                (deletion-participant-rows connection)))))
      (is eq nil (leased-claim! connection (* 2 +store-now+))))))

(define-test an-expiry-with-only-the-finalization-left-is-charged-to-it
  ;; ADR 0012 AC 26, 27; DEL-07, "The count charged". WATCHED: no count raised when nobody is left
  (dolist (row '((0 :charged-retry "retry") (9 :charged-terminal "blocked")))
    (destructuring-bind (failures outcome state) row
      (with-deletion-database (connection)
        (let ((participants '(("archives" "acknowledged" 0 5) ("gone" "unacknowledged" 0 nil)
                              ("reader" "not_in_build" 0 6))))
          (deletion-add! connection :finalization-failures failures :participants participants)
          (deletion-lease! connection :expires-at +store-now+)
          (is equal (list (list +deletion-id+ outcome nil)) (leased-recover! connection +store-now+))
          (is equal (list state (1+ failures))
              (list (first (deletion-row connection)) (third (deletion-row connection))))
          (is equal participants (deletion-participant-rows connection)))))))

(define-test every-expired-lease-is-recovered-and-no-other
  ;; WATCHED: the first one alone
  (with-deletion-database (connection)
    (deletion-add! connection)
    (let ((ids (cons +deletion-id+
                     (mapcar (lambda (number) (leased-another! connection number)) '(1 2)))))
      (mapc (lambda (id expires-at)
              (deletion-lease! connection :id id :token id :generation "generation-0"
                                          :expires-at expires-at))
            ids (list (- +store-now+ 1) (1+ +store-now+) (- +store-now+ 2)))
      (is equal (list (list (third ids) :free nil) (list (first ids) :free nil))
          (leased-recover! connection +store-now+))
      (is equal "leased" (first (deletion-row connection (second ids)))))))

(define-test a-look-that-finds-nothing-expired-takes-no-write-lock
  ;; Both workers look every second or so. WATCHED: a write transaction begun before the read:
  ;; DATABASE-BUSY
  (with-database (path)
    (with-connection (writer path)
      (with-connection (connection path :probe)
        (konbini.lib.sqlite:set-connection-busy-timeout! connection 1)
        (with-write-transaction (writer)
          (execute! writer "UPDATE accounts SET revision = revision")
          (is equal '() (leased-recover! connection +store-now+)))))))

(defun leased-call-before-write (rival function)
  "FUNCTION, with RIVAL called once just before the first write transaction that FUNCTION begins."
  (let ((rival rival))
    (sb-int:encapsulate 'konbini.lib.sqlite:call-with-write-transaction 'leased-rival
                        (lambda (next &rest arguments)
                          (when rival (funcall (shiftf rival nil)))
                          (apply next arguments)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'leased-rival))))

(define-test a-recovery-that-comes-too-late-changes-nothing
  ;; The other acts between the read of the expired leases and the write. AC 28: two runners count one
  ;; recovery. WATCHED: the token that was read not compared; the expiry not compared
  (let ((expiry (+ +store-now+ +leased-life+)))
    (dolist (rival (list
                    ;; the other runner
                    (lambda (connection)
                      (is equal '((:free nil))
                          (mapcar #'rest (leased-recover! connection expiry
                                                          :generation "generation-2"))))
                    ;; it, and its worker's claim, whose lease has ended as well for this late clock
                    (lambda (connection)
                      (leased-recover! connection expiry :generation "generation-2")
                      (execute! connection "UPDATE deletion_operations SET state = 'leased', next_due_ms = NULL, lease_token = 'another', lease_expires_at_ms = ?, lease_generation = 'generation-2'"
                                expiry))
                    ;; the holder's acknowledgement in the last millisecond
                    (lambda (connection)
                      (is eq :checkpointed (leased-acknowledge! connection (1- expiry))))
                    ;; the same by a clock an hour back: the lease has its token still, and this clock
                    ;; finds it over. It is left for the next look
                    (lambda (connection)
                      (is eq :checkpointed
                          (leased-acknowledge! connection (- +store-now+ 3600000))))
                    (lambda (connection)
                      (is eq :released (leased-release! connection (1- expiry))))))
      (with-database (path)
        (with-connection (first path)
          (with-connection (second path)
            (store-account! first :state "deletion-pending")
            (deletion-add! first)
            (leased-claim! first +store-now+)
            (let ((after nil))
              (is equal '()
                  (leased-call-before-write
                   (lambda ()
                     (funcall rival second)
                     (setf after (leased-tables second)))
                   (lambda () (leased-recover! first expiry :generation "generation-2"))))
              (true after)
              (is equal after (leased-tables first)))))))))

(define-test a-write-is-conditional-on-the-lease-that-was-read
  ;; The transaction keeps a rival out, so the condition of the write is a second guard. Here the row is
  ;; changed inside the transaction, after the library has decided. WATCHED: the token left out of
  ;; the WHERE; the expiry left out
  (dolist (row (list (list 'konbini.lib.leases:checkpoint :stale-lease
                           (lambda (connection) (leased-acknowledge! connection +store-now+)))
                     (list 'konbini.lib.leases:checkpoint :stale-lease
                           (lambda (connection) (leased-not-in-build! connection +store-now+)))
                     (list 'konbini.lib.leases:fail '(:stale-lease nil)
                           (lambda (connection) (leased-fail! connection +store-now+)))
                     (list 'konbini.lib.leases:release :stale-lease
                           (lambda (connection) (leased-release! connection +store-now+)))
                     (list 'konbini.lib.leases:recover '()
                           (lambda (connection)
                             (leased-recover! connection (+ +store-now+ +leased-life+))))))
    (destructuring-bind (name expected function) row
      (dolist (change '("lease_token = 'another'" "lease_expires_at_ms = lease_expires_at_ms + 1"))
        (with-deletion-database (connection)
          (deletion-add! connection)
          (deletion-lease! connection)
          (let ((after nil))
            (sb-int:encapsulate name 'leased-change
                                (lambda (next &rest arguments)
                                  (multiple-value-prog1 (apply next arguments)
                                    (execute! connection
                                              (format nil "UPDATE deletion_operations SET ~A" change))
                                    (setf after (leased-tables connection)))))
            (unwind-protect (is equal expected (funcall function connection) "~A ~A" name change)
              (sb-int:unencapsulate name 'leased-change))
            (true after)
            (is equal after (leased-tables connection) "~A ~A" name change)))))))

;;; The clock

(define-test a-clock-that-is-set-back-neither-ends-a-lease-nor-keeps-it-for-ever
  ;; 55 minutes back, in the middle of a lease of five: its end is then an hour ahead and no more, which
  ;; is still waited for (MD-LIF-128). WATCHED: a renewal that keeps the later of the two expiries
  (let ((back (- +store-now+ 3300000))
        (expiry (+ +store-now+ +leased-life+)))
    ;; nobody steals it, and its holder works on. Its next step brings the expiry down to the new clock
    (with-deletion-database (connection)
      (deletion-add! connection)
      (leased-claim! connection +store-now+)
      (is equal '() (leased-recover! connection back :generation "generation-2"))
      (is eq nil (leased-claim! connection back :token "another"))
      (is eq :checkpointed (leased-acknowledge! connection back))
      (is equal (+ back +leased-life+) (second (leased-lease connection)))
      (is equal (list (list +deletion-id+ :free nil))
          (leased-recover! connection (+ back +leased-life+) :generation "generation-2")))
    ;; the lease of a process that is dead ends when the clock comes to its time again: late by the step
    (with-deletion-database (connection)
      (deletion-add! connection)
      (leased-claim! connection +store-now+)
      (is equal '() (leased-recover! connection (1- expiry) :generation "generation-2"))
      (is equal (list (list +deletion-id+ :free nil))
          (leased-recover! connection expiry :generation "generation-2")))
    ;; a retry comes late by the step too, and it comes
    (with-deletion-database (connection)
      (deletion-add! connection)
      (leased-claim! connection +store-now+)
      (leased-fail! connection +store-now+)
      (is eq nil (leased-claim! connection back :token "another"))
      (is equal +deletion-id+ (leased-claim! connection (+ +store-now+ 60000) :token "another")))))

(define-test a-clock-that-is-set-forward-ends-a-lease-once-and-its-holder-writes-no-more
  ;; WATCHED: every expiry free
  (with-deletion-database (connection)
    (let ((forward (+ +store-now+ 3600000)))
      (deletion-add! connection)
      (leased-claim! connection +store-now+)
      (is equal (list (list +deletion-id+ :charged-retry "archives"))
          (leased-recover! connection forward))
      (is equal '() (leased-recover! connection forward))
      (is eq :stale-lease (leased-acknowledge! connection forward))
      ;; and set right again the late answer is still of a lease that is gone
      (is eq :stale-lease (leased-acknowledge! connection (1+ +store-now+)))
      (is equal "unacknowledged" (second (first (deletion-participant-rows connection)))))))

;;; A crash, a failure of the storage, and what the steps refuse

(define-test a-step-that-cannot-write-all-writes-nothing
  ;; Each has two writes at least. The caller's transaction is rolled back when the last one fails.
  ;; WATCHED: the error of the second write swallowed
  (flet ((call-failing (text function)
           ;; the statement with TEXT in it fails
           (sb-int:encapsulate 'execute! 'leased-failpoint
                               (lambda (next connection statement &rest parameters)
                                 (when (search text statement)
                                   (error 'database-statement-failed :code 10))
                                 (apply next connection statement parameters)))
           (unwind-protect (funcall function)
             (sb-int:unencapsulate 'execute! 'leased-failpoint))))
    (with-deletion-database (connection)
      (deletion-add! connection :participants '("archives"))
      (let ((waiting (leased-tables connection)))
        (fail (call-failing "INSERT INTO deletion_participants"
                            (lambda () (leased-claim! connection +store-now+)))
              'database-statement-failed)
        (is equal waiting (leased-tables connection)))
      (leased-claim! connection +store-now+)
      (let ((leased (leased-tables connection)))
        (dolist (step (list (lambda () (leased-acknowledge! connection (1+ +store-now+)))
                            (lambda () (leased-not-in-build! connection (1+ +store-now+)))
                            (lambda () (leased-fail! connection (1+ +store-now+)))
                            (lambda ()
                              (leased-recover! connection (+ +store-now+ +leased-life+)))))
          (fail (call-failing "UPDATE deletion_participants" step) 'database-statement-failed)
          (is equal leased (leased-tables connection)))))))

(define-test a-step-outside-its-transaction-is-refused-and-no-condition-holds-the-token
  ;; WATCHED: CHECK-TYPE on the token; no look at the transaction; a recovery inside one
  (with-deletion-database (connection)
    (deletion-add! connection)
    (deletion-lease! connection)
    (let ((policy (deletion-test-policy))
          (secret "canary~~~lease-token~~~")
          (before (leased-tables connection)))
      (labels ((refused (function)
                 (let ((condition (handler-case (progn (funcall function) nil)
                                    (type-error (condition) condition))))
                   (true condition)
                   (when condition
                     (false (search secret (princ-to-string condition)))
                     (is eq :redacted (type-error-datum condition)))))
               (holder (step &rest arguments)
                 ;; a step of the holder, with ARGUMENTS before the usual ones
                 (lambda ()
                   (apply step connection policy
                          (append arguments (list :operation +deletion-id+ :token secret
                                                  :now +store-now+)))))
               (inside (function)
                 (lambda () (with-write-transaction (connection) (funcall function))))
               (claim (&rest arguments)
                 (lambda ()
                   (apply #'claim-deletion! connection policy
                          (append arguments
                                  (list :build '() :token secret :generation "generation-1"
                                        :now +store-now+ :claims-open? (constantly t)))))))
        ;; in no transaction
        (mapc #'refused (list (holder #'acknowledge-participant! :participant "archives")
                              (holder #'record-not-in-build! :participant "archives")
                              (holder #'fail-deletion! :build '() :reason "x")
                              (holder #'release-deletion!)
                              (claim)))
        ;; in one, with something else in an argument's place
        (mapc (lambda (function) (refused (inside function)))
              (list (holder #'release-deletion! :token (list secret))
                    (holder #'release-deletion! :token "")
                    (holder #'release-deletion! :operation secret)
                    (holder #'release-deletion! :now secret)
                    (holder #'acknowledge-participant! :participant (list secret))
                    (holder #'fail-deletion! :build secret :reason "x")
                    (holder #'fail-deletion! :build '() :reason secret)
                    (claim :token (list secret))
                    (claim :generation nil)
                    (claim :build secret)
                    (claim :claims-open? secret)))
        ;; the recovery has transactions of its own
        (refused (inside (lambda () (leased-recover! connection +store-now+))))
        (refused (lambda () (leased-recover! connection secret)))
        (refused (lambda () (leased-recover! connection +store-now+ :build secret)))
        (refused (lambda () (leased-recover! connection +store-now+ :generation ""))))
      (is equal before (leased-tables connection)))))

;;; Any history of one operation, against the table of the state model
;;;
;;; The reference is written from the model's text ("Deletion transition rules" and "State and event
;;; matrix") and calls nothing of the product or of the library. Limit 3, one free recovery, a pause of
;;; 60 s that doubles, a lease of 300 s. An operation is a property list of these.

(defun reference-operation ()
  (list :state "pending" :attempts 0 :finalization 0 :recoveries 0 :due 0 :reason nil :token nil
        :expires nil :generation nil
        :participants '(("archives" "unacknowledged" 0) ("reader" "unacknowledged" 0))))

(defun reference-with (operation &rest changes)
  (append changes operation))

(defun reference-target (operation build)
  "The first participant that is unacknowledged and in BUILD."
  (first (find-if (lambda (row) (and (string= "unacknowledged" (second row))
                                     (member (first row) build :test #'string=)))
                  (getf operation :participants))))

(defun reference-set (operation id status failures)
  "The participants of OPERATION with ID as STATUS and with FAILURES."
  (mapcar (lambda (row) (if (string= id (first row)) (list id status failures) row))
          (getf operation :participants)))

(defun reference-row (operation id)
  (find id (getf operation :participants) :key #'first :test #'string=))

(defun reference-left (operation state due reason)
  "OPERATION once its lease is over."
  (reference-with operation :state state :due due :reason reason :token nil :expires nil
                            :generation nil))

(defun reference-charge (operation build now reason)
  "DEL-04 and DEL-10, and the charged cases of DEL-07."
  (let* ((target (reference-target operation build))
         (row (and target (reference-row operation target)))
         (count (1+ (if row (third row) (getf operation :finalization))))
         (charged (if row
                      (reference-with operation
                                      :participants (reference-set operation target "unacknowledged"
                                                                   count))
                      (reference-with operation :finalization count))))
    (if (>= count 3)
        (reference-left charged "blocked" nil reason)
        (reference-left charged "retry" (+ now (* 60000 (expt 2 (1- count)))) reason))))

(defun reference-passed? (instant now)
  "An instant more than an hour ahead is of a wrong clock, and counts as passed (MD-LIF-128)."
  (or (<= instant now) (< 3600000 (- instant now))))

(defun reference-claim (operation build generation token now)
  "DEL-02."
  (if (and (member (getf operation :state) '("pending" "retry") :test #'string=)
           (reference-passed? (getf operation :due) now))
      (let ((rows (append (mapcar (lambda (row)
                                    (if (and (string= "not_in_build" (second row))
                                             (member (first row) build :test #'string=))
                                        (list (first row) "unacknowledged" (third row))
                                        row))
                                  (getf operation :participants))
                          (mapcar (lambda (id) (list id "unacknowledged" 0))
                                  (remove-if (lambda (id) (reference-row operation id)) build)))))
        (reference-with operation :state "leased" :attempts (1+ (getf operation :attempts)) :due nil
                                  :reason nil :token token :expires (+ now 300000)
                                  :generation generation
                                  :participants (sort (copy-list rows) #'string< :key #'first)))
      operation))

(defun reference-recover (operation build generation now)
  "DEL-07."
  (cond ((not (and (getf operation :expires) (reference-passed? (getf operation :expires) now)))
         operation)
        ((and (string/= generation (getf operation :generation))
              (< (getf operation :recoveries) 1))
         (reference-with (reference-left operation "retry" now nil)
                         :recoveries (1+ (getf operation :recoveries))))
        (t (reference-charge operation build now "lease_expired"))))

(defun reference-settle (operation id status now)
  "DEL-03 and DEL-05."
  (let ((row (reference-row operation id))
        (settled (reference-with operation :recoveries 0)))
    (cond ((string= "acknowledged" status)
           (reference-with settled :expires (+ now 300000)
                                   :participants (reference-set operation id status (third row))))
          ((string= "unacknowledged" (second row))
           (reference-with settled :participants (reference-set operation id status (third row))))
          (t settled))))

(defun reference-step (operation command build generation token now)
  "OPERATION after COMMAND at NOW. TOKEN is the one that the holder presents, or the new one of a claim."
  (destructuring-bind (name &optional detail) command
    (ecase name
      (:claim (reference-claim operation build generation token now))
      (:recover (reference-recover operation build generation now))
      ((:acknowledge :not-in-build :fail :release)
       (if (and (getf operation :expires)
                (string= token (getf operation :token))
                (< now (getf operation :expires)))
           (ecase name
             (:acknowledge (reference-settle operation detail "acknowledged" now))
             (:not-in-build (reference-settle operation detail "not_in_build" now))
             (:fail (reference-with (reference-charge operation build now "database_unavailable")
                                    :recoveries 0))
             (:release (reference-left operation "retry" now nil)))
           operation)))))

(defun reference-projection (operation)
  (append (mapcar (lambda (name) (getf operation name))
                  '(:state :attempts :finalization :recoveries :due :reason :token :expires
                    :generation))
          (list (getf operation :participants))))

(defun leased-projection (connection)
  "The same of what is stored."
  (append (first (query-rows connection
                             "SELECT state, attempts, finalization_failures, process_recoveries, next_due_ms, reason, lease_token, lease_expires_at_ms, lease_generation FROM deletion_operations"))
          (list (mapcar (lambda (row) (subseq row 0 3)) (deletion-participant-rows connection)))))

(defun leased-perform! (connection command build generation token now)
  "COMMAND by the steps of src/deletion-leases.lisp."
  (let ((policy (deletion-test-policy :limit 3 :free-recovery-limit 1)))
    (destructuring-bind (name &optional detail) command
      (ecase name
        (:claim (leased-claim! connection now :token token :generation generation :build build))
        (:recover (leased-recover! connection now :generation generation :build build :policy policy))
        (:acknowledge (leased-acknowledge! connection now :participant detail :token token))
        (:not-in-build (leased-not-in-build! connection now :participant detail :token token))
        (:fail (leased-fail! connection now :build build :token token :policy policy))
        (:release (leased-release! connection now :token token))))))

(defun leased-draw-history (source)
  "At most 24 commands, each (COMMAND BUILD GENERATION CURRENT? STEP): CURRENT? whether the token that was
given last is presented, and STEP how far the clock moves first, in milliseconds, also back."
  (let ((command (lambda ()
                   (list (draw-weighted source '((6 . (:claim)) (3 . (:recover)) (3 . (:fail))
                                                 (1 . (:release)) (1 . (:acknowledge "archives"))
                                                 (1 . (:acknowledge "reader"))
                                                 (1 . (:not-in-build "reader"))))
                         (draw-weighted source '((6 . ("archives" "reader")) (1 . ("archives"))
                                                 (1 . ()) (1 . ("archives" "reader" "weather"))))
                         (draw-choice source '("generation-1" "generation-2"))
                         (plusp (draw-below source 6))
                         (draw-weighted source '((5 . 0) (2 . 60000) (2 . 240000) (4 . 300000)
                                                 (1 . -100000) (2 . -3600000)))))))
    (mapcar (lambda (index) (declare (ignore index)) (funcall command))
            (alexandria:iota (1+ (draw-below source 24))))))

(defun leased-replay (connection history states)
  "True when the store and the reference agree after each command of HISTORY. Each state that was seen is
put into STATES."
  (execute! connection "DELETE FROM deletion_participants")
  (execute! connection "DELETE FROM deletion_operations")
  (deletion-add! connection)
  (nlet next ((left history)
              (operation (reference-with (reference-operation) :due +store-now+))
              (now +store-now+)
              (number 1))
    (setf (gethash (getf operation :state) states) t)
    (cond ((not (equal (reference-projection operation) (leased-projection connection))) nil)
          ((endp left) t)
          (t (destructuring-bind (command build generation current? step) (first left)
               (let* ((now (+ now step))
                      (claim? (eq :claim (first command)))
                      (token (cond (claim? (format nil "token-~D" number))
                                   (current? (format nil "token-~D" (1- number)))
                                   (t "token-0"))))
                 (leased-perform! connection command build generation token now)
                 (let ((after (reference-step operation command build generation token now)))
                   (next (rest left) after now
                         (if (and claim? (not (eq after operation))) (1+ number) number)))))))))

(define-test any-history-of-the-lease-follows-the-table-of-the-state-model
  ;; WATCHED: every expiry free; no bound; the process recoveries left by a failure; a participant
  ;; that the build lacks charged; a renewal that keeps the later of the two expiries
  (with-deletion-database (connection)
    (let ((states (make-hash-table :test 'equal)))
      (true (check-property "a history of the lease of a deletion" #'leased-draw-history
                            (lambda (history) (leased-replay connection history states))
                            :cases 120))
      ;; or the histories would show nothing
      (is equal '("blocked" "leased" "pending" "retry")
          (sort (alexandria:hash-table-keys states) #'string<)))))
