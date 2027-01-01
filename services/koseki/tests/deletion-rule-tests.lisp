(in-package #:konbini.service.koseki.tests)

;;;; The pure decisions of a deletion (WP34 to WP37): src/deletion-rules.lisp.

(define-test a-bare-success-of-a-participant-is-no-confirmation
  ;; ADR 0012; the owner's answer 15A; AC 32 on a receipt of an earlier operation.
  ;; WATCHED: a :PURGED without a receipt taken for a confirmation
  (flet ((judged (&rest answer) (judge-purge-answer answer +store-subject+)))
    (is equal '(:failed "receipt_invalid") (judged :purged))
    (is equal '(:failed "receipt_invalid")
        (judged :already-purged (cons +store-other-subject+ +deletion-id+)))
    (is equal '(:acknowledged) (judged :purged (cons +store-subject+ +deletion-id+)))
    (is equal '(:acknowledged) (judged :already-purged (cons +store-subject+ +store-event-id+)))
    (is equal '(:acknowledged) (judged :acknowledged-no-data))))

(define-test the-guard-of-a-finalization-compares-identifiers-and-never-counts
  ;; FL-KOS-DEL-01. Two that are settled and two of the build, and yet reader has not confirmed.
  ;; WATCHED: the number of the settled compared with the length of the build
  (flet ((settled (id) (make-deletion-participant :id id :status :acknowledged :settled-at 1)))
    (false (finalization-permitted? (list (settled "archives") (settled "gone")) +deletion-build+))
    (true (finalization-permitted? (list (settled "archives") (settled "reader")) +deletion-build+))))

(define-test an-operation-prints-its-identifier-and-not-the-token-of-its-lease
  ;; WATCHED: the default printer
  (let ((operation (make-deletion-operation :id +deletion-id+ :state :leased
                                            :lease-token +deletion-token+)))
    (dolist (text (list (format nil "~S" operation) (format nil "~A" operation)
                        (with-output-to-string (out) (describe operation out))))
      (true (search +deletion-id+ text))
      (false (search +deletion-token+ text)))))

;;; The rest of the rules. Helpers are prefixed RULE-.

(defun rule-participant (id &optional (status :unacknowledged) (failures 0))
  "A participant, settled at 7 unless it is unacknowledged."
  (make-deletion-participant :id id :status status :failures failures
                             :settled-at (and (not (eq :unacknowledged status)) 7)))

(defun rule-slots (participants)
  "Each of PARTICIPANTS as (ID STATUS FAILURES SETTLED-AT)."
  (mapcar (lambda (participant)
            (list (deletion-participant-id participant) (deletion-participant-status participant)
                  (deletion-participant-failures participant)
                  (deletion-participant-settled-at participant)))
          participants))

(define-test any-other-answer-of-a-participant-is-a-failure-with-a-safe-reason
  ;; DEL-04, DEL-05; a reason goes into the table and the log, so it is an event code or none
  ;; WATCHED: the reason of :UNAVAILABLE passed on as it came
  (dolist (row (list '((:failed "database_unavailable") :unavailable "database_unavailable")
                     '((:failed "participant_error") :unavailable "Cannot open /srv/archives.db")
                     '((:failed "participant_error") :unavailable)
                     '((:failed "participant_error") :unavailable :busy)
                     '((:failed "participant_error"))
                     '((:failed "participant_error") nil)
                     '((:failed "participant_error") t)
                     '((:failed "participant_error") :acknowledged)
                     '((:failed "participant_error") "purged")
                     '((:not-in-build) :not-in-build)
                     '((:not-called) :not-running)
                     (list '(:failed "receipt_invalid") :purged +store-subject+)
                     (list '(:failed "receipt_invalid") :purged (list +store-subject+))
                     (list '(:failed "receipt_invalid") :already-purged (cons nil +deletion-id+))))
    (is equal (first row) (judge-purge-answer (rest row) +store-subject+) "~S" (rest row)))
  (fail (judge-purge-answer :purged +store-subject+) 'type-error))

(define-test a-request-is-judged-by-the-first-thing-that-holds
  ;; KAC-07, KAC-10. WATCHED: the account asked for before the operation, so that a deletion which
  ;; has finished is :NOT-FOUND
  (let ((operation (make-deletion-operation :id +deletion-id+ :subject +store-subject+)))
    (flet ((judged (account operation last?)
             (judge-deletion-request :account account :operation operation
                                     :last-administrator? last?)))
      (dolist (account (list nil (store-make-account :state :deletion-pending)
                             (store-make-account)))
        (dolist (last? '(t nil))
          (is eq :existing-operation (judged account operation last?))))
      (is eq :not-found (judged nil nil t))
      (is eq :not-found (judged nil nil nil))
      (dolist (state '(:active :disabled))
        (is eq :last-admin (judged (store-make-account :state state) nil t))
        (is eq :accepted (judged (store-make-account :state state) nil nil))))
    (fail (judge-deletion-request :account nil :operation nil))
    (fail (judge-deletion-request :account nil :last-administrator? nil))
    (fail (judge-deletion-request :operation nil :last-administrator? nil))))

(define-test a-claim-adds-what-the-build-has-gained-and-takes-nothing-away
  ;; DEL-02. WATCHED: the failures of one that is back set to 0; one that the build lost dropped; an
  ;; acknowledged one asked again
  (let ((before (list (rule-participant "archives" :acknowledged 2)
                      (rule-participant "gone" :not-in-build 1)
                      (rule-participant "lost" :unacknowledged 3)
                      (rule-participant "reader" :not-in-build 4))))
    (is equal '(("archives" :acknowledged 2 7) ("gone" :not-in-build 1 7)
                ("lost" :unacknowledged 3 nil) ("reader" :unacknowledged 4 nil)
                ("weather" :unacknowledged 0 nil))
        (rule-slots (snapshot-at-claim before '("archives" "reader" "weather"))))
    (is equal (rule-slots before) (rule-slots (snapshot-at-claim before '())))
    ;; a new one takes its place in the order
    (is equal '("a" "archives" "gone" "lost" "reader")
        (mapcar #'deletion-participant-id (snapshot-at-claim before '("a"))))
    (is equal '() (snapshot-at-claim '() '()))))

(define-test a-failure-is-charged-to-the-first-unacknowledged-participant-of-the-build
  ;; ADR 0012, "What a failure is charged to"; AC 26, 27
  ;; WATCHED: one that the build does not contain charged; the first as they are given, unsorted
  (flet ((target (build &rest participants) (charge-target participants build)))
    (let ((archives (rule-participant "archives"))
          (reader (rule-participant "reader")))
      (is equal "archives" (target +deletion-build+ archives reader))
      (is equal "archives" (target +deletion-build+ reader archives))
      (is equal "reader" (target +deletion-build+ (rule-participant "archives" :acknowledged) reader))
      (is equal "reader" (target '("reader") archives reader))
      (is eq nil (target '() archives reader))
      (is eq nil (target +deletion-build+ (rule-participant "archives" :not-in-build)
                         (rule-participant "reader" :acknowledged)))
      (is eq nil (target +deletion-build+)))))

(define-test the-guard-of-a-finalization-sentence-by-sentence
  ;; ADR 0012, "Finalization guard"; AC 17, 18. WATCHED: an unacknowledged one that the build lacks
  ;; passed over; the build not looked at
  (flet ((permitted? (build &rest participants) (finalization-permitted? participants build)))
    (let ((archives (rule-participant "archives" :acknowledged)))
      (is eq t (permitted? '()))
      (is eq t (permitted? '("archives") archives))
      ;; "acknowledged and was later dropped from the build stays acknowledged"
      (is eq t (permitted? '() archives))
      (is eq t (permitted? '("archives") archives (rule-participant "reader" :not-in-build)))
      (is eq nil (permitted? '("archives") archives (rule-participant "reader")))
      (is eq nil (permitted? +deletion-build+ archives))
      (is eq nil (permitted? +deletion-build+ archives (rule-participant "reader" :not-in-build)))
      (is eq nil (permitted? '("archives"))))))

(define-test the-policy-of-the-deletions-is-that-of-the-record
  ;; ADR 0012, "Leases, retries, and blocking": the table of the keys and the cap
  ;; WATCHED: the attempts charged; a cap of 86400; a lease of 59 s taken
  (let ((policy (deletion-policy 300 60 10 2)))
    (is equal '(300 :failures 10 60 3600 2)
        (list (konbini.lib.leases:lease-policy-lease-seconds policy)
              (konbini.lib.leases:lease-policy-charging-mode policy)
              (konbini.lib.leases:lease-policy-limit policy)
              (konbini.lib.leases:lease-policy-backoff-base-seconds policy)
              (konbini.lib.leases:lease-policy-backoff-cap-seconds policy)
              (konbini.lib.leases:lease-policy-free-recovery-limit policy))))
  (true (deletion-policy 60 1 1 1))
  (true (deletion-policy 3600 3600 100 10))
  (dolist (arguments '((59 60 10 2) (3601 60 10 2) (300 0 10 2) (300 3601 10 2) (300 60 0 2)
                       (300 60 101 2) (300 60 10 0) (nil 60 10 2)))
    (fail (apply #'deletion-policy arguments) 'type-error)))

(defun rule-failed-lease (policy failures)
  "What a failure makes of a lease whose count is FAILURES: the outcome, and the pause in seconds or NIL."
  (multiple-value-bind (outcome after)
      (konbini.lib.leases:fail
       (konbini.lib.leases:make-lease :state :leased :attempt 1 :token "t" :generation "g"
                                      :expires-at-ms (1+ +store-now+) :process-recoveries 0
                                      :failure-count failures)
       policy "t" +store-now+)
    (values outcome
            (and (eq :retry outcome)
                 (/ (- (konbini.lib.leases:lease-next-due-ms after) +store-now+) 1000)))))

(define-test the-pause-after-a-failure-never-shrinks-and-is-at-most-an-hour
  ;; "The retry delay after the n-th failure of a participant is retry-base-seconds * 2^(n-1), capped at
  ;; 3600 seconds." WATCHED: a cap of 86400
  (is equal '(60 120 240 480 960 1920 3600 3600 3600 nil)
      (mapcar (lambda (failures)
                (nth-value 1 (rule-failed-lease (deletion-policy 300 60 10 2) failures)))
              (alexandria:iota 10)))
  (true (check-property
         "the pause of a deletion"
         (konbini.lib.test-support:gen-tuple (konbini.lib.test-support:gen-integer 60 3600)
                                             (konbini.lib.test-support:gen-integer 1 3600)
                                             (konbini.lib.test-support:gen-integer 1 100))
         (lambda (input)
           (destructuring-bind (lease base limit) input
             (let* ((policy (deletion-policy lease base limit 2))
                    (judged (mapcar (lambda (failures)
                                      (multiple-value-list (rule-failed-lease policy failures)))
                                    (alexandria:iota (+ 2 limit))))
                    (pauses (remove nil (mapcar #'second judged))))
               ;; retried below the limit, and blocked at it and above
               (and (equal (mapcar #'first judged)
                           (append (make-list (1- limit) :initial-element :retry)
                                   (make-list 3 :initial-element :terminal)))
                    (every (lambda (pause) (<= base pause 3600)) pauses)
                    (or (null pauses) (apply #'<= pauses)))))))))

(defun rule-draw-rows (source names)
  "Some of NAMES, each with a status and a number of failures: arguments of RULE-PARTICIPANT."
  (mapcar (lambda (name)
            (list name (draw-choice source '(:unacknowledged :acknowledged :not-in-build))
                  (draw-below source 3)))
          (remove-if (lambda (name) (declare (ignore name)) (zerop (draw-below source 3))) names)))

(define-test the-rules-of-the-participants-hold-of-any-snapshot-and-any-build
  ;; WATCHED: one charged that the build does not contain; an unacknowledged one that the build lacks
  ;; passed over by the guard; one that the build lost dropped
  (let ((names '("archives" "gone" "reader" "weather")))
    (true (check-property
           "the participants of a deletion"
           (lambda (source)
             (list (rule-draw-rows source names)
                   (remove-if (lambda (name) (declare (ignore name)) (zerop (draw-below source 2)))
                              names)))
           (lambda (input)
             (destructuring-bind (rows build) input
               (let* ((before (mapcar (lambda (row) (apply #'rule-participant row)) rows))
                      (after (snapshot-at-claim before build))
                      (target (charge-target after build))
                      (ids (mapcar #'deletion-participant-id after)))
                 (and (every #'string< ids (rest ids))
                      (subsetp (append build (mapcar #'first rows)) ids :test #'string=)
                      ;; a second claim changes nothing
                      (equal (rule-slots after) (rule-slots (snapshot-at-claim after build)))
                      (notany (lambda (participant)
                                (and (eq :not-in-build (deletion-participant-status participant))
                                     (member (deletion-participant-id participant) build
                                             :test #'string=)))
                              after)
                      (or (null target) (member target build :test #'string=))
                      ;; somebody to call in the build, or the guard holds but for those outside it
                      (if target
                          (not (finalization-permitted? after build))
                          (eq (notany (lambda (participant)
                                        (eq :unacknowledged
                                            (deletion-participant-status participant)))
                                      after)
                              (finalization-permitted? after build)))))))
           :cases 300))))
