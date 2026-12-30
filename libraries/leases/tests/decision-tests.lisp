(in-package #:konbini.lib.leases.tests)

;;;; The guard tables, each row with both charging modes. The first two tests are
;;;; the ones the package started with.

(define-test a-failure-under-a-count-above-a-lowered-limit-is-terminal
  ;; ADR 0007: "at or above", never "equal". The limit is 3.
  (dolist (attempt '(3 4 7))
    (is eq :terminal (fail (leased-of :attempt :attempt attempt) (policy-of :attempt)
                           "own" *now*))
    (is eq :charged-terminal (recover (leased-of :attempt :attempt attempt)
                                      (policy-of :attempt) (after 1) :generation "g1")))
  (dolist (stored '(2 3 7))
    (is eq :terminal (fail (leased-of :failures :failure-count stored) (policy-of :failures)
                           "own" *now*))
    (is eq :charged-terminal (recover (leased-of :failures :failure-count stored)
                                      (policy-of :failures) (after 1) :generation "g1"))))

(define-test a-recovery-at-the-free-limit-is-charged
  (both-modes (mode)
    (flet ((outcome (recoveries limit)
             (values (recover (leased-of mode :process-recoveries recoveries)
                              (policy-of mode :free-recovery-limit limit) (after 1)
                              :generation "g2"))))
      (is eq :free (outcome 1 2))
      (is eq :charged-retry (outcome 2 2))
      (is eq :charged-retry (outcome 3 2))
      ;; the key at its minimum
      (is eq :free (outcome 0 1))
      (is eq :charged-retry (outcome 1 1)))))

;;; The predicates

(define-test a-lease-is-expired-at-its-expiry
  (let ((lease (leased-of :attempt :expires-at-ms *now*)))
    (is eq nil (expired? lease (1- *now*)))
    (is eq t (expired? lease *now*))
    (is eq t (expired? lease (1+ *now*))))
  (is eq nil (expired? (waiting-of :attempt) *now*))
  (is eq nil (expired? (waiting-of :attempt :state :ended) *now*)))

(define-test a-token-is-valid-when-it-is-current-and-the-lease-is-live
  (let ((lease (leased-of :attempt :expires-at-ms *now*)))
    (is eq t (token-valid? lease "own" (1- *now*)))
    (is eq t (token-valid? lease (copy-seq "own") (1- *now*)))
    (is eq nil (token-valid? lease "own" *now*))
    (is eq nil (token-valid? lease "OWN" (1- *now*)))
    (is eq nil (token-valid? lease "other" (1- *now*))))
  (is eq nil (token-valid? (waiting-of :attempt) "own" *now*))
  (is eq nil (token-valid? (waiting-of :attempt :state :ended) "own" *now*)))

(define-test a-lease-is-held-while-it-is-live-and-of-this-generation
  (let ((lease (leased-of :attempt :expires-at-ms *now*)))
    (is eq t (held? lease (1- *now*) "g1"))
    (is eq nil (held? lease *now* "g1"))
    (is eq nil (held? lease (1- *now*) "g2")))
  (is eq nil (held? (waiting-of :attempt :generation "g1") *now* "g1")))

(define-test work-is-suspect-while-its-recoveries-are-above-zero
  (is eq nil (suspect? (waiting-of :attempt)))
  (is eq t (suspect? (waiting-of :attempt :process-recoveries 1)))
  (is eq t (suspect? (leased-of :attempt :process-recoveries 2))))

(define-test an-item-is-due-from-the-instant-it-names
  (is eq nil (due? (waiting-of :attempt :next-due-ms (1+ *now*)) *now*))
  (is eq t (due? (waiting-of :attempt :next-due-ms *now*) *now*))
  (is eq t (due? (waiting-of :attempt :next-due-ms nil) *now*))
  (is eq nil (due? (leased-of :attempt) *now*))
  (is eq nil (due? (waiting-of :attempt :state :ended) *now*)))

(define-test an-expired-lease-is-free-or-charged
  (both-modes (mode)
    (flet ((class-of-lease (lease now generation)
             (classify-expiry lease (policy-of mode) now generation)))
      (is eq :free (class-of-lease (leased-of mode) (after 1) "g2"))
      (is eq :charged (class-of-lease (leased-of mode) (after 1) "g1"))
      (is eq :charged (class-of-lease (leased-of mode :process-recoveries 2) (after 1) "g2"))
      (is eq :not-expired (class-of-lease (leased-of mode) *now* "g2"))
      (is eq :not-leased (class-of-lease (waiting-of mode) *now* "g2"))
      (is eq :not-leased (class-of-lease (waiting-of mode :state :ended) *now* "g2")))))

;;; CLAIM

(define-test a-claim-of-a-due-item-leases-it
  (both-modes (mode)
    (let ((lease (waiting-of mode :attempt 4 :next-due-ms *now* :generation "g0"
                                  :process-recoveries 1)))
      (is equal (list :claimed
                      (with-fields lease :state :leased :attempt 5 :token "new"
                                         :expires-at-ms (after 300) :generation "g1"
                                         :next-due-ms nil))
          (answer #'claim lease (policy-of mode) *now* '()
                         :token "new" :generation "g1")))))

(define-test a-claim-refuses-an-item-that-does-not-wait-or-is-not-due
  (both-modes (mode)
    (flet ((refused? (outcome lease)
             (unchanged? outcome lease #'claim lease (policy-of mode) *now* '()
                         :token "new" :generation "g1")))
      (true (refused? :not-waiting (leased-of mode)))
      (true (refused? :not-waiting (leased-of mode :expires-at-ms (after -900))))
      (true (refused? :not-waiting (waiting-of mode :state :ended)))
      (true (refused? :not-due (waiting-of mode :next-due-ms (1+ *now*)))))))

(define-test suspect-work-is-claimed-alone
  (both-modes (mode)
    (flet ((outcome (recoveries &rest others)
             (values (claim (waiting-of mode :process-recoveries recoveries) (policy-of mode)
                            *now* others :token "new" :generation "g1"))))
      ;; a suspect item, beside a lease that is held and leases that are not
      (is eq :isolated (outcome 1 (leased-of mode)))
      (is eq :isolated (outcome 1 (waiting-of mode) (leased-of mode)))
      (is eq :claimed (outcome 1 (leased-of mode :expires-at-ms *now*)))
      (is eq :claimed (outcome 1 (leased-of mode :generation "g0")))
      (is eq :claimed (outcome 1 (waiting-of mode) (waiting-of mode :state :ended)))
      ;; another suspect item is due: which goes first is the caller's order
      (is eq :claimed (outcome 1 (waiting-of mode :process-recoveries 1)))
      ;; an ordinary item, beside a suspect one that is held, or due
      (is eq :isolated (outcome 0 (leased-of mode :process-recoveries 1)))
      (is eq :isolated (outcome 0 (waiting-of mode :process-recoveries 1)))
      (is eq :isolated (outcome 0 (waiting-of mode :process-recoveries 1 :next-due-ms *now*)))
      ;; and beside one that is neither
      (is eq :claimed (outcome 0 (waiting-of mode :process-recoveries 1
                                                  :next-due-ms (1+ *now*))))
      (is eq :claimed (outcome 0 (leased-of mode :process-recoveries 1 :expires-at-ms *now*)))
      (is eq :claimed (outcome 0 (leased-of mode :process-recoveries 1 :generation "g0")))
      (is eq :claimed (outcome 0 (waiting-of mode :process-recoveries 1 :state :ended)))
      ;; ordinary work beside ordinary work
      (is eq :claimed (outcome 0 (leased-of mode) (waiting-of mode))))))

(define-test an-isolated-claim-changes-nothing
  (let ((lease (waiting-of :attempt)))
    (true (unchanged? :isolated lease #'claim lease (policy-of :attempt) *now*
                      (list (waiting-of :attempt :process-recoveries 1))
                      :token "new" :generation "g1"))))

(define-test the-other-leases-may-come-from-a-table-with-the-other-mode
  (is eq :claimed (claim (waiting-of :failures) (policy-of :failures) *now*
                         (list (leased-of :attempt)) :token "new" :generation "g1"))
  (is eq :isolated (claim (waiting-of :attempt) (policy-of :attempt) *now*
                          (list (leased-of :failures :process-recoveries 1))
                          :token "new" :generation "g1")))

;;; The steps of the lease holder

(define-test a-completion-ends-the-item
  (both-modes (mode)
    (let ((lease (leased-of mode :attempt 2 :process-recoveries 2)))
      (is equal (list :completed (with-fields lease :state :ended :token nil :expires-at-ms nil
                                                    :process-recoveries 0))
          (answer #'complete lease "own" *now*)))))

(define-test a-checkpoint-keeps-the-lease-and-renews-it-when-asked
  (both-modes (mode)
    (let ((lease (leased-of mode :process-recoveries 2)))
      (is equal (list :checkpointed (with-fields lease :process-recoveries 0))
          (answer #'checkpoint lease (policy-of mode) "own" *now*))
      (is equal (list :checkpointed (with-fields lease :process-recoveries 0
                                                       :expires-at-ms (after 300)))
          (answer #'checkpoint lease (policy-of mode) "own" *now* :renew? t)))))

(define-test a-failure-below-the-limit-waits-for-the-backoff
  (let ((lease (leased-of :attempt :attempt 2 :process-recoveries 2)))
    (is equal (list :retry (with-fields lease :state :waiting :token nil :expires-at-ms nil
                                              :process-recoveries 0 :next-due-ms (after 120)))
        (answer #'fail lease (policy-of :attempt) "own" *now*)))
  (let ((lease (leased-of :failures :attempt 9 :failure-count 1 :process-recoveries 2)))
    (is equal (list :retry (with-fields lease :state :waiting :token nil :expires-at-ms nil
                                              :process-recoveries 0 :failure-count 2
                                              :next-due-ms (after 120)))
        (answer #'fail lease (policy-of :failures) "own" *now*))))

(define-test a-failure-at-the-limit-ends-the-item
  (let ((lease (leased-of :attempt :attempt 3 :process-recoveries 2 :next-due-ms (after -5))))
    (is equal (list :terminal (with-fields lease :state :ended :token nil :expires-at-ms nil
                                                 :process-recoveries 0))
        (answer #'fail lease (policy-of :attempt) "own" *now*)))
  (let ((lease (leased-of :failures :failure-count 2 :process-recoveries 2)))
    (is equal (list :terminal (with-fields lease :state :ended :token nil :expires-at-ms nil
                                                 :process-recoveries 0 :failure-count 3))
        (answer #'fail lease (policy-of :failures) "own" *now*))))

(define-test a-release-costs-nothing
  (let ((lease (leased-of :attempt :attempt 3 :process-recoveries 2)))
    (is equal (list :released (with-fields lease :state :waiting :attempt 2 :token nil
                                                 :expires-at-ms nil :next-due-ms *now*))
        (answer #'release lease (policy-of :attempt) "own" *now*)))
  (let ((lease (leased-of :failures :attempt 3 :failure-count 1 :process-recoveries 2)))
    (is equal (list :released (with-fields lease :state :waiting :token nil :expires-at-ms nil
                                                 :next-due-ms *now*))
        (answer #'release lease (policy-of :failures) "own" *now*))))

(define-test a-step-without-a-valid-token-is-stale-and-changes-nothing
  (both-modes (mode)
    (let ((policy (policy-of mode)))
      (dolist (step (list (lambda (lease token now) (complete lease token now))
                          (lambda (lease token now) (checkpoint lease policy token now))
                          (lambda (lease token now) (checkpoint lease policy token now :renew? t))
                          (lambda (lease token now) (fail lease policy token now))
                          (lambda (lease token now) (release lease policy token now))))
        (dolist (case (list (list (leased-of mode) "other" *now*)
                            (list (leased-of mode) "own" (after 1))
                            (list (leased-of mode) "own" (after 2))
                            (list (waiting-of mode) "own" *now*)
                            (list (waiting-of mode :state :ended) "own" *now*)))
          (true (apply #'unchanged? :stale-lease (first case) step case)))))))

;;; RECOVER

(define-test a-free-recovery-costs-nothing-and-is-counted
  (let ((lease (leased-of :attempt :attempt 7 :process-recoveries 1)))
    ;; above the limit: a free recovery looks at no limit
    (is equal (list :free (with-fields lease :state :waiting :attempt 6 :token nil
                                             :expires-at-ms nil :process-recoveries 2
                                             :next-due-ms (after 1)))
        (answer #'recover lease (policy-of :attempt) (after 1) :generation "g2")))
  (let ((lease (leased-of :failures :attempt 7 :failure-count 5)))
    (is equal (list :free (with-fields lease :state :waiting :token nil :expires-at-ms nil
                                             :process-recoveries 1 :next-due-ms (after 1)))
        (answer #'recover lease (policy-of :failures) (after 1) :generation "g2"))))

(define-test a-charged-recovery-follows-the-rule-of-a-failure
  (let ((lease (leased-of :attempt :attempt 2 :process-recoveries 2)))
    (is equal (list :charged-retry (with-fields lease :state :waiting :token nil :expires-at-ms nil
                                                      :next-due-ms (after 121)))
        (answer #'recover lease (policy-of :attempt) (after 1) :generation "g2")))
  (let ((lease (leased-of :failures :failure-count 1 :process-recoveries 2)))
    (is equal (list :charged-retry (with-fields lease :state :waiting :token nil :expires-at-ms nil
                                                      :failure-count 2 :next-due-ms (after 121)))
        (answer #'recover lease (policy-of :failures) (after 1) :generation "g2")))
  (let ((lease (leased-of :attempt :attempt 3 :process-recoveries 1)))
    (is equal (list :charged-terminal (with-fields lease :state :ended :token nil
                                                         :expires-at-ms nil))
        (answer #'recover lease (policy-of :attempt) (after 1) :generation "g1")))
  (let ((lease (leased-of :failures :failure-count 2 :process-recoveries 1)))
    (is equal (list :charged-terminal (with-fields lease :state :ended :token nil :expires-at-ms nil
                                                         :failure-count 3))
        (answer #'recover lease (policy-of :failures) (after 1) :generation "g1"))))

(define-test nothing-is-recovered-that-is-not-an-expired-lease
  (both-modes (mode)
    (flet ((left? (outcome lease)
             (unchanged? outcome lease #'recover lease (policy-of mode) *now* :generation "g2")))
      (true (left? :not-expired (leased-of mode :expires-at-ms (1+ *now*))))
      (true (left? :not-leased (waiting-of mode)))
      (true (left? :not-leased (waiting-of mode :state :ended))))))

;;; The backoff

(define-test the-backoff-doubles-up-to-its-cap
  (flet ((wait (count &rest overrides)
           (- (lease-next-due-ms
               (nth-value 1 (fail (leased-of :failures :failure-count (1- count))
                                  (apply #'policy-of :failures :limit (1+ count) overrides)
                                  "own" *now*)))
              *now*)))
    (is equal '(60000 120000 200000 200000) (mapcar #'wait '(1 2 3 4)))
    (is equal '(60000 120000 240000 480000)
        (mapcar (lambda (count) (wait count :backoff-cap-seconds 3600)) '(1 2 3 4)))
    ;; a cap that is a power of two times the base, met exactly and then passed
    (is equal '(1000 2000 4000 8000 8000)
        (mapcar (lambda (count) (wait count :backoff-base-seconds 1 :backoff-cap-seconds 8))
                '(1 2 3 4 5)))
    ;; and one that is a second above such a power
    (is equal '(4000 8000 9000)
        (mapcar (lambda (count) (wait count :backoff-base-seconds 1 :backoff-cap-seconds 9))
                '(3 4 5)))
    ;; a base above the cap, which a feed's refresh interval can give
    (is equal '(50000 50000) (mapcar (lambda (count) (wait count :backoff-cap-seconds 50)) '(1 2)))
    ;; a count so high that the power itself could not be made
    (is eql 200000 (wait (expt 10 15)))))

;;; The mode mismatch

(define-test a-failure-count-that-does-not-fit-the-policy-is-signalled
  (flet ((misfit (function &rest arguments)
           (let ((condition (apply #'signalled function arguments)))
             (and (typep condition 'lease-mode-mismatch)
                  (list (lease-mode-mismatch-charging-mode condition)
                        (lease-mode-mismatch-failure-count condition))))))
    (dolist (case (list (list (policy-of :attempt) (waiting-of :failures) (leased-of :failures)
                              '(:attempt 0))
                        (list (policy-of :failures) (waiting-of :attempt) (leased-of :attempt)
                              '(:failures nil))))
      (destructuring-bind (policy waiting leased expected) case
        (is equal expected (misfit #'claim waiting policy *now* '() :token "new" :generation "g1"))
        (is equal expected (misfit #'checkpoint leased policy "own" *now*))
        (is equal expected (misfit #'fail leased policy "own" *now*))
        (is equal expected (misfit #'release leased policy "own" *now*))
        (is equal expected (misfit #'recover leased policy (after 1) :generation "g1"))
        (is equal expected (misfit #'recover leased policy (after 1) :generation "g2"))
        (is equal expected (misfit #'classify-expiry leased policy (after 1) "g2"))
        ;; before any outcome that would change nothing
        (is equal expected (misfit #'claim leased policy *now* '() :token "new" :generation "g1"))
        (is equal expected (misfit #'fail leased policy "other" *now*))
        (is equal expected (misfit #'checkpoint leased policy "other" *now*))
        (is equal expected (misfit #'release leased policy "other" *now*))
        (is equal expected (misfit #'release waiting policy "own" *now*))
        (is equal expected (misfit #'recover waiting policy *now* :generation "g1"))))))

(define-test a-release-does-not-guess-the-mode-from-the-failure-count
  ;; Each of these once gave back an attempt too few, or one too many.
  (parachute:fail (release (leased-of :attempt :failure-count 0) (policy-of :attempt) "own" *now*)
                  'lease-mode-mismatch)
  (parachute:fail (release (leased-of :failures :failure-count nil) (policy-of :failures)
                           "own" *now*)
                  'lease-mode-mismatch))

(define-test a-completion-looks-at-no-mode
  (is eq :completed (complete (leased-of :attempt :failure-count 0) "own" *now*)))

(define-test the-report-of-a-mismatch-names-the-mode-and-the-count
  (is string= "A policy that charges failures met a lease with no failure count."
      (princ-to-string (signalled #'fail (leased-of :attempt) (policy-of :failures) "own" *now*)))
  (is string= "A policy that charges the attempt met a lease with a failure count of 0."
      (princ-to-string (signalled #'fail (leased-of :failures) (policy-of :attempt) "own"
                                  *now*))))

;;; Arguments

(defun refused (function &rest arguments)
  "The name of the argument that calling FUNCTION with ARGUMENTS finds invalid, or
NIL. The report must show no more than that name."
  (let ((condition (apply #'signalled function arguments)))
    (when (typep condition 'invalid-argument)
      (let ((name (invalid-argument-name condition)))
        (is equal (format nil "The argument ~A of a lease function is invalid." name)
            (princ-to-string condition))
        name))))

(defun calls-with (&key (lease (leased-of :attempt :token "sekrit")) (policy (policy-of :attempt))
                     (now *now*) (token "sekrit") (generation "g1") (others '()))
  "A list of one entry for each exported function of an event or a predicate: the
names of the arguments it takes, and a function that calls it with these."
  (list (list '(:lease :policy :now-ms :others :token :generation)
              (lambda () (claim lease policy now others :token token :generation generation)))
        (list '(:lease :token :now-ms) (lambda () (complete lease token now)))
        (list '(:lease :policy :token :now-ms) (lambda () (checkpoint lease policy token now)))
        (list '(:lease :policy :token :now-ms) (lambda () (fail lease policy token now)))
        (list '(:lease :policy :token :now-ms) (lambda () (release lease policy token now)))
        (list '(:lease :policy :now-ms :generation)
              (lambda () (recover lease policy now :generation generation)))
        (list '(:lease :policy :now-ms :generation)
              (lambda () (classify-expiry lease policy now generation)))
        (list '(:lease :now-ms) (lambda () (expired? lease now)))
        (list '(:lease :now-ms) (lambda () (due? lease now)))
        (list '(:lease :token :now-ms) (lambda () (token-valid? lease token now)))
        (list '(:lease :now-ms :generation) (lambda () (held? lease now generation)))
        (list '(:lease) (lambda () (suspect? lease)))))

(defun held-by-every-call (name &rest overrides)
  "Assert that each function that takes the argument NAME refuses it by name when it
is called with OVERRIDES."
  (dolist (entry (apply #'calls-with overrides))
    (when (member name (first entry))
      (is eq name (refused (second entry))))))

(define-test a-token-in-the-place-of-any-other-argument-is-not-shown
  ;; REFUSED holds each report to the argument's name and no more.
  (held-by-every-call :lease :lease "sekrit")
  (held-by-every-call :policy :policy "sekrit")
  (held-by-every-call :now-ms :now "sekrit")
  (held-by-every-call :others :others "sekrit")
  (held-by-every-call :others :others (list (leased-of :attempt) "sekrit"))
  (dolist (slot '(:state :attempt :expires-at-ms :process-recoveries :failure-count :next-due-ms))
    (is eq slot (refused (lambda () (leased-of :attempt slot "sekrit")))))
  (dolist (slot '(:lease-seconds :charging-mode :limit :backoff-base-seconds :backoff-cap-seconds
                  :free-recovery-limit))
    (is eq slot (refused (lambda () (policy-of :attempt slot "sekrit"))))))

(define-test two-arguments-that-changed-places-are-refused-without-their-values
  (let ((lease (leased-of :attempt :token "sekrit")) (policy (policy-of :attempt)))
    (dolist (step (list #'checkpoint #'fail #'release))
      (is eq :token (refused step lease policy *now* "sekrit"))
      (is eq :policy (refused step lease "sekrit" policy *now*))
      (is eq :lease (refused step policy lease "sekrit" *now*))
      (is eq :lease (refused step "sekrit" policy lease *now*)))
    (dolist (step (list #'complete #'token-valid?))
      (is eq :token (refused step lease *now* "sekrit"))
      (is eq :lease (refused step "sekrit" lease *now*)))
    (is eq :now-ms (refused #'held? lease "g1" *now*))
    (is eq :now-ms (refused #'claim lease policy '() *now* :token "sekrit" :generation "g1"))))

(define-test an-absent-or-empty-token-or-generation-is-refused
  (dolist (nothing (list nil "" 7))
    (held-by-every-call :token :token nothing)
    (held-by-every-call :generation :generation nothing))
  (is eq :token (refused #'claim (waiting-of :attempt) (policy-of :attempt) *now* '()
                         :generation "g1"))
  (is eq :generation (refused #'claim (waiting-of :attempt) (policy-of :attempt) *now* '()
                              :token "new"))
  (is eq :generation (refused #'recover (leased-of :attempt) (policy-of :attempt) *now*)))

(define-test a-time-in-seconds-is-refused-by-every-function
  (dolist (now (list 1800000000 (1- 100000000000) 0 -1 1.8d12 nil))
    (held-by-every-call :now-ms :now now))
  (is eq :expires-at-ms (refused #'leased-of :attempt :expires-at-ms 1800000000))
  (is eq :next-due-ms (refused #'waiting-of :attempt :next-due-ms 1800000000))
  ;; the first instant that is taken
  (is eq nil (refused #'due? (waiting-of :attempt :next-due-ms 100000000000) 100000000000)))

(define-test a-duration-in-milliseconds-is-refused
  (dolist (case '((:lease-seconds 86400) (:backoff-base-seconds 172800)
                  (:backoff-cap-seconds 86400)))
    (destructuring-bind (slot longest) case
      (is eq slot (refused #'policy-of :attempt slot 300000))
      (is eq slot (refused #'policy-of :attempt slot (1+ longest)))
      (is eq nil (refused #'policy-of :attempt slot longest)))))

;;; What an event at another instant than the expiry shows

(define-test a-late-recovery-counts-from-the-time-it-runs
  (both-modes (mode)
    (flet ((due-after (lease generation limit)
             (multiple-value-bind (outcome after)
                 (recover lease (policy-of mode :limit limit) (after 900) :generation generation)
               (list outcome (lease-next-due-ms after)))))
      (is equal (list :free (after 900)) (due-after (leased-of mode) "g2" 3))
      (is equal (list :charged-retry (after 960)) (due-after (leased-of mode) "g1" 3))
      (is equal (list :charged-retry (after 960))
          (due-after (leased-of mode :process-recoveries 2) "g2" 3))
      (is equal (list :charged-terminal nil) (due-after (leased-of mode) "g1" 1)))))
