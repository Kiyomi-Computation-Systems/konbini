(in-package #:konbini.lib.leases.tests)

;;; The lease

(define-test a-lease-keeps-what-it-was-given
  (is equal '(:state :leased :attempt 2 :token "t" :expires-at-ms 1800000000009 :generation "g"
              :process-recoveries 1 :failure-count 4 :next-due-ms 1800000000007)
      (fields (make-lease :state :leased :attempt 2 :token "t"
                          :expires-at-ms 1800000000009 :generation "g"
                          :process-recoveries 1 :failure-count 4 :next-due-ms 1800000000007))))

(define-test a-column-the-caller-forgot-is-an-error
  (parachute:fail (make-lease :attempt 0 :process-recoveries 0) 'invalid-argument)
  (parachute:fail (make-lease :state :waiting :process-recoveries 0) 'invalid-argument)
  (parachute:fail (make-lease :state :waiting :attempt 0) 'invalid-argument))

(define-test a-value-of-the-wrong-type-is-an-error
  (flet ((refused? (&rest overrides)
           (typep (signalled (lambda () (apply #'leased-of :failures overrides)))
                  'invalid-argument)))
    (true (refused? :state :retry))
    (true (refused? :attempt -1))
    (true (refused? :process-recoveries -1))
    (true (refused? :failure-count -1))
    (true (refused? :expires-at-ms 1.5))
    (true (refused? :next-due-ms "now"))
    (true (refused? :generation ""))
    (true (refused? :generation 7))))

(define-test slots-that-contradict-the-state-are-refused-by-name
  (flet ((member-of (&rest overrides)
           (let ((condition (signalled (lambda () (apply #'leased-of :attempt overrides)))))
             (and (typep condition 'invalid-lease) (invalid-lease-member condition)))))
    (is eq :token (member-of :token nil))
    (is eq :expires-at-ms (member-of :expires-at-ms nil))
    (is eq :generation (member-of :generation nil))
    (is eq :attempt (member-of :attempt 0))
    (dolist (state '(:waiting :ended))
      (is eq :token (member-of :state state))
      (is eq :expires-at-ms (member-of :state state :token nil))
      ;; a generation may stay
      (is eq nil (member-of :state state :token nil :expires-at-ms nil)))))

(define-test no-printed-or-described-lease-and-no-report-shows-a-token
  (let ((lease (leased-of :attempt :token "sekrit")))
    (dolist (text (list (prin1-to-string lease) (princ-to-string lease)
                        (with-output-to-string (out) (describe lease out))
                        (princ-to-string (signalled #'waiting-of :attempt :token "sekrit"))
                        (princ-to-string (signalled #'leased-of :attempt :token #("sekrit")))))
      (true (plusp (length text)))
      (false (search "sekrit" text)))))

;;; The policy

(define-test a-policy-keeps-what-it-was-given-and-has-no-default
  (let ((given '(:lease-seconds 1 :charging-mode :failures :limit 2 :backoff-base-seconds 9
                 :backoff-cap-seconds 4 :free-recovery-limit 5)))
    (let ((policy (apply #'make-lease-policy given)))
      (is equal '(1 :failures 2 9 4 5)
          (list (lease-policy-lease-seconds policy) (lease-policy-charging-mode policy)
                (lease-policy-limit policy) (lease-policy-backoff-base-seconds policy)
                (lease-policy-backoff-cap-seconds policy)
                (lease-policy-free-recovery-limit policy))))
    (dolist (slot '(:lease-seconds :charging-mode :limit :backoff-base-seconds :backoff-cap-seconds
                    :free-recovery-limit))
      (true (typep (apply #'signalled #'make-lease-policy (append (list slot nil) given))
                   'invalid-argument))
      (true (typep (apply #'signalled #'make-lease-policy (append (list slot 0) given))
                   'invalid-argument)))))
