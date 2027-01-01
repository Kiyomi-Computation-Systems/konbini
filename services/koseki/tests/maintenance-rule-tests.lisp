(in-package #:konbini.service.koseki.tests)

;;;; What a maintenance run does next, and when, without a database or a clock.

(define-test a-full-batch-repeats-its-step-and-another-ends-it
  ;; The starting test of WP32. WATCHED: the step always advances
  (is eq :audit-events (next-maintenance-step :audit-events +maintenance-batch-rows+))
  (is eq :expired-sessions
      (next-maintenance-step :audit-events (1- +maintenance-batch-rows+))))

(define-test a-run-takes-the-steps-in-the-order-of-the-state-model-and-ends
  ;; "One run applies, in this order": a session is revoked before the rows of revoked ones go.
  ;; WATCHED: two steps exchanged
  (is equal '(:audit-events :expired-sessions :expired-api-tokens :setup-tokens :sessions
              :api-tokens :idempotency-records)
      (nlet next ((step (first +maintenance-steps+)) (taken '()))
        (if (or (null step) (< 10 (length taken)))
            (nreverse taken)
            (next (next-maintenance-step step 0) (cons step taken)))))
  (dolist (step +maintenance-steps+)
    (is eq step (next-maintenance-step step 500)))
  (fail (next-maintenance-step :accounts 0) 'type-error)
  (fail (next-maintenance-step :sessions -1) 'type-error))

(define-test a-run-is-due-an-interval-after-the-start-of-the-last-one
  ;; The state model, "measured from the start of the previous run"; the owner's answer 20A, 30 s.
  ;; WATCHED: the wait not bounded
  (is = 30000 +maintenance-wait-ms+)
  (is = 0 (maintenance-wait-ms 5 nil 3600000))
  (is = 30000 (maintenance-wait-ms 1000 1000 3600000))
  (is = 30000 (maintenance-wait-ms 3571000 1000 3600000))
  (is = 29999 (maintenance-wait-ms 3571001 1000 3600000))
  (is = 1 (maintenance-wait-ms 3600999 1000 3600000))
  (is = 0 (maintenance-wait-ms 3601000 1000 3600000))
  ;; a run that took longer than the interval
  (is = 0 (maintenance-wait-ms 9999999 1000 3600000))
  (fail (maintenance-wait-ms 0 0 0) 'type-error))

(define-test the-cut-off-is-the-period-before-now-and-never-negative
  ;; ADR 0014: "for longer than" the period. WATCHED: a day of 86400 ms
  (is = 1000 (retention-cut-off (+ 1000 (* 30 86400000)) 30))
  (is = (- 1789309531482 31536000000) (retention-cut-off 1789309531482 365))
  (is = 0 (retention-cut-off 1000 30))
  (fail (retention-cut-off 1000 0) 'type-error))
