(in-package #:konbini.service.koseki)

;;;; What a maintenance run does next, and when (ADR 0014, "Maintenance work"). Pure.

(alexandria:define-constant +maintenance-steps+
    '(:audit-events :expired-sessions :expired-api-tokens :setup-tokens :sessions :api-tokens
      :idempotency-records)
  :test #'equal
  :documentation "The steps of a run, in the order of the state model: AUD-02; SES-10 and TOK-10;
PST-05, SES-07 and TOK-07; IDM-01.")

(defconstant +maintenance-batch-rows+ 500
  "The most rows that one transaction of a run changes (the owner's answer 20A).")

(defconstant +maintenance-wait-ms+ 30000
  "The longest wait of the worker between two looks (the owner's answer 20A).")

(defconstant +maintenance-stall-seconds+ 300
  "The stall threshold of the worker (ADR 0014, \"Maintenance work\").")

(defun next-maintenance-step (step count)
  "The step after a batch of STEP, one of +MAINTENANCE-STEPS+, that changed COUNT rows: STEP again when
the batch was full, +MAINTENANCE-BATCH-ROWS+, else the next step, else NIL, the end of the run."
  (%require-unprinted step `(member ,@+maintenance-steps+))
  (%require-unprinted count '(integer 0))
  (if (>= count +maintenance-batch-rows+)
      step
      (second (member step +maintenance-steps+))))

(defun maintenance-wait-ms (now last-start interval-ms)
  "How long to wait at NOW, monotonic milliseconds, before the next look: 0 when a run is due, that is
at LAST-START NIL or INTERVAL-MS after the START of the previous run; else what is left, at most
+MAINTENANCE-WAIT-MS+."
  (%require-unprinted now 'integer)
  (%require-unprinted last-start '(or null integer))
  (%require-unprinted interval-ms '(integer 1))
  (if last-start
      (max 0 (min +maintenance-wait-ms+ (- (+ last-start interval-ms) now)))
      0))

(defun retention-cut-off (now days)
  "The time DAYS before NOW, both ends in Unix milliseconds. Rows that ended BEFORE it may go: ADR 0014
says \"for longer than\" the period, so what is exactly the period old stays. Never negative."
  (%require-unprinted now 'integer)
  (%require-unprinted days '(integer 1))
  (max 0 (- now (* days 24 60 60 1000))))
