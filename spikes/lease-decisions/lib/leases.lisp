;;;; The candidate decision functions of konbini.lib.leases (ADR 0018), written
;;;; from ADR 0007 "Process generation", "Leased work" and "Drain and leased
;;;; work". Pure: no clock, no database, no threads.
;;;;
;;;; Spike code. Callers in callers/ must not change this file: a caller that
;;;; needs it changed records a misfit instead (see CALLERS.org).

(defpackage #:lease-decisions
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-integer #:gen-choice #:gen-list #:gen-tuple
                #:draw-between #:draw-choice #:draw-weighted #:call-times))

(in-package #:lease-decisions)

;;; The two values of ADR 0018.

(define-condition lease-mode-error (error)
  ((charges :initarg :charges :reader lease-mode-error-charges)
   (failures :initarg :failures :reader lease-mode-error-failures))
  (:report (lambda (condition stream)
             (format stream "a lease that charges ~S has failures ~S"
                     (lease-mode-error-charges condition)
                     (lease-mode-error-failures condition)))))

(defstruct (lease (:copier nil))
  "The lease of one work item, as the library sees it. STATE is :waiting,
:leased or :ended. PROCESS-RECOVERIES is stored on the durable thing the work
is about; the caller reads it from there and writes it back there. CHARGES
says what a charged event of this consumer counts, :attempt or :failures, and
has no default. FAILURES is NIL when it is :attempt. When it is :failures,
FAILURES is the count the next charged event
goes to, before that event; the caller reads it from where the service keeps
it and writes it back there."
  (state :waiting :read-only t :type (member :waiting :leased :ended))
  (attempt 0 :read-only t :type (integer 0))
  (token nil :read-only t)
  (expires-at nil :read-only t :type (or null integer))
  (generation nil :read-only t)
  (process-recoveries 0 :read-only t :type (integer 0))
  (charges (error 'lease-mode-error :charges nil :failures nil)
   :read-only t :type (member :attempt :failures))
  (failures nil :read-only t :type (or null (integer 0)))
  (next-due nil :read-only t :type (or null integer)))

(defstruct (policy (:copier nil))
  (lease-seconds 120 :read-only t :type (integer 1))
  (attempt-limit 5 :read-only t :type (integer 1))
  (backoff-base 60 :read-only t :type (integer 1))
  (backoff-cap 3600 :read-only t :type (integer 1))
  (free-recovery-limit 2 :read-only t :type (integer 0)))

(defun revise-lease (lease &rest changes)
  "A copy of LEASE with CHANGES, a property list of slot keywords."
  (apply #'make-lease
         (append changes
                 (list :state (lease-state lease) :attempt (lease-attempt lease)
                       :token (lease-token lease) :expires-at (lease-expires-at lease)
                       :generation (lease-generation lease)
                       :process-recoveries (lease-process-recoveries lease)
                       :charges (lease-charges lease)
                       :failures (lease-failures lease)
                       :next-due (lease-next-due lease)))))

(defun revise-policy (policy &rest changes)
  (apply #'make-policy
         (append changes
                 (list :lease-seconds (policy-lease-seconds policy)
                       :attempt-limit (policy-attempt-limit policy)
                       :backoff-base (policy-backoff-base policy)
                       :backoff-cap (policy-backoff-cap policy)
                       :free-recovery-limit (policy-free-recovery-limit policy)))))

;;; Group 1: token, expiry and drain.

(defun leased? (lease) (eq (lease-state lease) :leased))

(defun expired? (lease now)
  "A lease has expired when its expiry is at or before NOW."
  (and (leased? lease) (<= (lease-expires-at lease) now)))

(defun token-valid? (lease presented now)
  "ADR 0007, the lease holder's steps: PRESENTED is the item's current token
and the lease has not expired."
  (and (leased? lease)
       (not (null presented))
       (equal presented (lease-token lease))
       (not (expired? lease now))))

(defun suspect? (lease)
  (plusp (lease-process-recoveries lease)))

(defun held? (lease now generation)
  "ADR 0007, isolation: a lease counts as held while it has not expired and
was taken by the current process generation."
  (and (leased? lease)
       (not (expired? lease now))
       (equal (lease-generation lease) generation)))

(defun due? (lease now)
  (and (eq (lease-state lease) :waiting)
       (or (null (lease-next-due lease)) (<= (lease-next-due lease) now))))

(defun claim (lease policy now &key token generation others)
  "Claim LEASE. OTHERS is the leases of every other item on the work tables
this worker claims from, as the claim's conditional write reads them.
Outcomes: :claimed with the new lease; :not-waiting, :not-due or :isolated
with LEASE unchanged. Which due suspect item is tried first (due longest,
ties by ID) is the caller's query order: a lease value has no ID."
  (let ((held (remove-if-not (lambda (other) (held? other now generation)) others)))
    (cond ((not (eq (lease-state lease) :waiting)) (values :not-waiting lease))
          ((not (due? lease now)) (values :not-due lease))
          ((and (suspect? lease) held) (values :isolated lease))
          ((and (not (suspect? lease))
                (or (some #'suspect? held)
                    (some (lambda (other) (and (suspect? other) (due? other now))) others)))
           (values :isolated lease))
          (t (values :claimed
                     (revise-lease lease :state :leased
                                         :attempt (1+ (lease-attempt lease))
                                         :token token
                                         :expires-at (+ now (policy-lease-seconds policy))
                                         :generation generation
                                         :next-due nil))))))

(defun complete (lease presented now)
  "A completion by the lease holder: :completed with the ended lease, or
:stale-lease with LEASE unchanged. A live holder's step sets
process-recoveries to 0."
  (if (token-valid? lease presented now)
      (values :completed
              (revise-lease lease :state :ended :token nil :expires-at nil
                                  :process-recoveries 0))
      (values :stale-lease lease)))

(defun checkpoint (lease policy presented now &key renew?)
  "A checkpoint by the lease holder: :checkpointed, the lease kept, with
process-recoveries 0 and, with RENEW?, a new expiry. ADR 0018 lists no such
function; ADR 0007 names the checkpoint as a holder's step."
  (if (token-valid? lease presented now)
      (values :checkpointed
              (revise-lease lease :process-recoveries 0
                                  :expires-at (if renew?
                                                  (+ now (policy-lease-seconds policy))
                                                  (lease-expires-at lease))))
      (values :stale-lease lease)))

(defun expiry-class (lease policy now generation)
  "How an expired lease is recovered: :free or :charged; :not-leased or
:not-expired when there is nothing to recover."
  (cond ((not (leased? lease)) :not-leased)
        ((not (expired? lease now)) :not-expired)
        ((and (not (equal (lease-generation lease) generation))
              (< (lease-process-recoveries lease) (policy-free-recovery-limit policy)))
         :free)
        (t :charged)))

(defun free-recovery (lease now)
  "The lease after a free recovery: waiting, due at once, the attempt given
back, process-recoveries one higher, the token cleared."
  (revise-lease lease :state :waiting :token nil :expires-at nil
                      :attempt (1- (lease-attempt lease))
                      :process-recoveries (1+ (lease-process-recoveries lease))
                      :next-due now))

(defun release (lease presented now)
  "A drain release by the lease holder: :released with the lease waiting, due
at once, the attempt given back and process-recoveries unchanged; or
:stale-lease."
  (if (token-valid? lease presented now)
      (values :released
              (revise-lease lease :state :waiting :token nil :expires-at nil
                                  :attempt (1- (lease-attempt lease))
                                  :next-due now))
      (values :stale-lease lease)))

;;; Group 2: attempts and backoff.
;;;
;;; A charged event "spends the attempt or counts one failure" (ADR 0007).
;;; CHARGE-COUNT is the count such an event compares with the limit, with the
;;; event already in it: the attempt, which the claim incremented, or the
;;; lease's FAILURES plus one. CHARGE writes the counted failure back into the
;;; lease. No caller increments or compares a count.

(defun backoff (policy count)
  "Seconds to wait after failure number COUNT: base * 2^(count - 1), capped."
  (min (policy-backoff-cap policy)
       (* (policy-backoff-base policy) (expt 2 (max 0 (1- count))))))

(defun exhausted? (policy count)
  "The one statement of the guard: at or above the limit, never equal."
  (>= count (policy-attempt-limit policy)))

(defun charge-count (lease)
  "Signals LEASE-MODE-ERROR when FAILURES does not fit CHARGES: a missing
count must not fall back to the attempt."
  (ecase (lease-charges lease)
    (:attempt (if (lease-failures lease)
                  (error 'lease-mode-error :charges :attempt
                                           :failures (lease-failures lease))
                  (lease-attempt lease)))
    (:failures (if (lease-failures lease)
                   (1+ (lease-failures lease))
                   (error 'lease-mode-error :charges :failures :failures nil)))))

(defun at-limit? (lease policy)
  (exhausted? policy (charge-count lease)))

(defun charge (lease &rest changes)
  "LEASE after one charged event, with CHANGES."
  (apply #'revise-lease lease
         (append changes
                 (list :token nil :expires-at nil
                       :failures (ecase (lease-charges lease)
                                   (:attempt nil)
                                   (:failures (charge-count lease)))))))

(defun fail (lease policy presented now)
  "A retryable failure reported by the lease holder: :retry with the lease
waiting until the backoff has passed; :terminal with the count at or above
the limit; or :stale-lease. Process-recoveries becomes 0."
  (cond ((not (token-valid? lease presented now)) (values :stale-lease lease))
        ((at-limit? lease policy)
         (values :terminal (charge lease :state :ended :process-recoveries 0)))
        (t (values :retry
                   (charge lease :state :waiting :process-recoveries 0
                                 :next-due (+ now (backoff policy (charge-count lease))))))))

(defun charged-recovery (lease policy now)
  "The lease after a charged recovery: the attempt stays spent, or one failure
is counted, and process-recoveries is unchanged. :charged-retry with the
count below the limit, :charged-terminal at or above it."
  (if (at-limit? lease policy)
      (values :charged-terminal (charge lease :state :ended))
      (values :charged-retry
              (charge lease :state :waiting
                            :next-due (+ now (backoff policy (charge-count lease)))))))

(defun recover (lease policy now generation)
  "Expiry recovery: :free, :charged-retry or :charged-terminal with the new
lease; :not-leased or :not-expired with LEASE unchanged."
  (ecase (expiry-class lease policy now generation)
    (:not-leased (values :not-leased lease))
    (:not-expired (values :not-expired lease))
    (:free (values :free (free-recovery lease now)))
    (:charged (charged-recovery lease policy now))))
