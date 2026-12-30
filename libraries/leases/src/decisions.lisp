(in-package #:konbini.lib.leases)

;;;; One function for each event of a lease (ADR 0018). Each checks its arguments
;;;; and the mode before it looks at the state, so that a fault of the caller
;;;; shows on every call and not only on the ones that would change something.

(defun %seconds-after (now-ms seconds)
  "The instant SECONDS after NOW-MS."
  (+ now-ms (* 1000 seconds)))

(defun %lease-expiry (policy now-ms)
  "The expiry of a lease of POLICY that is taken or renewed at NOW-MS."
  (%seconds-after now-ms (lease-policy-lease-seconds policy)))

;;; Claiming

(defun %isolated? (lease others now-ms generation)
  "True when the isolation rule keeps LEASE from being claimed beside OTHERS (ADR
0007, \"Isolation of recovered work\"). A suspect item needs that nothing is held.
An ordinary one needs that no suspect item is held, and that none is due, for that
one has the next turn."
  (if (suspect? lease)
      (some (lambda (other) (held? other now-ms generation)) others)
      (some (lambda (other)
              (and (suspect? other)
                   (or (held? other now-ms generation) (due? other now-ms))))
            others)))

(defun %leases? (object)
  "True when OBJECT is a list of leases."
  (and (listp object)
       (every (lambda (element) (typep element 'lease)) object)))

(defun claim (lease policy now-ms others &key token generation)
  "Claim the item of LEASE at NOW-MS, with the new unguessable TOKEN, in the process
GENERATION; both are required, and named because each is a string. OTHERS is the
list of the leases of every other item on every work table that the worker claims
from, waiting ones included, as the transaction of the claim reads them.

- :CLAIMED: leased under TOKEN and GENERATION until the lease seconds have passed,
  with one attempt more and nothing due.
- :NOT-WAITING: the item is leased, also when that lease has expired, or ended.
- :NOT-DUE: it waits for a later instant.
- :ISOLATED: it is suspect and the worker holds a lease; or it is not, and a
  suspect item is held or due.

Which of several due suspect items goes first, the one due longest and then by
ID, is the caller's query: a lease has no ID. LEASE-MODE-MISMATCH when the failure
count of LEASE does not fit POLICY; those of OTHERS may come from tables with
another policy and are not judged."
  (%require (lease lease) (policy lease-policy) (now-ms instant-ms)
            (others (satisfies %leases?)) (token identifier) (generation identifier))
  (%check-mode lease policy)
  (cond ((not (eq :waiting (lease-state lease))) (values :not-waiting lease))
        ((not (due? lease now-ms)) (values :not-due lease))
        ((%isolated? lease others now-ms generation) (values :isolated lease))
        (t (values :claimed
                   (%revise lease :state :leased :attempt (1+ (lease-attempt lease))
                                  :token token :expires-at-ms (%lease-expiry policy now-ms)
                                  :generation generation :next-due-ms nil)))))

;;; Leaving a lease

(defun %return-uncharged (lease policy now-ms process-recoveries)
  "LEASE after its item went back to waiting at no cost, due at NOW-MS. The attempt
of the claim is given back when the attempt is what POLICY charges; a policy that
charges failures gives back nothing, for nothing was charged."
  (%revise lease :state :waiting
                 :attempt (ecase (lease-policy-charging-mode policy)
                            (:attempt (1- (lease-attempt lease)))
                            (:failures (lease-attempt lease)))
                 :token nil :expires-at-ms nil :next-due-ms now-ms
                 :process-recoveries process-recoveries))

(defun %charged-count (lease policy)
  "The count that a charged event of LEASE is judged by, with that event in it:
the attempt, which the claim has raised, or one failure more."
  (ecase (lease-policy-charging-mode policy)
    (:attempt (lease-attempt lease))
    (:failures (1+ (lease-failure-count lease)))))

(defun %backoff-seconds (policy count)
  "The wait after charged event number COUNT: base * 2^(COUNT - 1), at most the
cap. The power is not made when it alone would pass the cap, whatever the count."
  (let ((cap (lease-policy-backoff-cap-seconds policy))
        (doublings (1- count)))
    (if (>= doublings (integer-length cap))
        cap
        (min cap (ash (lease-policy-backoff-base-seconds policy) doublings)))))

(defun %charge (lease policy now-ms process-recoveries)
  "Two values: true when one charged event ends the item of LEASE, and the lease
after it. The one statement of the limit: at or above it, never equal to it, for a
limit can be lowered below a stored count."
  (let* ((count (%charged-count lease policy))
         (exhausted? (>= count (lease-policy-limit policy))))
    (values exhausted?
            (%revise lease :state (if exhausted? :ended :waiting)
                           :token nil :expires-at-ms nil
                           :failure-count (ecase (lease-policy-charging-mode policy)
                                            (:attempt nil)
                                            (:failures count))
                           :process-recoveries process-recoveries
                           :next-due-ms (if exhausted?
                                            (lease-next-due-ms lease)
                                            (%seconds-after now-ms
                                                            (%backoff-seconds policy count)))))))

;;; The steps of the lease holder

(defun complete (lease token now-ms)
  "The holder of TOKEN completes the item of LEASE at NOW-MS.

- :COMPLETED: ended, with no process recoveries. The failure count is as it was:
  what a success does to it is the service's.
- :STALE-LEASE: the token is not the current one, or the lease has expired.

It is given no policy: a completion changes no count, so the charging mode means
nothing to it, and it does not look whether the failure count fits one."
  (%require (lease lease) (token identifier) (now-ms instant-ms))
  (if (token-valid? lease token now-ms)
      (values :completed
              (%revise lease :state :ended :token nil :expires-at-ms nil :process-recoveries 0))
      (values :stale-lease lease)))

(defun checkpoint (lease policy token now-ms &key renew?)
  "The holder of TOKEN records a durable step of the item of LEASE.

- :CHECKPOINTED: still leased, with no process recoveries; with RENEW?, for the
  lease seconds from NOW-MS on.
- :STALE-LEASE: as COMPLETE.

LEASE-MODE-MISMATCH when the failure count of LEASE does not fit POLICY."
  (%require (lease lease) (policy lease-policy) (token identifier) (now-ms instant-ms))
  (%check-mode lease policy)
  (if (token-valid? lease token now-ms)
      (values :checkpointed
              (%revise lease :process-recoveries 0
                             :expires-at-ms (if renew?
                                                (%lease-expiry policy now-ms)
                                                (lease-expires-at-ms lease))))
      (values :stale-lease lease)))

(defun fail (lease policy token now-ms)
  "The holder of TOKEN reports a retryable failure of the item of LEASE.
One event is charged: the attempt stays spent, or the failure count rises by one.

- :RETRY: the count is below the limit. Waiting until the backoff has passed, with
  no process recoveries.
- :TERMINAL: it is at or above the limit. Ended, with no process recoveries.
- :STALE-LEASE: as COMPLETE.

LEASE-MODE-MISMATCH when the failure count of LEASE does not fit POLICY."
  (%require (lease lease) (policy lease-policy) (token identifier) (now-ms instant-ms))
  (%check-mode lease policy)
  (if (token-valid? lease token now-ms)
      (multiple-value-bind (exhausted? after) (%charge lease policy now-ms 0)
        (values (if exhausted? :terminal :retry) after))
      (values :stale-lease lease)))

(defun release (lease policy token now-ms)
  "The holder of TOKEN gives the item of LEASE back because its service drains.

- :RELEASED: waiting, due at NOW-MS, at no cost. The attempt of the claim is given
  back when the attempt is what POLICY charges; the process recoveries and the
  failure count are as they were.
- :STALE-LEASE: as COMPLETE.

LEASE-MODE-MISMATCH when the failure count of LEASE does not fit POLICY."
  (%require (lease lease) (policy lease-policy) (token identifier) (now-ms instant-ms))
  (%check-mode lease policy)
  (if (token-valid? lease token now-ms)
      (values :released (%return-uncharged lease policy now-ms (lease-process-recoveries lease)))
      (values :stale-lease lease)))

;;; Recovery

(defun recover (lease policy now-ms &key generation)
  "Recover the item of LEASE at NOW-MS, in the process GENERATION, which is required,
when its lease has expired. The caller writes the result only while the row holds
the token that it read.

- :FREE: another generation took the lease, and the process recoveries are below
  the free limit. Waiting, due at NOW-MS, at no cost as by RELEASE, with one process
  recovery more. No limit is looked at.
- :CHARGED-RETRY, :CHARGED-TERMINAL: every other expiry, charged as by FAIL, but
  the process recoveries are as they were.
- :NOT-LEASED, :NOT-EXPIRED: there is nothing to recover.

LEASE-MODE-MISMATCH when the failure count of LEASE does not fit POLICY."
  (ecase (classify-expiry lease policy now-ms generation)
    (:not-leased (values :not-leased lease))
    (:not-expired (values :not-expired lease))
    (:free (values :free (%return-uncharged lease policy now-ms
                                            (1+ (lease-process-recoveries lease)))))
    (:charged
     (multiple-value-bind (exhausted? after)
         (%charge lease policy now-ms (lease-process-recoveries lease))
       (values (if exhausted? :charged-terminal :charged-retry) after)))))
