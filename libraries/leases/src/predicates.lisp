(in-package #:konbini.lib.leases)

(defun %live? (lease now-ms)
  "True when LEASE is leased and NOW-MS is before its expiry."
  (and (eq :leased (lease-state lease))
       ;; The one comparison of an expiry with a time (MD-LIF-18).
       (< now-ms (lease-expires-at-ms lease))))

(defun expired? (lease now-ms)
  "True when LEASE is leased and its expiry is at or before NOW-MS: a lease is
expired at the instant of its expiry, and live before it."
  (%require (lease lease) (now-ms instant-ms))
  (and (eq :leased (lease-state lease))
       (not (%live? lease now-ms))))

(defun token-valid? (lease token now-ms)
  "True when TOKEN, the one presented, is the current token of LEASE and the lease
has not expired at NOW-MS: what every step of a lease holder needs."
  (%require (lease lease) (token identifier) (now-ms instant-ms))
  (and (%live? lease now-ms)
       (string= token (lease-token lease))))

(defun held? (lease now-ms generation)
  "True when LEASE counts as held at NOW-MS by the worker of the process
GENERATION: it has not expired and that generation took it."
  (%require (lease lease) (now-ms instant-ms) (generation identifier))
  (and (%live? lease now-ms)
       (string= generation (lease-generation lease))))

(defun suspect? (lease)
  "True when the work of LEASE may be the reason a process ended, so that it is
worked on alone: its process recoveries are above 0."
  (%require (lease lease))
  (plusp (lease-process-recoveries lease)))

(defun due? (lease now-ms)
  "True when LEASE waits and may be claimed at NOW-MS."
  (%require (lease lease) (now-ms instant-ms))
  (and (eq :waiting (lease-state lease))
       (or (null (lease-next-due-ms lease))
           (<= (lease-next-due-ms lease) now-ms))))

(defun %check-mode (lease policy)
  "Signal LEASE-MODE-MISMATCH unless the failure count of LEASE fits POLICY."
  (let ((mode (lease-policy-charging-mode policy))
        (failure-count (lease-failure-count lease)))
    (unless (ecase mode
              (:attempt (null failure-count))
              (:failures failure-count))
      (error 'lease-mode-mismatch :charging-mode mode :failure-count failure-count))))

(defun classify-expiry (lease policy now-ms generation)
  "How LEASE is recovered at NOW-MS in the process GENERATION: :FREE, when it has
expired, another generation took it and its process recoveries are below the free
limit; :CHARGED, for every other expired lease; :NOT-LEASED or :NOT-EXPIRED when
there is nothing to recover. LEASE-MODE-MISMATCH as RECOVER signals it."
  (%require (lease lease) (policy lease-policy) (now-ms instant-ms) (generation identifier))
  (%check-mode lease policy)
  (cond ((not (eq :leased (lease-state lease))) :not-leased)
        ((%live? lease now-ms) :not-expired)
        ((and (string/= generation (lease-generation lease))
              (< (lease-process-recoveries lease)
                 (lease-policy-free-recovery-limit policy)))
         :free)
        (t :charged)))
