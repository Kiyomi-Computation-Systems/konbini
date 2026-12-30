(in-package #:konbini.lib.leases)

(defun %identifier? (object)
  "True when OBJECT is a string that has a character. It takes any object: SBCL may
ask a SATISFIES type before the types that stand beside it in an AND."
  (and (stringp object) (plusp (length object))))

(defconstant +first-instant-ms+ 100000000000
  "The first instant that is taken, in Unix milliseconds: in March 1973. A count of
seconds does not reach it before the year 5138, so a clock in seconds is refused.")

(deftype instant-ms ()
  "A count of Unix milliseconds that cannot be a count of seconds."
  `(integer ,+first-instant-ms+))

(deftype duration-seconds (longest)
  "A count of seconds, at least 1 and at most LONGEST."
  `(integer 1 ,longest))

(deftype identifier ()
  "A token or a process generation: a string that is not empty."
  '(satisfies %identifier?))

(defmacro %require (&rest checks)
  "Signal INVALID-ARGUMENT for the first of CHECKS, lists of a variable and a type,
whose variable does not hold a value of the type. The condition names the variable."
  `(progn
     ,@(mapcar (lambda (check)
                 (destructuring-bind (variable type) check
                   `(unless (typep ,variable ',type)
                      (error 'invalid-argument
                             :name ,(intern (symbol-name variable) '#:keyword)))))
               checks)))

;;; The lease

(defstruct (lease
            (:constructor %make-lease (state attempt token expires-at-ms generation
                                       process-recoveries failure-count next-due-ms))
            (:copier nil)
            (:predicate nil))
  "The lease of one work item, made by MAKE-LEASE."
  (state nil :type (member :waiting :leased :ended) :read-only t)
  (attempt 0 :type (integer 0) :read-only t)
  (token nil :type (or null identifier) :read-only t)
  (expires-at-ms nil :type (or null instant-ms) :read-only t)
  (generation nil :type (or null identifier) :read-only t)
  (process-recoveries 0 :type (integer 0) :read-only t)
  (failure-count nil :type (or null (integer 0)) :read-only t)
  (next-due-ms nil :type (or null instant-ms) :read-only t))

(defmethod print-object ((lease lease) stream)
  "Print the state and the counts, never the token."
  (print-unreadable-object (lease stream)
    (format stream "LEASE ~S attempt ~D recoveries ~D failures ~S expires ~S due ~S"
            (lease-state lease) (lease-attempt lease) (lease-process-recoveries lease)
            (lease-failure-count lease) (lease-expires-at-ms lease) (lease-next-due-ms lease))))

(defmethod describe-object ((lease lease) stream)
  "Describe LEASE as it prints: the standard description shows the token."
  (format stream "~&~S~%" lease))

(defun %misfit (state attempt token expires-at-ms generation)
  "The slot that contradicts STATE, as INVALID-LEASE names it, or NIL."
  (if (eq state :leased)
      (cond ((null token) :token)
            ((null expires-at-ms) :expires-at-ms)
            ((null generation) :generation)
            ((zerop attempt) :attempt))
      (cond (token :token)
            (expires-at-ms :expires-at-ms))))

(defun make-lease (&key state attempt token expires-at-ms generation process-recoveries
                     failure-count next-due-ms)
  "The lease of one work item, as the caller reads it from its rows.

- STATE: :WAITING, :LEASED or :ENDED.
- ATTEMPT: how many claims the item has spent.
- TOKEN, EXPIRES-AT-MS: the token of the lease and the instant it expires, in
  Unix milliseconds; NIL
  unless the item is leased.
- GENERATION: the process generation that took the lease. It may stay when the
  lease is gone.
- PROCESS-RECOVERIES: the count that is stored on the durable thing the work is
  about, and is written back there.
- FAILURE-COUNT: the count that the next charged event goes to, before that
  event, under a policy that charges failures; NIL under one that charges the
  attempt. The caller reads it from where the service keeps it and writes the
  returned one back there.
- NEXT-DUE-MS: the instant from which a waiting item may be claimed, in Unix
  milliseconds; NIL for at once. It is looked at only while the item waits.

STATE, ATTEMPT and PROCESS-RECOVERIES have no default: a column the caller forgot
signals INVALID-ARGUMENT, as does a value of the wrong type. Slots that contradict
STATE signal INVALID-LEASE."
  (%require (state (member :waiting :leased :ended))
            (attempt (integer 0))
            (token (or null identifier))
            (expires-at-ms (or null instant-ms))
            (generation (or null identifier))
            (process-recoveries (integer 0))
            (failure-count (or null (integer 0)))
            (next-due-ms (or null instant-ms)))
  (let ((misfit (%misfit state attempt token expires-at-ms generation)))
    (when misfit (error 'invalid-lease :member misfit)))
  (%make-lease state attempt token expires-at-ms generation process-recoveries
               failure-count next-due-ms))

(defun %revise (lease &key (state (lease-state lease))
                        (attempt (lease-attempt lease))
                        (token (lease-token lease))
                        (expires-at-ms (lease-expires-at-ms lease))
                        (generation (lease-generation lease))
                        (process-recoveries (lease-process-recoveries lease))
                        (failure-count (lease-failure-count lease))
                        (next-due-ms (lease-next-due-ms lease)))
  "A lease like LEASE but for the slots given."
  (make-lease :state state :attempt attempt :token token :expires-at-ms expires-at-ms
              :generation generation :process-recoveries process-recoveries
              :failure-count failure-count :next-due-ms next-due-ms))

;;; The policy

(defstruct (lease-policy
            (:constructor %make-lease-policy (lease-seconds charging-mode limit backoff-base-seconds
                                              backoff-cap-seconds free-recovery-limit))
            (:copier nil)
            (:predicate nil))
  "The policy of one work table, made by MAKE-LEASE-POLICY."
  (lease-seconds nil :type (integer 1) :read-only t)
  (charging-mode nil :type (member :attempt :failures) :read-only t)
  (limit nil :type (integer 1) :read-only t)
  (backoff-base-seconds nil :type (integer 1) :read-only t)
  (backoff-cap-seconds nil :type (integer 1) :read-only t)
  (free-recovery-limit nil :type (integer 1) :read-only t))

(defun make-lease-policy (&key lease-seconds charging-mode limit backoff-base-seconds
                            backoff-cap-seconds free-recovery-limit)
  "The policy of one work table. Nothing has a default; a missing or wrong value
signals INVALID-ARGUMENT.

- LEASE-SECONDS: how long a lease lives, at most 86400, the maximum of
  shimbun.fetch.lease-seconds (ADR 0017) and the longest that a record allows.
- CHARGING-MODE: what a charged event counts. :ATTEMPT, the attempt that the
  claim spent; :FAILURES, one more failure in the lease's failure count.
- LIMIT: the attempt limit or the failure threshold. A charged event that finds
  the count at or above it is terminal.
- BACKOFF-BASE-SECONDS, BACKOFF-CAP-SECONDS: the wait after the charged event
  number N is base * 2^(N - 1), at most the cap. The base may be above the cap. The
  longest of the records are Shimbun's: a base of 172800, twice the longest refresh
  interval, and a cap of 86400 (SH-04).
- FREE-RECOVERY-LIMIT: the value of application.worker.max-free-recoveries, at
  least 1 (ADR 0007): at 0 nothing would ever be worked on alone."
  ;; The bounds of the durations refuse a count of milliseconds, but for the few
  ;; shortest: 60 seconds in milliseconds is a lease that ADR 0017 allows.
  (%require (lease-seconds (duration-seconds 86400))
            (charging-mode (member :attempt :failures))
            (limit (integer 1))
            (backoff-base-seconds (duration-seconds 172800))
            (backoff-cap-seconds (duration-seconds 86400))
            (free-recovery-limit (integer 1)))
  (%make-lease-policy lease-seconds charging-mode limit backoff-base-seconds backoff-cap-seconds
                      free-recovery-limit))
