(in-package #:konbini.lib.leases.conformance)

;;;; What a service supplies for one of its work tables (ADR 0018, "Adapter
;;;; contracts", "Leases").

(defstruct (lease-adapter (:copier nil) (:predicate lease-adapter?)
                          (:constructor %make-lease-adapter
                              (%work %registry %policy %beside %without %stating %create-item %again
                               %read-lease %claim %recover %steps))
                          (:conc-name adapter-))
  "What a service supplies to run the lease groups on one work table. Immutable."
  (%work "" :type string :read-only t)
  (%registry nil :read-only t)
  (%policy nil :read-only t)
  (%beside '() :type list :read-only t)
  (%without '() :type list :read-only t)
  (%stating '() :type list :read-only t)
  (%create-item nil :read-only t)
  (%again nil :read-only t)
  (%read-lease nil :read-only t)
  (%claim nil :read-only t)
  (%recover nil :read-only t)
  ;; the functions of a lease holder, a property list by the name of the step
  (%steps '() :type list :read-only t))

(defmethod print-object ((adapter lease-adapter) stream)
  (print-unreadable-object (adapter stream)
    (format stream "LEASE-ADAPTER ~A" (adapter-%work adapter))))

(defun %waivable? (without)
  "True when WITHOUT is a list of what can be left out, nothing twice."
  (and (listp without) (list-length without)
       (null (set-difference without '(:checkpoint :renewing-checkpoint :retry-in-place)))
       (= (length without) (length (remove-duplicates without)))))

(deftype waived ()
  "What an adapter may state that its work table is without."
  '(satisfies %waivable?))

(defun %stateable? (stating)
  "True when STATING is a list of what can be stated, nothing twice, and one of the two that say
how many leases there are."
  (and (listp stating) (list-length stating)
       (null (set-difference stating '(:one-lease :one-held-lease :keeps-due)))
       (= (length stating) (length (remove-duplicates stating)))
       (not (subsetp '(:one-lease :one-held-lease) stating))))

(deftype stated ()
  "What an adapter may state of the way its work table does something."
  '(satisfies %stateable?))

(defun %adapters? (value)
  "True when VALUE is a proper list of adapters."
  (and (listp value) (list-length value) (every #'lease-adapter? value)))

(deftype adapters ()
  "A list of LEASE-ADAPTERs."
  '(satisfies %adapters?))

(defun %check-checkpoint (name function without)
  "Signal a TYPE-ERROR unless exactly one holds: FUNCTION is a function, or WITHOUT states that
the table has no step NAME."
  (if (member name without :test #'eq)
      (check-type function null)
      (check-type function function)))

(defun make-lease-adapter (&key work registry policy (beside nil beside?) (without nil without?)
                             stating create-item again read-lease claim complete checkpoint
                             renewing-checkpoint fail recover release)
  "The adapter of one work table for LEASE-TOKEN-EXPIRY-DRAIN and
LEASE-ATTEMPTS-BACKOFF. Every argument is required, but for a checkpoint that WITHOUT names, and
STATING.

  WORK         the name of the work, the third column of the assignment in ADR 0018, such as
               \"metadata refresh\". Every finding begins with it.
  REGISTRY     the service's migration registry. The suite makes a new database with it for
               each case.
  POLICY       the LEASE-POLICY that the service uses, with its charging mode.
  BESIDE       the adapters of every other work table that the same worker claims from, made
               with the same registry; '() when there is none. The isolation rule holds over
               all of them (ADR 0007). It is stated always, since the suite cannot see it.
  WITHOUT      what the table is without, a list of these; '() when it has them all.
               LEASE-WAIVERS answers it, for the service's own suite to assert.
               :CHECKPOINT           no step is recorded without a renewal;
               :RENEWING-CHECKPOINT  no step renews the lease;
               :RETRY-IN-PLACE       a retryable failure below the limit completes the item,
                                     and AGAIN makes the next one, as Shimbun's fetch work
                                     does (ADR 0007, \"Work that is completed and
                                     replaced\"). The suite holds the service to it, and
                                     takes it only under a policy that charges failures.
  STATING      in what the table differs from the plain one, a list of these, '() at first. The
               suite holds the table to each, and one that is left out shows as a finding.
               LEASE-WAIVERS answers them too.
               :ONE-LEASE            a claim takes nothing while any row of the table is
                                     leased, also one whose lease has expired and is not yet
                                     recovered (Shimbun's retention work);
               :ONE-HELD-LEASE       a claim takes nothing while the worker holds a live lease
                                     of this table; one that has expired, or that an earlier
                                     process took, does not count. Not beside :ONE-LEASE;
               :KEEPS-DUE            a drain release and a free recovery leave the next-due time
                                     that the item had before its claim (Shimbun's fetch
                                     work). Without it that time is the one of the event.
  CREATE-ITEM  a function (CONNECTION NOW-MS) that makes one work item, due at NOW-MS, about a
               durable thing that has had no work before, and answers its identifier: a string
               or an integer, whose order is the order of the identifiers in the service.
  AGAIN        a function (CONNECTION NOW-MS ITEM) that makes the work due once more, at
               NOW-MS or later, about the durable thing of ITEM, which has ended at its limit
               or, WITHOUT :RETRY-IN-PLACE, by a failure. It answers the identifier of the
               item that now waits: a new one, or ITEM where the item is itself the durable
               thing and an administrator resumes it.
  READ-LEASE   a function (CONNECTION ITEM) answering the stored lease of ITEM as a LEASE,
               with the process recoveries, and the failure count under a policy that charges
               failures, from where the service keeps them. A next-due time that the row lacks is
               NIL, which means at once, as MAKE-LEASE has it: after a drain release and a free
               recovery it is as good as the time of the event, unless the table :KEEPS-DUE. It
               reads from CONNECTION alone: for an item that this database does not hold it
               answers NIL or signals. It writes nothing.
  CLAIM        a function (CONNECTION POLICY NOW-MS GENERATION) by which the worker claims at
               most one item of this table, the one that the service's own order puts first.
               It answers the identifier, or NIL when it claims none.
  RECOVER      a function (CONNECTION POLICY NOW-MS GENERATION) that recovers every expired
               lease of this table. Its answer is not looked at.
  COMPLETE, CHECKPOINT, RENEWING-CHECKPOINT, FAIL, RELEASE
               the steps of the lease holder: each a function (CONNECTION POLICY NOW-MS
               GENERATION ITEM TOKEN) that answers the outcome as the library's function of
               the event names it. CHECKPOINT does not renew the lease; RENEWING-CHECKPOINT
               does. FAIL is a retryable failure.

Every function that writes does it in a transaction of its own, which it has committed when it
returns. The time and the generation are the arguments, and nothing else. The POLICY is an
argument, and not only a value of the adapter, because a limit can be lowered between two runs:
the suite gives a policy that differs from the adapter's in its limit alone.

Signals a TYPE-ERROR for an argument that is missing or of the wrong type."
  (check-type work string)
  (check-type registry registry)
  (check-type policy lease-policy)
  (unless beside? (error 'type-error :datum nil :expected-type '(member :stated)))
  (check-type beside adapters)
  (unless without? (error 'type-error :datum nil :expected-type '(member :stated)))
  (check-type without waived)
  (check-type stating stated)
  (check-type create-item function)
  (check-type again function)
  (check-type read-lease function)
  (check-type claim function)
  (check-type recover function)
  (check-type complete function)
  (check-type fail function)
  (check-type release function)
  (%check-checkpoint :checkpoint checkpoint without)
  (%check-checkpoint :renewing-checkpoint renewing-checkpoint without)
  (%make-lease-adapter (copy-seq work) registry policy (copy-list beside)
                       ;; in one order, since a caller compares the list
                       (remove-if-not (lambda (name) (member name without :test #'eq))
                                      '(:checkpoint :renewing-checkpoint :retry-in-place))
                       (remove-if-not (lambda (name) (member name stating :test #'eq))
                                      '(:one-lease :one-held-lease :keeps-due))
                       create-item again read-lease claim recover
                       (list :complete complete :checkpoint checkpoint
                             :renewing-checkpoint renewing-checkpoint :fail fail
                             :release release)))

(defun %without? (adapter name)
  "True when the table of ADAPTER is stated to be without NAME."
  (and (member name (adapter-%without adapter) :test #'eq) t))

(defun %states? (adapter name)
  "True when NAME is stated of the table of ADAPTER."
  (and (member name (adapter-%stating adapter) :test #'eq) t))

(defun lease-waivers (adapter)
  "What the statements of ADAPTER make of its runs: a list of those of :CHECKPOINT,
:RENEWING-CHECKPOINT, :RETRY-IN-PLACE (what it is :WITHOUT) and :ONE-LEASE, :ONE-HELD-LEASE,
:KEEPS-DUE (its :STATING), in this order. A service's own suite must hold this list to the one
that is meant."
  (check-type adapter lease-adapter)
  (append (adapter-%without adapter) (copy-list (adapter-%stating adapter))))
