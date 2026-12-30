(defpackage #:konbini.lib.leases
  (:documentation "The decisions of leased work (ADR 0007, \"Process
generation\", \"Leased work\" and \"Drain and leased work\"; ADR 0018,
\"konbini.lib.leases\"). The docstrings of the exported names are the contract.

A service reads its row as a LEASE, calls the function of the event, and writes
the lease it gets back, all inside one transaction of its own. Every function
returns two values: the outcome, a keyword, and the lease after it. An outcome
that changes nothing returns the very lease it was given.

An instant is a count of Unix milliseconds, from the caller's clock, and a
duration is a count of seconds, as the configuration keys are. Every name says
which: -MS or -SECONDS. An instant that can only be a count of seconds, and a
duration above its bound, are refused.

An argument of the wrong type signals INVALID-ARGUMENT, which names the argument
and never shows the value: a caller could have handed a token in its place. The
readers of the two values take one argument, and are not guarded.

The functions are pure. A service keeps to itself which count a charged event
goes to, the order in which due items are tried, its claim gate, and the guard
of a drain release.")
  (:use #:common-lisp)
  (:export
   ;; conditions
   #:lease-error
   #:invalid-lease #:invalid-lease-member
   #:invalid-argument #:invalid-argument-name
   #:lease-mode-mismatch #:lease-mode-mismatch-charging-mode
   #:lease-mode-mismatch-failure-count
   ;; the lease
   #:lease #:make-lease #:lease-state #:lease-attempt #:lease-token #:lease-expires-at-ms
   #:lease-generation #:lease-process-recoveries #:lease-failure-count #:lease-next-due-ms
   ;; the policy
   #:lease-policy #:make-lease-policy #:lease-policy-lease-seconds
   #:lease-policy-charging-mode #:lease-policy-limit #:lease-policy-backoff-base-seconds
   #:lease-policy-backoff-cap-seconds #:lease-policy-free-recovery-limit
   ;; predicates
   #:expired? #:token-valid? #:held? #:suspect? #:due? #:classify-expiry
   ;; one function for each event
   #:claim #:complete #:checkpoint #:fail #:recover #:release))
