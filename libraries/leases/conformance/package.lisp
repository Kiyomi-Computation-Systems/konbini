(defpackage #:konbini.lib.leases.conformance
  (:documentation "The conformance suite of konbini.lib.leases (ADR 0018,
\"Conformance suites\"; ADR 0002, \"Shared-library conformance secondary
system\"). It exports the groups LEASE-TOKEN-EXPIRY-DRAIN and
LEASE-ATTEMPTS-BACKOFF, and the adapter that a service supplies for each of its
work tables. Loading this system defines no test and runs nothing: a service's
/tests system runs both groups, once for each adapter, with
DEFINE-CONFORMANCE-RUN of konbini.lib.test-support.

The suite is test code. It depends only on its library, on konbini.lib.sqlite
and on konbini.lib.test-support.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.leases
                #:lease #:make-lease #:lease-state #:lease-attempt #:lease-token
                #:lease-expires-at-ms
                #:lease-generation #:lease-process-recoveries #:lease-failure-count
                #:lease-next-due-ms
                #:lease-policy #:make-lease-policy #:lease-policy-lease-seconds
                #:lease-policy-charging-mode #:lease-policy-limit
                #:lease-policy-backoff-base-seconds #:lease-policy-backoff-cap-seconds
                #:lease-policy-free-recovery-limit
                #:suspect? #:due? #:held?
                ;; also the functions by which the suite comes between two that act at once
                #:claim #:complete #:checkpoint #:fail #:recover #:release)
  (:import-from #:konbini.lib.sqlite
                #:registry #:acquire-database-lock! #:migrate-database!
                #:open-connection! #:close-connection! #:query-rows
                #:set-connection-busy-timeout! #:database-busy)
  (:import-from #:konbini.lib.test-support #:make-conformance-group)
  (:export
   #:lease-adapter #:lease-adapter? #:make-lease-adapter
   #:+finding-kinds+
   #:lease-token-expiry-drain #:lease-attempts-backoff #:lease-waivers
   #:conformance-groups))
