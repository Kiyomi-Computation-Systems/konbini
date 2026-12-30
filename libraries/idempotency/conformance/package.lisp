(defpackage #:konbini.lib.idempotency.conformance
  (:documentation "The conformance suite of konbini.lib.idempotency (ADR 0018,
\"Conformance suites\"; ADR 0002, \"Shared-library conformance secondary
system\"). It exports the group IDEMPOTENCY-GATE and the adapter a service
supplies for it. Loading this system defines no test and runs nothing: a
service's /tests system runs the group with DEFINE-CONFORMANCE-RUN of
konbini.lib.test-support.

The suite is test code. It depends only on its library, on konbini.lib.sqlite
and on konbini.lib.test-support. So it does not know konbini.lib.http: it reads
the route manifest as the plain list the service writes, and sees a gate as a
function and an answer as a list.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.idempotency
                #:idempotency-fragment #:+idempotency-window-ms+
                ;; the two functions by which the suite knows the second look
                #:recheck-request #:store-response!)
  (:import-from #:konbini.lib.sqlite
                #:registry #:migration-fragment-findings #:fragment-finding-kind
                #:fragment-finding-migration
                #:acquire-database-lock! #:migrate-database!
                #:open-connection! #:close-connection! #:execute! #:query-rows)
  (:import-from #:konbini.lib.test-support #:make-conformance-group)
  (:export
   #:keyed-operation #:make-keyed-operation
   #:idempotency-adapter #:idempotency-adapter? #:make-idempotency-adapter
   #:+request-kinds+ #:+finding-kinds+
   #:idempotency-gate #:idempotency-waivers
   #:conformance-groups))
