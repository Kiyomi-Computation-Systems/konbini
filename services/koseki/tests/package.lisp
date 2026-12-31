(defpackage #:konbini.service.koseki.tests
  (:documentation "The tests of konbini.service.koseki. They reuse one database path in an
image: see CALL-WITH-DIRECTORY.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.idempotency #:idempotency-fragment)
  (:import-from #:konbini.lib.lifecycle
                #:drain-service! #:health-degraded? #:health-ready? #:health-reasons
                #:ledger-held-kinds #:make-handle-ledger #:make-operation-context
                #:operation-aborted #:operation-deadline-exceeded #:preflight-service!
                #:release-handles! #:service-health #:start-service! #:stop-service!)
  (:import-from #:konbini.lib.sqlite
                #:acquire-database-lock! #:close-connection! #:compute-migration-digest
                #:database-constraint-violation #:database-pool-exhausted
                #:database-unavailable #:execute! #:make-migration #:make-registry
                #:migrate-database!
                #:migration-digest #:migration-fragment-findings #:migration-history-mismatch
                #:migration-id #:open-connection! #:pool-closed? #:query-rows #:query-value
                #:registry-migrations #:registry-service #:with-pooled-connection)
  (:import-from #:konbini.service.koseki
                #:koseki-history-not-current #:koseki-history-not-current-state #:koseki-pool
                #:koseki-registry #:make-koseki-service)
  (:import-from #:parachute #:define-test #:fail #:false #:is #:true))
