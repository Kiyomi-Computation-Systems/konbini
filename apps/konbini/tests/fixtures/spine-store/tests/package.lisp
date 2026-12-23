(defpackage #:konbini.service.spine-store.tests
  (:documentation "The tests of konbini.service.spine-store. Each test makes a
temporary directory of its own: the database lock of ADR 0005 cannot be
released, so no two tests may share a path.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:read-file-into-byte-vector)
  (:import-from #:konbini.lib.lifecycle
                #:make-operation-context #:operation-aborted #:operation-deadline-exceeded
                #:make-handle-ledger #:ledger-held-kinds #:release-handles!
                #:health-ready? #:health-reasons
                #:preflight-service! #:start-service! #:service-health
                #:drain-service! #:stop-service!
                #:worker-initial-report-failed
                #:worker-observation-name #:worker-observation-critical?
                #:worker-observation-state #:worker-observation-generation
                #:worker-observation-thread-alive?)
  (:import-from #:konbini.lib.sqlite
                #:acquire-database-lock! #:migrate-database! #:make-registry
                #:open-connection! #:close-connection! #:execute!
                #:database-unavailable #:database-unavailable-reason
                #:migration-history-mismatch #:migration-history-mismatch-reason
                #:pool-closed? #:pool-idle-count #:with-pooled-connection)
  (:import-from #:konbini.service.spine-store
                #:make-spine-store #:spine-store-pool #:spine-store-registry
                #:spine-store-declarations #:spine-store-name
                #:spine-store-process-generation
                #:add-note! #:count-notes
                #:hold-connection! #:spine-store-held-connections
                #:release-held-connections!
                #:spine-store-worker-observations #:spine-store-worker-seen-count
                #:release-stuck-worker!
                #:spine-store-fault #:spine-store-fault-step
                #:spine-store-not-started #:spine-store-draining
                #:spine-store-history-not-current
                #:spine-store-history-not-current-state)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
