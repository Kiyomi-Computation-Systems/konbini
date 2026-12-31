(defpackage #:konbini.service.koseki
  (:documentation "Koseki, the accounts service (ADR 0012, ADR 0014): it owns one SQLite
database and implements the lifecycle protocol of konbini.lib.lifecycle. Loading it opens
nothing, starts nothing and reads no environment. Every mutable thing of a service is a
slot of the instance.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.idempotency #:idempotency-fragment)
  (:import-from #:konbini.lib.lifecycle
                #:check-operation! #:drain-service! #:make-health #:operation-remaining-ms
                #:preflight-service! #:record-handle! #:service-health #:start-service!
                #:stop-service!)
  (:import-from #:konbini.lib.sqlite
                #:check-database-readiness #:close-connection! #:close-pool!
                #:close-readiness-probe! #:database-history-state #:make-migration
                #:make-pool! #:make-registry #:migration-fragment-statements
                #:open-connection! #:open-readiness-probe! #:pool-lost-count)
  (:export #:koseki #:make-koseki-service #:koseki-pool
           #:koseki-registry
           #:koseki-history-not-current #:koseki-history-not-current-state))
