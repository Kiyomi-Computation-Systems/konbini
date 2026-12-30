(defpackage #:konbini.lib.deletion.tests
  (:documentation "The tests of konbini.lib.deletion.")
  (:use #:common-lisp #:konbini.lib.deletion)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.idempotency
                #:idempotency-fragment #:delete-subject-records! #:record-subjects
                #:make-record-name #:make-keyed-request #:make-stored-response
                #:recheck-request #:store-response!)
  (:import-from #:konbini.lib.sqlite
                #:open-connection! #:close-connection! #:execute! #:query-rows
                #:with-read-transaction #:with-write-transaction
                #:make-migration #:migration-id #:compute-migration-digest
                #:make-registry #:registry-migrations
                #:acquire-database-lock! #:migrate-database!
                #:migration-fragment-statements #:migration-fragment-findings
                #:migration-fragment-name #:fragment-finding-kind
                #:database-error #:database-busy #:database-constraint-violation
                #:set-connection-busy-timeout!)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
