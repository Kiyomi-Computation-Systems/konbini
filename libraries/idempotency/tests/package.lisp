(defpackage #:konbini.lib.idempotency.tests
  (:documentation "The tests of konbini.lib.idempotency.")
  (:use #:common-lisp #:konbini.lib.idempotency)
  (:import-from #:konbini.lib.sqlite
                #:open-connection! #:close-connection! #:execute! #:query-rows #:query-value
                #:with-read-transaction #:with-write-transaction
                #:make-migration #:compute-migration-digest #:make-registry
                #:registry-migrations #:migration-statements
                #:acquire-database-lock! #:migrate-database!
                #:migration-fragment-statements #:migration-fragment-findings
                #:migration-fragment-name #:fragment-finding-kind
                #:connection-path #:database-error #:database-busy #:set-connection-busy-timeout!)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-choice #:gen-integer #:gen-list #:gen-text #:gen-tuple)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
