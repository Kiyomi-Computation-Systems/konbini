(defpackage #:konbini.service.fake-akaibu.tests
  (:documentation "The tests of konbini.service.fake-akaibu. Each test that
needs a database makes a temporary directory of its own: the database lock of
ADR 0005 cannot be released, so no two tests may share a path.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.lifecycle
                #:make-operation-context #:make-handle-ledger #:ledger-held-kinds
                #:release-handles! #:health-ready? #:health-reasons
                #:preflight-service! #:start-service! #:service-health
                #:drain-service! #:stop-service!)
  (:import-from #:konbini.lib.identity.fixture #:fixture-request-context #:+fixture-subject-id+)
  (:import-from #:konbini.lib.json #:json-object-get #:parse-json #:write-json)
  (:import-from #:konbini.service.fake-akaibu
                #:make-fake-akaibu #:fake-akaibu-declarations #:fake-akaibu-registry
                #:fake-akaibu-not-started #:list-items #:find-item #:create-item!
                #:replace-item! #:save-item! #:item-id #:item-title #:item-note #:item-revision
                #:item-created-at #:count-items!
                #:purge-items! #:item-receipts #:item-subjects)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
