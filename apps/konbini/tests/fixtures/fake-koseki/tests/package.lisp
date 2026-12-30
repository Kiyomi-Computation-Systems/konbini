(defpackage #:konbini.service.fake-koseki.tests
  (:documentation "The tests of konbini.service.fake-koseki.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.lifecycle
                #:make-operation-context #:make-handle-ledger #:ledger-held-kinds
                #:release-handles! #:health-ready? #:health-reasons
                #:preflight-service! #:start-service! #:service-health
                #:drain-service! #:stop-service!)
  (:import-from #:konbini.lib.identity.fixture
                #:fixture-request-context #:+fixture-subject-id+)
  (:import-from #:konbini.lib.json #:json-object-get #:parse-json #:write-json)
  (:import-from #:konbini.service.fake-koseki
                #:make-fake-koseki #:fake-koseki-declarations #:fake-koseki-registry #:fake-koseki-not-started #:account-count
                #:reserve-attempt! #:refund-attempt! #:add-account!)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
