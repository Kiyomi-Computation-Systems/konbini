(defpackage #:konbini.service.fake-tenki.tests
  (:documentation "The tests of konbini.service.fake-tenki.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.lifecycle
                #:make-operation-context #:make-handle-ledger #:ledger-held-kinds
                #:release-handles! #:health-ready? #:health-reasons
                #:preflight-service! #:start-service! #:service-health
                #:drain-service! #:stop-service!)
  (:import-from #:konbini.lib.json #:json-object-get #:parse-json #:write-json)
  (:import-from #:konbini.service.fake-tenki
                #:make-fake-tenki #:fake-tenki-declarations)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
