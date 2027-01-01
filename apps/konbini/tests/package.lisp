(defpackage #:konbini.app.tests
  (:documentation "The tests of konbini.app.")
  (:use #:common-lisp #:konbini.app)
  (:import-from #:alexandria #:mappend)
  (:import-from #:konbini.lib.config
                #:config-applicable? #:config-context #:config-problem-class
                #:config-problem-names #:config-slice #:config-value
                #:declaration-key #:declaration-owner #:effective-config-report
                #:invalid-configuration #:invalid-configuration-problems
                #:report-row-key #:report-row-value)
  (:import-from #:konbini.lib.lifecycle
                #:application-transition #:check-operation! #:drain-service!
                #:exit-status #:invalid-lifecycle-transition #:make-health
                #:operation-context-deadline-ms #:operation-context-stop-requested?
                #:preflight-service! #:record-handle! #:service-health
                #:service-transition #:start-service! #:stop-service!)
  (:import-from #:konbini.lib.identity #:context-subject-id #:context-request-id)
  (:import-from #:konbini.lib.identity.fixture
                #:fixture-request-context #:+fixture-subject-id+)
  (:import-from #:konbini.lib.sqlite #:database-lock-held)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-choice #:gen-integer #:gen-tuple)
  (:import-from #:konbini.lib.test-support.canary
                #:base64url-text #:canary-octets #:hex-text #:make-canary #:make-canary-search
                #:search-answer #:search-content #:search-database #:sha-256 #:utf-8)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail #:of-type))
