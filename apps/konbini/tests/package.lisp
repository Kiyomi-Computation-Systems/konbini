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
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-choice #:gen-integer #:gen-tuple)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
