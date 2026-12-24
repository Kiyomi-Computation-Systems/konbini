(defpackage #:konbini.lib.json.tests
  (:documentation "The tests of konbini.lib.json.")
  (:use #:common-lisp #:konbini.lib.json)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-integer #:gen-choice #:gen-list
                #:gen-tuple #:gen-text)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
