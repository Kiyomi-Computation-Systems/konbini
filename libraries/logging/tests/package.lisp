(defpackage #:konbini.lib.logging.tests
  (:documentation "The tests of konbini.lib.logging.")
  (:use #:common-lisp #:konbini.lib.logging)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-choice #:gen-integer #:gen-list #:gen-tuple
                #:gen-text)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
