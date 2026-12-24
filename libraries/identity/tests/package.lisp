(defpackage #:konbini.lib.identity.tests
  (:documentation "The tests of konbini.lib.identity.")
  (:use #:common-lisp #:konbini.lib.identity)
  (:import-from #:konbini.lib.identity.constructor #:make-request-context)
  (:import-from #:konbini.lib.identity.fixture
                #:fixture-request-context #:+fixture-subject-id+ #:+fixture-request-id+)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-integer #:gen-choice #:gen-list #:gen-tuple
                #:gen-uuid)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
