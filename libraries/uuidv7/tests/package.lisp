(defpackage #:konbini.lib.uuidv7.tests
  (:documentation "The tests of konbini.lib.uuidv7.")
  (:use #:common-lisp #:konbini.lib.uuidv7)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-integer #:gen-tuple #:gen-uuid)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
