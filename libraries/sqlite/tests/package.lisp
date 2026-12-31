(defpackage #:konbini.lib.sqlite.tests
  (:documentation "The tests of konbini.lib.sqlite.")
  (:use #:common-lisp #:konbini.lib.sqlite)
  (:import-from #:konbini.lib.test-support
                #:check-property #:draw-below #:draw-choice #:draw-weighted #:gen-choice #:gen-integer #:gen-list #:gen-tuple
                #:gen-text)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
