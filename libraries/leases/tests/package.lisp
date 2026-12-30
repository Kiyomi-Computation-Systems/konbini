(defpackage #:konbini.lib.leases.tests
  (:documentation "The tests of konbini.lib.leases. FAIL is the library's; the
macro of the same name is written PARACHUTE:FAIL.")
  (:use #:common-lisp #:konbini.lib.leases)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.test-support
                #:check-property #:call-times #:draw-below #:draw-between #:draw-choice
                #:draw-weighted #:draw-boolean #:gen-choice #:gen-integer #:gen-tuple)
  (:import-from #:parachute #:define-test #:is #:true #:false))
