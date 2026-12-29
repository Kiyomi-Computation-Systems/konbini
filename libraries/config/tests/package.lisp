(defpackage #:konbini.lib.config.tests
  (:documentation "The tests of konbini.lib.config. All are pure: every
reader and resolver is a function the test supplies.")
  (:use #:common-lisp #:konbini.lib.config)
  (:import-from #:alexandria #:mappend)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-choice #:gen-integer #:gen-list #:gen-tuple
                #:gen-text)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail #:of-type))
