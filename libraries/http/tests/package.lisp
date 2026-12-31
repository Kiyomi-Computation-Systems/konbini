(defpackage #:konbini.lib.http.tests
  (:documentation "The tests of konbini.lib.http.")
  (:use #:common-lisp #:konbini.lib.http)
  (:import-from #:konbini.lib.http.base64url
                #:base64url-text #:base64url-octets
                #:base64url-invalid #:base64url-invalid-reason)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-integer #:gen-choice #:gen-list #:gen-tuple
                #:gen-text)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
