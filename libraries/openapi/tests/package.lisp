(defpackage #:konbini.lib.openapi.tests
  (:documentation "The tests of konbini.lib.openapi and of its source reader.")
  (:use #:common-lisp #:konbini.lib.openapi #:konbini.lib.openapi.source)
  (:import-from #:konbini.lib.json
                #:json-object #:json-object-from-alist #:json-object?
                #:json-object-members #:json-object-get #:json-array
                #:json-array-from-list #:json-array? #:json-equal? #:write-json
                #:parse-json #:json-malformed #:json-malformed-reason
                #:+json-max-depth+)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-integer #:gen-text #:draw-below #:draw-choice)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
