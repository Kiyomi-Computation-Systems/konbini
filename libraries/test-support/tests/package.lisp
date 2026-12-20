(defpackage #:konbini.lib.test-support.tests
  (:documentation "The tests of konbini.lib.test-support. No test reaches the
network or writes outside a temporary directory. The property tests draw from
fixed seeds, so every run is the same run.")
  (:use #:common-lisp #:konbini.lib.test-support)
  (:import-from #:alexandria #:iota #:mappend)
  (:import-from #:serapeum #:nlet)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
