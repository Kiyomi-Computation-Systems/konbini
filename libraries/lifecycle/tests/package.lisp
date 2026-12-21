(defpackage #:konbini.lib.lifecycle.tests
  (:documentation "The tests of konbini.lib.lifecycle. All are pure. The
expected answers are ADR 0007's two state and event matrices, cell for cell;
the library holds the record's transition tables, so a test compares the two.

Model revision: ADR 0007 as amended on 2026-12-21.")
  (:use #:common-lisp #:konbini.lib.lifecycle)
  (:import-from #:alexandria #:mappend)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.test-support
                #:check-property #:gen-integer #:gen-choice)
  (:import-from #:parachute #:define-test #:is #:true #:false #:fail))
