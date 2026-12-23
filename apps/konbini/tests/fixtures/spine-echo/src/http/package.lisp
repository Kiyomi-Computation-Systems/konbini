(defpackage #:konbini.service.spine-echo.http
  (:documentation "The HTTP facet of konbini.service.spine-echo. It has the
routes /ping, /hold and /exhaust.")
  (:use #:common-lisp)
  (:import-from #:konbini.service.spine-echo #:hold-request!)
  (:export #:make-spine-echo-routes))
