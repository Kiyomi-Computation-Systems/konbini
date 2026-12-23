(defpackage #:konbini.service.spine-echo.http
  (:documentation "The HTTP facet of konbini.service.spine-echo. It has the
routes /ping, /hold, /exhaust, /exhaust-heap, /spawn-error and /collect.")
  (:use #:common-lisp)
  (:import-from #:konbini.service.spine-echo #:hold-request! #:spine-echo-fault)
  (:export #:make-spine-echo-routes))
