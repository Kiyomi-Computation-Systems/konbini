(defpackage #:konbini.service.spine-echo.http
  (:documentation "The HTTP facet of konbini.service.spine-echo. Its manifest
declares the operations /ping, /hold, /exhaust, /exhaust-heap,
/exhaust-heap-slowly, /spawn-error, /collect and /submit, all unauthenticated,
and /private, which requires authentication. Loading this system registers
nothing: the application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http #:make-operation-stages #:make-refusal)
  (:import-from #:konbini.service.spine-echo #:hold-request! #:spine-echo-fault)
  (:export #:spine-echo-manifest #:spine-echo-fragment))
