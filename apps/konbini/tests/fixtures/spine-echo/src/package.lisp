(defpackage #:konbini.service.spine-echo
  (:documentation "The echo fixture of the spine profile (Phase 1 plan, \"The two
services\"): an optional service with no database and three test routes (/ping, /hold,
/exhaust; see its http facet). It
implements the lifecycle protocol of konbini.lib.lifecycle, and its test key
lets a test make any one operation fail. It is a test fixture and is never
released. Every mutable thing of an echo is a slot of the instance.")
  (:use #:common-lisp)
  (:export
   #:spine-echo #:make-spine-echo
   #:spine-echo-name #:spine-echo-process-generation
   #:spine-echo-declarations #:spine-echo-started?
   #:spine-echo-fault #:spine-echo-fault-step
   #:spine-echo-held-count #:release-held-requests! #:hold-request!))
