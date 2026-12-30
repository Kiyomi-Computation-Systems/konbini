(defpackage #:konbini.service.fake-koseki
  (:documentation "A fake provider of the capability accounts for the full profile
(Phase 2 plan, WP21): a required service that owns one SQLite database. It
has no worker. It is a test fixture and is never released.")
  (:use #:common-lisp)
  (:export
   #:fake-koseki #:make-fake-koseki
   #:fake-koseki-declarations #:fake-koseki-registry
   #:fake-koseki-not-started #:account-count #:find-credential
   #:reserve-attempt! #:refund-attempt!
   #:add-account!))
