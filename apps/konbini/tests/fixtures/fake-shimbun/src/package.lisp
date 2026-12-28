(defpackage #:konbini.service.fake-shimbun
  (:documentation "A fake provider of the capability reader for the full profile (Phase 2
plan, WP21): an optional service with no database and no worker. It is a test
fixture and is never released.")
  (:use #:common-lisp)
  (:export
   #:fake-shimbun #:make-fake-shimbun
   #:fake-shimbun-declarations))
