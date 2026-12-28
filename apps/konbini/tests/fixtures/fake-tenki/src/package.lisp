(defpackage #:konbini.service.fake-tenki
  (:documentation "A fake provider of the capability weather for the full profile (Phase 2
plan, WP21): an optional service with no database and no worker. It is a test
fixture and is never released.")
  (:use #:common-lisp)
  (:export
   #:fake-tenki #:make-fake-tenki
   #:fake-tenki-declarations))
