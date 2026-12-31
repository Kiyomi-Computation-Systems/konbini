(defpackage #:konbini.service.fake-akaibu
  (:documentation "A fake provider of the capability archives for the full
profile (Phase 2 plan, WP21): an optional service that owns one SQLite
database holding one small resource, items, each of one subject. It is the deletion
participant archives (Phase 3 plan, WP33; ADR 0012). It has no worker. It implements
the lifecycle protocol of konbini.lib.lifecycle over konbini.lib.sqlite. It is
a test fixture and is never released. Every mutable thing of a service is a
slot of the instance.")
  (:use #:common-lisp)
  (:export
   #:fake-akaibu #:make-fake-akaibu
   #:fake-akaibu-declarations #:fake-akaibu-registry
   #:fake-akaibu-not-started
   #:item #:item-id #:item-title #:item-note #:item-revision #:item-created-at
   #:list-items #:item-count #:find-item #:create-item! #:replace-item!
   #:look-up-save #:save-item!
   #:subject-purged? #:purge-items! #:item-receipts #:item-subjects
   #:count-items!))
