(defpackage #:konbini.service.spine-store
  (:documentation "The store fixture of the spine profile (Phase 1 plan, \"The two
services\"): a required service that owns one SQLite database. It implements
the lifecycle protocol of konbini.lib.lifecycle over konbini.lib.sqlite, and
its test keys let a test make any one operation fail. It is a test fixture
and is never released. Every mutable thing of a store, its pool and probe
included, is a slot of the instance.")
  (:use #:common-lisp)
  (:export
   #:spine-store #:make-spine-store
   #:spine-store-name #:spine-store-process-generation #:spine-store-pool
   #:spine-store-registry #:spine-store-declarations
   #:add-note! #:count-notes
   #:spine-store-fault #:spine-store-fault-step
   #:spine-store-not-started #:spine-store-draining
   #:spine-store-history-not-current #:spine-store-history-not-current-state))
