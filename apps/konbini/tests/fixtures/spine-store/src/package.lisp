(defpackage #:konbini.service.spine-store
  (:documentation "The store fixture of the spine profile (Phase 1 plan, \"The two
services\"): a required service that owns one SQLite database. It implements
the lifecycle protocol of konbini.lib.lifecycle over konbini.lib.sqlite, and
its test keys let a test make any one operation fail. Its one route holds a
connection of the request pool, as a request of a real service does. It owns one supervised
worker, the note keeper, with a connection of its own. It is a test fixture
and is never released. Every mutable thing of a store, its pool and probe
included, is a slot of the instance.")
  (:use #:common-lisp)
  (:export
   #:spine-store #:make-spine-store
   #:spine-store-name #:spine-store-process-generation #:spine-store-pool
   #:spine-store-registry #:spine-store-declarations
   #:add-note! #:count-notes
   #:hold-connection! #:spine-store-held-connections #:release-held-connections!
   #:spine-store-stall-thresholds-seconds
   #:spine-store-worker-observations #:spine-store-worker-seen-count
   #:spine-store-worker-event-function
   #:arm-worker-fault! #:release-stuck-worker! #:close-left-handles!
   #:spine-store-worker-faults-reached
   #:spine-store-fault #:spine-store-fault-step
   #:spine-store-not-started #:spine-store-draining
   #:spine-store-history-not-current #:spine-store-history-not-current-state))
