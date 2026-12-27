;;;; The spine profile (Phase 1 plan, decision 1): the two fixture services,
;;;; composed to test the platform. It is a test artifact and is never
;;;; released. Loading this file changes no registry: the profile is a value
;;;; that MAKE-SPINE-PROFILE returns.

(defpackage #:konbini.app.spine
  (:documentation "The spine profile of konbini.app/spine (ADR 0002, \"Static
closure\"; Phase 1 plan, decision 1).

| Service | Required | Default-enabled | Database | Capability | Default mount |
| spine-store | yes | yes | yes | :spine-store | /api/v1/spine-store |
| spine-echo | no | yes | no | :spine-echo | /api/v1/spine-echo |

The capabilities are test capabilities: the mounts are the spine's own and
none is a public one. The echo fixture starts after the store. The artifact built from this
profile is named for it and is never released.")
  (:use #:common-lisp)
  (:import-from #:konbini.app #:make-profile #:make-service-spec #:make-capability-spec)
  (:export #:make-spine-profile))

(in-package #:konbini.app.spine)

(defun make-spine-profile ()
  "The spine profile, a fresh value on each call."
  (make-profile
   :id :spine
   :services
   (list (make-service-spec
          :id :spine-store
          :required? t
          :default-enabled? t
          :database? t
          :migration-registry #'konbini.service.spine-store:spine-store-registry
          :constructor #'konbini.service.spine-store:make-spine-store
          :stall-thresholds-seconds
          (konbini.service.spine-store:spine-store-stall-thresholds-seconds)
          :capabilities
          (list (make-capability-spec
                 :id :spine-store
                 :default-mount "/api/v1/spine-store"
                 :manifest #'konbini.service.spine-store.http:spine-store-manifest
                 :fragment #'konbini.service.spine-store.http:spine-store-fragment))
          :declarations (konbini.service.spine-store:spine-store-declarations "spine-store"))
         (make-service-spec
          :id :spine-echo
          :required? nil
          :default-enabled? t
          :depends-on '(:spine-store)
          :constructor #'konbini.service.spine-echo:make-spine-echo
          :capabilities
          (list (make-capability-spec
                 :id :spine-echo
                 :default-mount "/api/v1/spine-echo"
                 :manifest #'konbini.service.spine-echo.http:spine-echo-manifest
                 :fragment #'konbini.service.spine-echo.http:spine-echo-fragment))
          :declarations (konbini.service.spine-echo:spine-echo-declarations "spine-echo")))))
