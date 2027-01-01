;;;; The full profile (ADR 0002, "Profile selection"; ADR 0003, "Initial default
;;;; mounts"; Phase 2 plan, WP21): the four capabilities of the product, each
;;;; bound to a provider. Koseki is real (Phase 3 plan, WP27); the other three
;;;; providers are fakes until Phases 4 to 6, so the profile is not released
;;;; (decision 22). Loading this file changes no
;;;; registry: the profile is a value that MAKE-FULL-PROFILE returns.

(defpackage #:konbini.app.full
  (:documentation "The full profile of konbini.app/full (ADR 0002, \"Static
closure\"; Phase 2 plan, WP21 and decisions 22, 23, 33 and 34).

| Service | Required | Default-enabled | Database | Capability | Default mount |
| koseki | yes | yes | yes | :accounts | /api/v1/accounts |
| fake-akaibu | no | yes | yes | :archives | /api/v1/archives |
| fake-shimbun | no | yes | no | :reader | /api/v1/reader |
| fake-tenki | no | yes | no | :weather | /api/v1/weather |

Koseki authenticates for all of them. The three optional services start after it.
A public mount is the capability's, never the provider's identifier (ADR 0003). The
optional providers are fakes until Phases 4 to 6, so the profile is not released.
Koseki and fake-akaibu each contribute a group to the application's administration capability
(Phase 3 plan, WP10), at /api/v1/admin/accounts and /api/v1/admin/archives. The
operator commands are Koseki's create-admin, which writes, and audit, which reads, and
fake-akaibu's count-items, which reads. fake-akaibu is the deletion participant archives (Phase 3
plan, WP33; ADR 0012), and Koseki has the reconciliation port (WP38).")
  (:use #:common-lisp)
  (:import-from #:konbini.app #:make-profile #:make-service-spec #:make-capability-spec
                #:make-administration-group #:make-operator-command #:make-command-option)
  (:export #:make-full-profile))

(in-package #:konbini.app.full)

(defun make-full-profile ()
  "The full profile, a fresh value on each call."
  (make-profile
   :id :full
   :services
   (list (make-service-spec
          :id :koseki
          :required? t
          :default-enabled? t
          :database? t
          :migration-registry #'konbini.service.koseki:koseki-registry
          :constructor #'konbini.service.koseki:make-koseki-service
          :authenticator #'konbini.service.koseki.http:koseki-authenticator
          :capabilities
          (list (make-capability-spec
                 :id :accounts
                 :default-mount "/api/v1/accounts"
                 :manifest #'konbini.service.koseki.http:koseki-manifest
                 :fragment #'konbini.service.koseki.http:koseki-fragment
                 :administration
                 (make-administration-group
                  :manifest #'konbini.service.koseki.http:koseki-administration-manifest
                  :fragment #'konbini.service.koseki.http:koseki-administration-fragment)))
          :declarations (konbini.service.koseki:koseki-declarations "koseki")
          :rules (konbini.service.koseki:koseki-rules "koseki")
          :stall-thresholds-seconds (konbini.service.koseki:koseki-stall-thresholds-seconds "koseki")
          :commands
          (list (make-operator-command
                 :id :create-admin
                 :options (list (make-command-option :id :login-name :placeholder "NAME"
                                                     :required? t)
                                (make-command-option :id :password-ref :placeholder "REFERENCE"
                                                     :required? t :secret? t)
                                (make-command-option :id :display-name :placeholder "TEXT"))
                 :description "create an administrator; REFERENCE is env:NAME or file:/absolute/path"
                 :writes? t
                 :function #'konbini.service.koseki:create-admin!)
                (make-operator-command
                 :id :audit
                 :description "check the accounts database and change nothing"
                 :function #'konbini.service.koseki:audit-database!))
          :reconciliation
          (list :list-tombstones #'konbini.service.koseki:list-tombstones
                :list-pending-deletions #'konbini.service.koseki:list-pending-deletions
                :readmit-account-deletion #'konbini.service.koseki:readmit-account-deletion!
                :record-tombstone #'konbini.service.koseki:record-tombstone!
                :unknown-subjects #'konbini.service.koseki:unknown-subjects)
          :after-reconciliation #'konbini.service.koseki:warn-without-administrator!)
         (make-service-spec
          :id :fake-akaibu
          :required? nil
          :default-enabled? t
          :database? t
          :depends-on '(:koseki)
          :migration-registry #'konbini.service.fake-akaibu:fake-akaibu-registry
          :constructor #'konbini.service.fake-akaibu:make-fake-akaibu
          :capabilities
          (list (make-capability-spec
                 :id :archives
                 :default-mount "/api/v1/archives"
                 :manifest #'konbini.service.fake-akaibu.http:fake-akaibu-manifest
                 :fragment #'konbini.service.fake-akaibu.http:fake-akaibu-fragment
                 :administration
                 (make-administration-group
                  :manifest
                  #'konbini.service.fake-akaibu.http:fake-akaibu-administration-manifest
                  :fragment
                  #'konbini.service.fake-akaibu.http:fake-akaibu-administration-fragment)))
          :declarations (konbini.service.fake-akaibu:fake-akaibu-declarations "fake-akaibu")
          :deletion-participant "archives"
          :deletion-purge #'konbini.service.fake-akaibu:purge-items!
          :deletion-receipts #'konbini.service.fake-akaibu:item-receipts
          :deletion-subjects #'konbini.service.fake-akaibu:item-subjects
          :commands
          (list (make-operator-command
                 :id :count-items
                 :description "say how many items the archives hold"
                 :function #'konbini.service.fake-akaibu:count-items!)))
         (make-service-spec
          :id :fake-shimbun
          :required? nil
          :default-enabled? t
          :depends-on '(:koseki)
          :constructor #'konbini.service.fake-shimbun:make-fake-shimbun
          :capabilities
          (list (make-capability-spec
                 :id :reader
                 :default-mount "/api/v1/reader"
                 :manifest #'konbini.service.fake-shimbun.http:fake-shimbun-manifest
                 :fragment #'konbini.service.fake-shimbun.http:fake-shimbun-fragment))
          :declarations (konbini.service.fake-shimbun:fake-shimbun-declarations "fake-shimbun"))
         (make-service-spec
          :id :fake-tenki
          :required? nil
          :default-enabled? t
          :depends-on '(:koseki)
          :constructor #'konbini.service.fake-tenki:make-fake-tenki
          :capabilities
          (list (make-capability-spec
                 :id :weather
                 :default-mount "/api/v1/weather"
                 :manifest #'konbini.service.fake-tenki.http:fake-tenki-manifest
                 :fragment #'konbini.service.fake-tenki.http:fake-tenki-fragment))
          :declarations (konbini.service.fake-tenki:fake-tenki-declarations "fake-tenki")))))
