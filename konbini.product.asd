;;; The product convenience systems (ADR 0002). This file holds no source.
;;; konbini.product depends on konbini.app/full (ADR 0002). Its providers are
;;; fakes until Phases 3 to 6.

(defsystem "konbini.product"
  :description "Konbini: the default product system."
  :license "BSD-3-Clause"
  :depends-on ("konbini.app/full")
  :in-order-to ((test-op (test-op "konbini.product/tests"))))

(defsystem "konbini.product/tests"
  :description "Every product test system. `make test` runs this."
  :license "BSD-3-Clause"
  :in-order-to ((test-op (test-op "konbini.lib.test-support/tests"
                                  "konbini.lib.lifecycle/tests"
                                  "konbini.lib.config/tests"
                                  "konbini.lib.logging/tests"
                                  "konbini.lib.sqlite/tests"
                                  "konbini.lib.random/tests"
                                  "konbini.lib.uuidv7/tests"
                                  "konbini.lib.json/tests"
                                  "konbini.lib.identity/tests"
                                  "konbini.lib.http/tests"
                                  "konbini.lib.openapi/tests"
                                  "konbini.lib.idempotency/tests"
                                  "konbini.lib.deletion/tests"
                                  "konbini.lib.leases/tests"
                                  "konbini.service.koseki/tests"
                                  "konbini.app/tests"
                                  "konbini.service.spine-store/tests"
                                  "konbini.service.spine-echo/tests"
                                  "konbini.service.fake-koseki/tests"
                                  "konbini.service.fake-akaibu/tests"
                                  "konbini.service.fake-shimbun/tests"
                                  "konbini.service.fake-tenki/tests"))))
