;;; The product convenience systems (ADR 0002). This file holds no source.
;;; konbini.product will depend on konbini.app/full once that profile
;;; exists; until then it aggregates tests only.

(defsystem "konbini.product"
  :description "Konbini: the default product system."
  :license "BSD-3-Clause"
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
                                  "konbini.app/tests"
                                  "konbini.service.spine-store/tests"
                                  "konbini.service.spine-echo/tests"))))
