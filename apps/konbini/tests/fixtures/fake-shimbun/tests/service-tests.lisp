(in-package #:konbini.service.fake-shimbun.tests)

;;;; The service without HTTP.

(define-test the-service-declares-no-key-of-its-own
  (is equal '() (fake-shimbun-declarations "fake-shimbun")))

(define-test health-follows-the-start-and-the-release
  (let ((service (service-at))
        (ledger (make-handle-ledger)))
    (is eq nil (multiple-value-list (preflight-service! service (open-context))))
    (is equal '(:not-started) (health-reasons (service-health service)))
    (start-service! service (open-context) ledger)
    (true (health-ready? (service-health service)))
    (drain-service! service)
    (stop-service! service (open-context))
    (release-handles! ledger)
    (is equal '() (ledger-held-kinds ledger))
    (is equal '(:not-started) (health-reasons (service-health service)))))

(define-test two-services-share-nothing
  (let ((a (service-at))
        (b (service-at))
        (ledger (make-handle-ledger)))
    (start-service! a (open-context) ledger)
    (is equal '(:not-started) (health-reasons (service-health b)))
    (release-handles! ledger)))
