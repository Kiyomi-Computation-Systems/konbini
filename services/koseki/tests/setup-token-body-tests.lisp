(in-package #:konbini.service.koseki.tests)

;;;; What the wire says of a setup token (services/koseki/src/http/setup-token-routes.lisp).

(define-test a-setup-token-is-shown-with-its-text-once-and-by-its-metadata-afterwards
  ;; FL-KOS-SECRET-01. WATCHED: the two times exchanged; the subject shown
  (let ((token (make-setup-token :id *canary-credential-id* :subject +store-subject+
                                 :issued-at +store-now+ :expires-at (+ 1000 +store-now+)
                                 :generation "t2"))
        (rest "\"created_at\":\"2026-09-13T14:25:31.482Z\",\"expires_at\":\"2026-09-13T14:25:32.482Z\",\"key_generation\":\"t2\"}"))
    (is equal (format nil "{\"id\":\"~A\",~A" *canary-credential-id* rest)
        (write-json (setup-token-metadata token)))
    (is equal (format nil "{\"id\":\"~A\",\"token\":\"abc\",~A" *canary-credential-id* rest)
        (write-json (issued-setup-token-body token "abc")))))

(define-test what-is-no-setup-token-has-no-body-and-is-not-shown
  ;; WATCHED: CHECK-TYPE in the place of the redacting check
  (let ((token (make-setup-token :id *canary-credential-id* :subject +store-subject+
                                 :generation "t2")))
    (redaction-each (setup-token-metadata m) (issued-setup-token-body m "abc")
                    (issued-setup-token-body token w))
    ;; FL-KOS-SECRET-01: the body of the 201 is refused where the metadata is stored
    (credential-refusal-is-silent
     "the body of the 201"
     (lambda () (not-replayable-response (issued-setup-token-body token "canary"))))))

(define-test two-operations-alone-ask-for-no-credential-and-neither-makes-an-account
  ;; ADR 0014 AC 1: "No HTTP operation creates an account for an unauthenticated caller". WATCHED:
  ;; GET /me made public
  (is equal '("accounts.createSession" "accounts.redeemPasswordSetup")
      (alexandria:mappend
       (lambda (manifest)
         (mapcar (lambda (operation) (getf operation :operation-id))
                 (remove :required (getf manifest :operations)
                         :key (lambda (operation)
                                (getf (getf operation :request) :authentication)))))
       (list (koseki-manifest) (koseki-administration-manifest)))))
