;;;; The full profile's facts (ADR 0002, "Profile selection" and AC 8 in the
;;;; wording of Phase 2 decision 22; ADR 0003, "Initial default mounts"). What
;;;; the built executable does is in scripts/tests/full-test.sh.

(in-package #:konbini.app.tests)

(defun fp-facts (spec)
  "(ID REQUIRED? DEFAULT-ENABLED? DATABASE? DEPENDS-ON CAPABILITIES) of SPEC,
CAPABILITIES as (ID DEFAULT-MOUNT)."
  (list (service-spec-id spec)
        (service-spec-required? spec)
        (service-spec-default-enabled? spec)
        (service-spec-database? spec)
        (service-spec-depends-on spec)
        (mapcar (lambda (capability)
                  (list (capability-spec-id capability)
                        (capability-spec-default-mount capability)))
                (service-spec-capabilities spec))))

(define-test the-full-profile-binds-a-provider-to-each-capability
  (let ((profile (konbini.app.full:make-full-profile)))
    (is eq :full (profile-id profile))
    (is equal
        '((:fake-koseki t t t () ((:accounts "/api/v1/accounts")))
          (:fake-akaibu nil t t (:fake-koseki) ((:archives "/api/v1/archives")))
          (:fake-shimbun nil t nil (:fake-koseki) ((:reader "/api/v1/reader")))
          (:fake-tenki nil t nil (:fake-koseki) ((:weather "/api/v1/weather"))))
        (mapcar #'fp-facts (profile-services profile)))))

(define-test the-full-profile-has-one-deletion-participant
  (is equal '((:fake-akaibu "archives"))
      (mapcar (lambda (spec)
                (list (service-spec-id spec)
                      (service-spec-deletion-participant spec)))
              (profile-participants (konbini.app.full:make-full-profile)))))

(define-test each-database-owner-of-the-full-profile-has-its-own-history
  "CD-61: an operator command reaches the history of each database owner, and
no other service has one."
  (dolist (spec (profile-services (konbini.app.full:make-full-profile)))
    (let ((registry (konbini.app::service-spec-migration-registry spec)))
      (is eq (service-spec-database? spec) (and registry t) "~A" (service-spec-id spec))))
  (let ((registries
          (mapcar (lambda (spec) (funcall (konbini.app::service-spec-migration-registry spec)))
                  (remove-if-not #'service-spec-database?
                                 (profile-services (konbini.app.full:make-full-profile))))))
    (is = 2 (length registries))
    (false (equalp (first registries) (second registries)))))

(define-test the-full-profile-has-eight-legal-enablements
  "Each subset of the three optional services, koseki always among them."
  (let ((enablements (profile-enablements (konbini.app.full:make-full-profile))))
    (is = 8 (length enablements))
    (true (every (lambda (ids) (member :fake-koseki ids)) enablements))))

(define-test making-the-full-profile-twice-makes-two-values
  (false (eq (konbini.app.full:make-full-profile) (konbini.app.full:make-full-profile))))
