(in-package #:konbini.service.koseki.tests)

(defun route-ids-of (value reader operations)
  "The identifiers of those of OPERATIONS of which READER gives VALUE."
  (mapcar #'konbini.lib.http:operation-id
          (remove value operations :key reader :test-not #'eq)))

(define-test the-manifest-is-readable-and-declares-what-adr-0014-lists
  (let ((operations (konbini.lib.http:manifest-operations
                     (konbini.lib.http:read-route-manifest (koseki-manifest)))))
    (is equal '("accounts.createSession" "accounts.listSessions" "accounts.getCurrentSession"
                "accounts.rotateSession" "accounts.deleteSession" "accounts.getOwnAccount"
                "accounts.updateOwnAccount" "accounts.changePassword" "accounts.deleteOwnAccount"
                "accounts.redeemPasswordSetup" "accounts.listApiTokens" "accounts.createApiToken"
                "accounts.getApiToken" "accounts.rotateApiToken" "accounts.deleteApiToken")
        (mapcar #'konbini.lib.http:operation-id operations))
    ;; ADR 0014, "Idempotency and retries": the two that hand out a token
    (is equal '("accounts.createApiToken" "accounts.rotateApiToken")
        (route-ids-of :accepted #'konbini.lib.http:operation-idempotency-key operations))
    ;; ADR 0014 AC 1: those without authentication, and those that a session alone may ask
    (is equal '("accounts.createSession" "accounts.redeemPasswordSetup")
        (route-ids-of :none #'konbini.lib.http:operation-authentication operations))
    (is equal '("accounts.getCurrentSession" "accounts.rotateSession" "accounts.deleteSession"
                "accounts.changePassword" "accounts.deleteOwnAccount" "accounts.createApiToken"
                "accounts.rotateApiToken" "accounts.deleteApiToken")
        (route-ids-of :session #'konbini.lib.http:operation-principal operations))
    (is equal '("accounts.createSession" "accounts.redeemPasswordSetup")
        (route-ids-of :after-parse #'konbini.lib.http:operation-budget operations))
    (is equal '("accounts.changePassword" "accounts.deleteOwnAccount")
        (route-ids-of :after-validation #'konbini.lib.http:operation-budget operations))))

(define-test the-administration-manifest-declares-accounts-and-the-rules-for-a-token
  ;; ADR 0014, "Administration API" and "Operations that require a session"
  (let ((operations (konbini.lib.http:manifest-operations
                     (konbini.lib.http:read-route-manifest (koseki-administration-manifest)))))
    (is equal '("accounts.listSubjects" "accounts.getSubject" "accounts.updateSubject"
                "accounts.createSubject" "accounts.replaceSubjectState"
                "accounts.createPasswordSetup" "accounts.listSubjectSessions"
                "accounts.deleteSubjectSession" "accounts.listSubjectApiTokens"
                "accounts.deleteSubjectApiToken" "accounts.listAuditEvents"
                "accounts.requestDeletion" "accounts.listDeletionOperations"
                "accounts.getDeletionOperation" "accounts.resumeDeletion")
        (mapcar #'konbini.lib.http:operation-id operations))
    (true (every (lambda (operation)
                   (and (eq :administration (konbini.lib.http:operation-kind operation))
                        (eq :required (konbini.lib.http:operation-authentication operation))))
                 operations))
    (is equal '("accounts.createSubject" "accounts.createPasswordSetup" "accounts.requestDeletion"
                "accounts.resumeDeletion")
        (route-ids-of :accepted #'konbini.lib.http:operation-idempotency-key operations))
    (is equal '("accounts.createPasswordSetup" "accounts.requestDeletion")
        (route-ids-of :session #'konbini.lib.http:operation-principal operations))
    (is equal '("accounts.updateSubject" "accounts.replaceSubjectState")
        (route-ids-of :required #'konbini.lib.http:operation-validator operations))
    (is equal '(("accounts.listSubjects") ("accounts.getSubject")
                ("accounts.updateSubject"
                 ((:member-contains "permissions" "admin"))
                 ((:own-subject "subject_id") (:member-present "login_name"))
                 ((:own-subject "subject_id") (:member-present "permissions")))
                ("accounts.createSubject" ((:member-contains "permissions" "admin")))
                ("accounts.replaceSubjectState"
                 ((:member-equals "state" "active")) ((:own-subject "subject_id")))
                ("accounts.createPasswordSetup") ("accounts.listSubjectSessions")
                ("accounts.deleteSubjectSession" ((:own-subject "subject_id")))
                ("accounts.listSubjectApiTokens")
                ("accounts.deleteSubjectApiToken" ((:own-subject "subject_id")))
                ("accounts.listAuditEvents") ("accounts.requestDeletion")
                ("accounts.listDeletionOperations") ("accounts.getDeletionOperation")
                ("accounts.resumeDeletion"))
        (mapcar (lambda (operation)
                  (cons (konbini.lib.http:operation-id operation)
                        (konbini.lib.http:operation-token-rules operation)))
                operations))))
