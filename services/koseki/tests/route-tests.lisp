(in-package #:konbini.service.koseki.tests)

(define-test the-manifest-is-readable-and-declares-what-adr-0014-lists
  (let ((operations (konbini.lib.http:manifest-operations
                     (konbini.lib.http:read-route-manifest (koseki-manifest)))))
    (is equal '("accounts.createSession" "accounts.listSessions" "accounts.getCurrentSession"
                "accounts.rotateSession" "accounts.deleteSession" "accounts.getOwnAccount"
                "accounts.updateOwnAccount" "accounts.changePassword")
        (mapcar #'konbini.lib.http:operation-id operations))
    (is eq :none (konbini.lib.http:operation-authentication (first operations)))
    (is eq :after-parse (konbini.lib.http:operation-budget (first operations)))
    ;; ADR 0014: "They take no Idempotency-Key"
    (false (find :accepted operations :key #'konbini.lib.http:operation-idempotency-key))
    ;; the one operation without authentication, and those that a session alone may ask
    (is equal '("accounts.createSession")
        (mapcar #'konbini.lib.http:operation-id
                (remove :required operations :key #'konbini.lib.http:operation-authentication)))
    (is equal '("accounts.getCurrentSession" "accounts.rotateSession" "accounts.deleteSession"
                "accounts.changePassword")
        (mapcar #'konbini.lib.http:operation-id
                (remove :session operations :key #'konbini.lib.http:operation-principal
                                            :test-not #'eq)))
    (is eq :after-validation (konbini.lib.http:operation-budget (car (last operations))))))

(define-test the-administration-manifest-declares-accounts-and-the-rules-for-a-token
  ;; ADR 0014, "Administration API" and "Operations that require a session"
  (let ((operations (konbini.lib.http:manifest-operations
                     (konbini.lib.http:read-route-manifest (koseki-administration-manifest)))))
    (is equal '("accounts.listSubjects" "accounts.getSubject" "accounts.updateSubject")
        (mapcar #'konbini.lib.http:operation-id operations))
    (true (every (lambda (operation)
                   (and (eq :administration (konbini.lib.http:operation-kind operation))
                        (eq :required (konbini.lib.http:operation-authentication operation))))
                 operations))
    (is equal '(((:member-contains "permissions" "admin"))
                ((:own-subject "subject_id") (:member-present "login_name"))
                ((:own-subject "subject_id") (:member-present "permissions")))
        (konbini.lib.http:operation-token-rules (third operations)))))
