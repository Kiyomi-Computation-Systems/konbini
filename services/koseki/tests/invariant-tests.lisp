(in-package #:konbini.service.koseki.tests)

;;;; Every check of the invariant verifier reports a database that breaks it.

(defun invariant-phc (parameters)
  "A well-formed hash of no password, under PARAMETERS."
  (format nil "$argon2id$v=19$~A$MDEyMzQ1Njc4OWFiY2RlZg$~A" parameters
          (make-string 43 :initial-element #\A)))

(defun invariant-uuid (number)
  (format nil "0199d0c5-7a10-7c3e-9f10-~12,'0D" number))

(defun invariant-event (number kind &key subject resource actor)
  "The statement that inserts the event NUMBER. SUBJECT, RESOURCE and ACTOR are numbers."
  (flet ((identifier (number)
           (if number (format nil "'~A'" (invariant-uuid number)) "NULL")))
    (format nil "INSERT INTO audit_events VALUES (~A, '~A', 'succeeded', ~A, ~A, ~A, NULL, 1)"
            (identifier number) kind (identifier subject) (identifier resource)
            (identifier actor))))

(defparameter *invariant-sound-rows*
  (list
    "INSERT INTO accounts VALUES ('s-1', 'hana', 'Hana', 'active', 1, 1, 1)"
    "INSERT INTO accounts VALUES ('s-2', 'taro', 'Taro', 'disabled', 4, 1, 9)"
    "INSERT INTO accounts VALUES ('s-3', 'yuki', 'Yuki', 'deletion-pending', 2, 1, 9)"
    "INSERT INTO accounts VALUES ('s-5', 'ume', 'Ume', 'active', 1, 1, 1)"
    ;; an account that is being deleted at each point of the work, and one that is deleted
    "INSERT INTO accounts VALUES ('s-7', 'kei', 'Kei', 'deletion-pending', 2, 1, 9)"
    "INSERT INTO accounts VALUES ('s-8', 'rui', 'Rui', 'deletion-pending', 2, 1, 9)"
    "INSERT INTO deletion_operations VALUES ('d-3', 's-3', 'owner', 'leased', 2, 0, 1, NULL, NULL, 'a token', 300000, 'a generation', 1, NULL)"
    "INSERT INTO deletion_operations VALUES ('d-7', 's-7', 'administrator', 'retry', 1, 0, 0, 60000, 'database_unavailable', NULL, NULL, NULL, 1, NULL)"
    "INSERT INTO deletion_operations VALUES ('d-8', 's-8', 'administrator', 'blocked', 5, 5, 0, NULL, 'finalization_failed', NULL, NULL, NULL, 1, NULL)"
    "INSERT INTO deletion_participants VALUES ('d-3', 'archives', 'acknowledged', 0, 1)"
    "INSERT INTO deletion_participants VALUES ('d-3', 'reader', 'not_in_build', 1, 1)"
    "INSERT INTO deletion_participants VALUES ('d-7', 'archives', 'unacknowledged', 1, NULL)"
    (format nil "INSERT INTO deletion_operations VALUES ('~A', '~A', 'administrator', 'completed', 1, 0, 0, NULL, NULL, NULL, NULL, NULL, 1, 9)"
            (invariant-uuid 14) (invariant-uuid 13))
    (format nil "INSERT INTO deletion_participants VALUES ('~A', 'archives', 'acknowledged', 0, 9)"
            (invariant-uuid 14))
    (format nil "INSERT INTO tombstones VALUES ('~A', '~A', 9)" (invariant-uuid 13)
            (invariant-uuid 14))
    (format nil "INSERT INTO audit_events VALUES ('~A', 'deletion_finalized', 'succeeded', '~A', '~A', NULL, NULL, 9)"
            (invariant-uuid 15) (invariant-uuid 13) (invariant-uuid 14))
    "INSERT INTO account_permissions VALUES ('s-1', 'admin')"
    (format nil "INSERT INTO password_credentials VALUES ('s-1', '~A', 1)"
            (invariant-phc "m=65536,t=3,p=4"))
    (format nil "INSERT INTO password_credentials VALUES ('s-2', '~A', 3)"
            (invariant-phc "m=65536,t=2,p=1"))
    (format nil "INSERT INTO password_credentials SELECT column1, '~A', 1 FROM (VALUES ('s-3'), ('s-5'))"
            (invariant-phc "m=65536,t=3,p=4"))
    ;; one active, one revoked of a disabled account and one of an account that is going, whose
    ;; last use is before its issue: a clock set back
    "INSERT INTO sessions VALUES ('e-5', 's-5', zeroblob(32), 's2', 1, 1, NULL)"
    "INSERT INTO sessions VALUES ('e-2', 's-2', zeroblob(32), 's1', 1, 5, 9)"
    "INSERT INTO sessions VALUES ('e-3', 's-3', zeroblob(32), 's2', 7, 5, 9)"
    ;; an event outlives its account, so these name nobody above
    (invariant-event 1 "account_provisioned" :subject 11)
    (invariant-event 2 "session_issued" :subject 11 :resource 12 :actor 11)
    (invariant-event 3 "password_rehashed" :resource 12)
    ;; the one kind that may be about nobody (the owner, 2026-12-31)
    (invariant-event 4 "verifier_key_changed")
    ;; the revoked session of s-2 is of a generation that was retired since
    "INSERT INTO verifier_key_generations VALUES ('session', 's2', zeroblob(32), 1)"
    "INSERT INTO verifier_key_generations VALUES ('token', 't1', zeroblob(32), 1)"
    "INSERT INTO verifier_key_generations VALUES ('token', 't2', zeroblob(32), 5)"
    "INSERT INTO idempotency_records VALUES ('s-1', 'POST', '/subjects', 'o', 'k', zeroblob(32), 1, 201, '[]', NULL, NULL)")
  "Rows that break nothing.")

(defparameter *invariant-owner-rows*
  (flet ((session (number revoked-at)
           (format nil "INSERT INTO sessions VALUES ('~A', '~A', zeroblob(32), 's2', 5, 5, ~A)"
                   (invariant-uuid number) (invariant-uuid 20) revoked-at)))
    (list
     (format nil "INSERT INTO accounts VALUES ('~A', 'sora', 'Sora', 'active', 2, 1, 5)"
             (invariant-uuid 20))
     (format nil "INSERT INTO password_credentials VALUES ('~A', '~A', 2)" (invariant-uuid 20)
             (invariant-phc "m=65536,t=3,p=4"))
     ;; signed in twice in one millisecond, before and after the password was changed in it: the
     ;; first session was rotated and ended with the change, the second was rotated, and one more
     ;; stands since a third sign-in
     (session 31 5) (session 32 5) (session 33 5) (session 34 "NULL") (session 35 "NULL")
     (session 36 9)
     (invariant-event 41 "session_issued" :subject 20 :resource 31 :actor 20)
     (invariant-event 42 "session_rotated" :subject 20 :resource 32 :actor 20)
     (invariant-event 43 "password_changed" :subject 20 :actor 20)
     (invariant-event 44 "session_issued" :subject 20 :resource 33 :actor 20)
     (invariant-event 45 "session_rotated" :subject 20 :resource 34 :actor 20)
     (invariant-event 46 "session_issued" :subject 20 :resource 35 :actor 20)
     (invariant-event 47 "account_changed" :subject 20 :actor 11)
     (invariant-event 48 "session_issued" :subject 20 :resource 36 :actor 20)
     (invariant-event 49 "session_revoked" :subject 20 :resource 36 :actor 11)
     "UPDATE audit_events SET occurred_at_ms = 5 WHERE id > '0199d0c5-7a10-7c3e-9f10-000000000040'"))
  "One account with a history of the commands of a signed-in owner, that breaks nothing beside the
rows of *INVARIANT-SOUND-ROWS*.")

(defparameter *invariant-plants*
  `(("login-name-unique" ("s-1" "s-4")
     "INSERT INTO accounts VALUES ('s-4', 'hana', 'Other', 'active', 1, 1, 1)")
    ("one-account-per-subject" ("s-2" "s-2")
     "INSERT INTO accounts VALUES ('s-2', 'other', 'Other', 'active', 1, 1, 1)")
    ("account-state-known" ("s-2") "UPDATE accounts SET state = 'deleted' WHERE subject = 's-2'")
    ("account-state-known" ("s-2") "UPDATE accounts SET state = NULL WHERE subject = 's-2'")
    ("account-revision-positive" ("s-2")
     "UPDATE accounts SET revision = 0 WHERE subject = 's-2'")
    ("account-revision-positive" ("s-2")
     "UPDATE accounts SET revision = NULL WHERE subject = 's-2'")
    ("account-revision-positive" ("s-2")
     "UPDATE accounts SET revision = 'abc' WHERE subject = 's-2'")
    ("account-has-subject" ()
     "INSERT INTO accounts VALUES (NULL, 'other', 'Other', 'active', 1, 1, 1)")
    ("account-has-login-name" ("s-2")
     "UPDATE accounts SET login_name = NULL WHERE subject = 's-2'")
    ("account-has-display-name" ("s-2")
     "UPDATE accounts SET display_name = NULL WHERE subject = 's-2'")
    ("permission-has-account" ("s-9") "INSERT INTO account_permissions VALUES ('s-9', 'admin')")
    ("password-has-account" ("s-9")
     "INSERT INTO password_credentials SELECT 's-9', phc, 1 FROM password_credentials WHERE subject = 's-1'")
    ("one-password-per-account" ("s-2" "s-2")
     "INSERT INTO password_credentials SELECT 's-2', phc, 1 FROM password_credentials WHERE subject = 's-1'")
    ("password-version-positive" ("s-2")
     "UPDATE password_credentials SET version = 0 WHERE subject = 's-2'")
    ("password-version-positive" ("s-2")
     "UPDATE password_credentials SET version = 'abc' WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = 'a password' WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = '$argon2id$two' WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = replace(phc, 'argon2id', 'argon2i') WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = replace(phc, 'm=65536', 'm=65537') WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = NULL WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = zeroblob(8) WHERE subject = 's-2'")
    ("password-phc-acceptable" ("s-2")
     "UPDATE password_credentials SET phc = 7 WHERE subject = 's-2'")
    ("idempotency-record-has-account" ("s-9")
     "UPDATE idempotency_records SET subject = 's-9'")
    ("session-has-id" ("s-2") "UPDATE sessions SET id = NULL WHERE id = 'e-2'")
    ("one-session-per-id" ("s-2" "s-5") "UPDATE sessions SET id = 'e-5' WHERE id = 'e-2'")
    ("session-has-account" ("s-9") "UPDATE sessions SET subject = 's-9' WHERE id = 'e-2'")
    ("session-has-account" ("s-9") "UPDATE sessions SET subject = 's-9' WHERE id = 'e-5'")
    ("session-has-account" () "UPDATE sessions SET subject = NULL WHERE id = 'e-2'")
    ("active-session-has-active-account" ("s-2")
     "UPDATE sessions SET revoked_at_ms = NULL WHERE id = 'e-2'")
    ("active-session-has-active-account" ("s-3")
     "UPDATE sessions SET revoked_at_ms = NULL WHERE id = 'e-3'")
    ("session-account-has-password" ("s-5")
     "DELETE FROM password_credentials WHERE subject = 's-5'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = zeroblob(31) WHERE id = 'e-2'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = zeroblob(33) WHERE id = 'e-2'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = 'abcdefghijklmnopqrstuvwxyz012345' WHERE id = 'e-2'")
    ("session-verifier-is-32-octets" ("s-2")
     "UPDATE sessions SET verifier = NULL WHERE id = 'e-2'")
    ("session-names-its-key-generation" ("s-2")
     "UPDATE sessions SET generation = '' WHERE id = 'e-2'")
    ("session-names-its-key-generation" ("s-2")
     "UPDATE sessions SET generation = NULL WHERE id = 'e-2'")
    ("session-times-are-times" ("s-2")
     "UPDATE sessions SET issued_at_ms = NULL WHERE id = 'e-2'")
    ("session-times-are-times" ("s-2")
     "UPDATE sessions SET last_used_at_ms = 'abc' WHERE id = 'e-2'")
    ("session-times-are-times" ("s-2")
     "UPDATE sessions SET revoked_at_ms = 'abc' WHERE id = 'e-2'")
    ("event-has-id" () "UPDATE audit_events SET id = NULL WHERE kind = 'session_issued'")
    ("one-event-per-id"
     ("0199d0c5-7a10-7c3e-9f10-000000000001" "0199d0c5-7a10-7c3e-9f10-000000000001")
     "UPDATE audit_events SET id = '0199d0c5-7a10-7c3e-9f10-000000000001' WHERE kind = 'session_issued'")
    ("event-is-about-something" ("0199d0c5-7a10-7c3e-9f10-000000000001")
     "UPDATE audit_events SET subject = NULL WHERE kind = 'account_provisioned'")
    ("event-is-about-something" ("0199d0c5-7a10-7c3e-9f10-000000000003")
     "UPDATE audit_events SET resource = NULL WHERE kind = 'password_rehashed'")
    ("event-is-about-something" ("0199d0c5-7a10-7c3e-9f10-000000000004")
     "UPDATE audit_events SET kind = 'account_provisioned' WHERE kind = 'verifier_key_changed'")
    ("event-kind-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET kind = 'session-issued' WHERE kind = 'session_issued'")
    ("event-kind-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET kind = NULL WHERE kind = 'session_issued'")
    ("event-outcome-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET outcome = 'failed' WHERE kind = 'session_issued'")
    ("event-outcome-known" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET outcome = NULL WHERE kind = 'session_issued'")
    ("event-has-time" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET occurred_at_ms = NULL WHERE kind = 'session_issued'")
    ("event-has-time" ("0199d0c5-7a10-7c3e-9f10-000000000002")
     "UPDATE audit_events SET occurred_at_ms = 'abc' WHERE kind = 'session_issued'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET id = 'hana' WHERE kind = 'session_issued'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET subject = 'hana' WHERE kind = 'account_provisioned'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET resource = 'hana' WHERE kind = 'session_issued'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET actor = 'hana' WHERE kind = 'account_provisioned'")
    ("event-identifiers-opaque" ()
     "UPDATE audit_events SET request_id = 'hana' WHERE kind = 'session_issued'")
    ,@(mapcar (lambda (plant)
                `(,(first plant) ()
                  ,(format nil "UPDATE verifier_key_generations SET ~A WHERE generation = 't1'"
                           (second plant))))
              '(("generation-purpose-known" "purpose = 'other'")
                ("generation-purpose-known" "purpose = NULL")
                ("generation-label-well-formed" "generation = ''")
                ("generation-label-well-formed" "generation = NULL")
                ("generation-label-well-formed" "generation = 'a key'")
                ("generation-label-well-formed" "generation = zeroblob(2)")
                ("generation-label-well-formed" "generation = 'a23456789012345678901234567890123'")
                ("generation-digest-is-32-octets" "digest = zeroblob(31)")
                ("generation-digest-is-32-octets" "digest = zeroblob(33)")
                ("generation-digest-is-32-octets" "digest = 'abcdefghijklmnopqrstuvwxyz012345'")
                ("generation-digest-is-32-octets" "digest = NULL")
                ("generation-has-time" "accepted_at_ms = NULL")
                ("generation-has-time" "accepted_at_ms = 'abc'")
                ("generation-stored-once" "generation = 't2'")))
    ("two-generations-per-purpose-at-most" ()
     "INSERT INTO verifier_key_generations VALUES ('token', 't3', zeroblob(32), 5)")
    ("generations-of-both-purposes-or-none" ()
     "DELETE FROM verifier_key_generations WHERE purpose = 'token'")
    ("generations-of-both-purposes-or-none" ()
     "DELETE FROM verifier_key_generations WHERE purpose = 'session'")
    ("key-change-has-no-actor-and-no-request" ("0199d0c5-7a10-7c3e-9f10-000000000004")
     "UPDATE audit_events SET actor = '0199d0c5-7a10-7c3e-9f10-000000000011' WHERE kind = 'verifier_key_changed'")
    ("key-change-has-no-actor-and-no-request" ("0199d0c5-7a10-7c3e-9f10-000000000004")
     "UPDATE audit_events SET request_id = '0199d0c5-7a10-7c3e-9f10-000000000011' WHERE kind = 'verifier_key_changed'")
    ("no-active-admin" () "UPDATE accounts SET state = 'disabled' WHERE subject = 's-1'")
    ("no-active-admin" () "DELETE FROM account_permissions")
    ("no-active-admin" () "DELETE FROM password_credentials WHERE subject = 's-1'"))
  "Each a check, the subjects it must name and the statement that breaks it.")

(defparameter *invariant-owner-plants*
  (flet ((uuid (number) (invariant-uuid number)))
    (let ((owner (list (uuid 20))))
      `(("account-login-name-normalized" ,owner
         "UPDATE accounts SET login_name = 'Sora' WHERE login_name = 'sora'")
        ("account-login-name-normalized" ,owner
         "UPDATE accounts SET login_name = 'so ra' WHERE login_name = 'sora'")
        ;; an e and its accent as two code points
        ("account-display-name-normalized" ,owner
         "UPDATE accounts SET display_name = 'Ame' || char(769) || 'lie' WHERE login_name = 'sora'")
        ("account-display-name-normalized" ,owner
         "UPDATE accounts SET display_name = '  ' WHERE login_name = 'sora'")
        ("account-permission-known" ,owner
         ,(format nil "INSERT INTO account_permissions VALUES ('~A', 'reader')" (uuid 20)))
        ("account-permission-known" ,owner
         ,(format nil "INSERT INTO account_permissions VALUES ('~A', NULL)" (uuid 20)))
        ;; a second event, or an advance that was not written
        ("account-revision-covers-its-events" ,owner
         ,(invariant-event 50 "account_changed" :subject 20 :actor 11))
        ("account-revision-covers-its-events" ,owner
         "UPDATE accounts SET revision = 1 WHERE login_name = 'sora'")
        ("password-version-covers-its-events" ,owner
         ,(invariant-event 50 "password_rehashed" :subject 20 :actor 20))
        ("password-version-covers-its-events" ,owner
         ,(format nil "UPDATE password_credentials SET version = 1 WHERE subject = '~A'"
                  (uuid 20)))
        ;; the predecessor of a rotation that stays active
        ("sign-in-has-one-active-session" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 33))
         ;; as many sign-ins of that millisecond as have an active session: one more would hide it
         ,(format nil "UPDATE audit_events SET occurred_at_ms = 4 WHERE id IN ('~A', '~A')"
                  (uuid 41) (uuid 48)))
        ("no-active-session-from-before-a-password-change" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 31)))
        ("no-active-session-from-before-a-password-change" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 32)))
        ;; a session issued between two changes of the password is from before the later one
        ("no-active-session-from-before-a-password-change" (,(uuid 20) ,(uuid 20))
         ,(invariant-event 50 "password_changed" :subject 20 :actor 20)
         ,(format nil "UPDATE password_credentials SET version = 3 WHERE subject = '~A'" (uuid 20)))
        ;; and so of two disablements: the one session that stands was signed in between them
        ("no-active-session-from-before-a-disablement" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = 9 WHERE id IN ('~A', '~A')"
                  (uuid 34) (uuid 35))
         ,(invariant-event 50 "account_disabled" :subject 20 :actor 11)
         ,(format nil "INSERT INTO sessions VALUES ('~A', '~A', zeroblob(32), 's2', 5, 5, NULL)"
                  (uuid 37) (uuid 20))
         ,(invariant-event 51 "session_issued" :subject 20 :resource 37 :actor 20)
         ,(invariant-event 52 "account_disabled" :subject 20 :actor 11)
         ,(format nil "UPDATE accounts SET revision = 4 WHERE subject = '~A'" (uuid 20)))
        ;; the successor of a rotation, whose one event is of the rotation
        ("no-active-session-from-before-a-disablement" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = 9 WHERE id = '~A'" (uuid 35))
         ,(invariant-event 50 "account_disabled" :subject 20 :actor 11)
         ,(format nil "UPDATE accounts SET revision = 3 WHERE subject = '~A'" (uuid 20)))
        ("session-with-revocation-event-is-revoked" ,owner
         ,(format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'" (uuid 36)))
        ,@(mapcar (lambda (number kind)
                    `("event-has-its-actor" (,(uuid number))
                      ,(format nil "UPDATE audit_events SET actor = '~A' WHERE id = '~A' AND kind = '~A'"
                               (uuid 11) (uuid number) kind)))
                  '(41 42) '("session_issued" "session_rotated"))
        ;; the violating rows of before a redemption had an event: PWD-07 by another, and by nobody
        ,@(mapcar (lambda (actor)
                    `("password-change-has-its-actor-or-its-setup-token" (,(uuid 43))
                      ,(format nil "UPDATE audit_events SET actor = ~A WHERE id = '~A'" actor
                               (uuid 43))))
                  (list (format nil "'~A'" (uuid 11)) "NULL"))
        ,@(mapcar (lambda (number)
                    `("event-has-its-actor" (,(uuid number))
                      ,(format nil "UPDATE audit_events SET actor = NULL WHERE id = '~A'"
                               (uuid number))))
                  '(42 47 49))
        ("event-has-its-actor" (,(uuid 50))
         ,(invariant-event 50 "password_rehashed" :subject 11 :actor 20))
        ,@(mapcar (lambda (number)
                    `("session-event-names-session-and-account" (,(uuid number))
                      ,(format nil "UPDATE audit_events SET resource = NULL WHERE id = '~A'"
                               (uuid number))))
                  '(41 45 49))
        ("session-event-names-session-and-account" (,(uuid 49))
         ,(format nil "UPDATE audit_events SET subject = NULL WHERE id = '~A'" (uuid 49))))))
  "As *INVARIANT-PLANTS*, over *INVARIANT-OWNER-ROWS* too, and with one statement or more.")

(defparameter *invariant-token-rows*
  (flet ((uuid (number) (invariant-uuid number)))
    (append
     (list
      ;; an account made over the API, without a password at first; disabled and enabled since
      (format nil "INSERT INTO accounts VALUES ('~A', 'ren', 'Ren', 'active', 3, 1, 6)" (uuid 60))
      (format nil "INSERT INTO password_credentials VALUES ('~A', '~A', 1)" (uuid 60)
              (invariant-phc "m=65536,t=3,p=4")))
     ;; one redeemed, one revoked by the disabling, and one that stands
     (mapcar (lambda (number consumed revoked)
               (format nil "INSERT INTO password_setup_tokens VALUES ('~A', '~A', zeroblob(32), 't2', 2, 9, ~A, ~A)"
                       (uuid number) (uuid 60) consumed revoked))
             '(61 64 69) '(5 "NULL" "NULL") '("NULL" 6 "NULL"))
     (mapcar (lambda (number issued revoked)
               (format nil "INSERT INTO sessions VALUES ('~A', '~A', zeroblob(32), 's2', ~D, ~:*~D, ~A)"
                       (uuid number) (uuid 60) issued revoked))
             '(62 65) '(5 7) '(6 "NULL"))
     ;; one revoked by the disabling, one rotated, its successor, and one revoked by itself. A clock
     ;; set back put a last use before the issue
     (mapcar (lambda (number label last-used expires revoked)
               (format nil "INSERT INTO api_tokens VALUES ('~A', '~A', ~A, zeroblob(32), 't2', 5, ~A, ~A, ~A)"
                       (uuid number) (uuid 60) label last-used expires revoked))
             '(63 66 67 68) '("NULL" "'laptop'" "'laptop'" "'laptop'") '("NULL" 4 "NULL" 8)
             '("NULL" 100 100 "NULL") '(6 8 "NULL" 8))
     (mapcar (lambda (number)
               (format nil "INSERT INTO api_token_permissions VALUES ('~A', 'admin')" (uuid number)))
             '(66 67))
     (mapcar (lambda (event)
               (destructuring-bind (number kind resource actor) event
                 (invariant-event number kind :subject 60 :resource resource :actor actor)))
             '((70 "account_provisioned" nil 11) (71 "setup_token_issued" 61 11)
               (72 "password_changed" 61 nil) (73 "session_issued" 62 60)
               (74 "api_token_issued" 63 60) (75 "setup_token_issued" 64 11)
               (76 "account_disabled" nil 11) (77 "account_enabled" nil 11)
               (78 "session_issued" 65 60) (79 "api_token_issued" 66 60)
               (80 "api_token_rotated" 67 60) (81 "api_token_issued" 68 60)
               (82 "api_token_revoked" 68 11) (83 "setup_token_issued" 69 11)))
     (list
      "INSERT INTO idempotency_records VALUES ('s-1', 'POST', '/subjects', 'o', 'k-2', zeroblob(32), 1, 201, '[]', 'application/json', CAST('{}' AS BLOB))"
      (format nil "INSERT INTO idempotency_record_subjects VALUES ('~A', 's-1', 'POST', '/subjects', 'o', 'k-2', 1)"
              (uuid 60)))))
  "One account with a history of setup tokens and API tokens, that breaks nothing beside the rows of
*INVARIANT-SOUND-ROWS*.")

(defparameter *invariant-token-plants*
  (labels ((uuid (number) (invariant-uuid number))
           (change (table number change)
             (format nil "UPDATE ~A SET ~A WHERE id = '~A'" table change (uuid number)))
           (setup-token (number subject &key (issued 2) (expires 9) (consumed "NULL")
                                          (revoked "NULL"))
             (format nil "INSERT INTO password_setup_tokens VALUES ('~A', '~A', zeroblob(32), 't2', ~A, ~A, ~A, ~A)"
                     (uuid number) subject issued expires consumed revoked))
           (api-token (number subject revoked)
             (format nil "INSERT INTO api_tokens VALUES ('~A', '~A', NULL, zeroblob(32), 't2', 5, NULL, NULL, ~A)"
                     (uuid number) subject revoked)))
    (let ((ren (list (uuid 60)))
          (no-password "INSERT INTO accounts VALUES ('s-6', 'mio', 'Mio', 'active', 1, 1, 1)")
          (second-version (format nil "UPDATE password_credentials SET version = 2 WHERE subject = '~A'"
                                  (uuid 60)))
          (no-session (change "sessions" 65 "revoked_at_ms = 9")))
      `(;; what the two tables have in common, of a row that has ended
        ,@(alexandria:mappend
           (lambda (what table ended other)
             (flet ((name (control) (format nil control what)))
               `((,(name "~A-has-id") ,ren ,(change table ended "id = NULL"))
                 (,(name "one-~A-per-id") (,@ren ,@ren)
                  ,(change table ended (format nil "id = '~A'" (uuid other))))
                 (,(name "~A-has-account") ("s-9") ,(change table ended "subject = 's-9'"))
                 (,(name "~A-has-account") ("s-9") ,(change table other "subject = 's-9'"))
                 ,@(mapcar (lambda (value)
                             `(,(name "~A-verifier-is-32-octets") ,ren
                               ,(change table ended (format nil "verifier = ~A" value))))
                           '("zeroblob(31)" "zeroblob(33)" "'abcdefghijklmnopqrstuvwxyz012345'"
                             "NULL"))
                 ,@(mapcar (lambda (value)
                             `(,(name "~A-names-its-key-generation") ,ren
                               ,(change table ended (format nil "generation = ~A" value))))
                           '("''" "NULL"))
                 ,@(mapcar (lambda (change)
                             `(,(name "~A-times-are-times") ,ren ,(change table ended change)))
                           '("issued_at_ms = NULL" "expires_at_ms = 'abc'" "revoked_at_ms = 'abc'"))
                 (,(name "~A-expires-after-its-issue") ,ren
                  ,(change table ended "expires_at_ms = issued_at_ms")))))
           '("setup-token" "api-token") '("password_setup_tokens" "api_tokens") '(64 63) '(69 67))
        ("setup-token-times-are-times" ,ren
         ,(change "password_setup_tokens" 64 "expires_at_ms = NULL"))
        ("setup-token-times-are-times" ,ren
         ,(change "password_setup_tokens" 61 "consumed_at_ms = 'abc'"))
        ("api-token-times-are-times" ,ren ,(change "api_tokens" 63 "last_used_at_ms = 'abc'"))
        ("setup-token-has-one-end" ,ren ,(change "password_setup_tokens" 61 "revoked_at_ms = 5"))
        ("one-active-setup-token-per-account" ,ren ,(setup-token 85 (uuid 60)))
        ("active-setup-token-has-active-account" ("s-2") ,(setup-token 85 "s-2"))
        ("active-setup-token-has-active-account" ("s-3") ,(setup-token 85 "s-3"))
        ("no-active-setup-token-from-before-a-disablement" ,ren
         ,(change "password_setup_tokens" 64 "revoked_at_ms = NULL")
         ,(change "password_setup_tokens" 69 "revoked_at_ms = 9"))
        ("consumed-setup-token-has-its-event" ,ren
         ,(format nil "DELETE FROM audit_events WHERE id = '~A'" (uuid 72)))
        ("consumed-setup-token-has-its-event" ,ren
         ,(change "audit_events" 72 (format nil "resource = '~A'" (uuid 85))))
        ("consumed-setup-token-has-its-event" ,ren
         ,(setup-token 85 (uuid 60) :consumed 2))
        ("setup-token-with-redemption-event-is-consumed" ,ren
         ,(change "password_setup_tokens" 61 "consumed_at_ms = NULL, revoked_at_ms = 6"))
        ("one-redemption-per-setup-token" ,ren
         ,(invariant-event 86 "password_changed" :subject 60 :resource 61) ,second-version
         ,no-session)
        ;; consumed before the oldest event that is kept, so that nothing is said of its own
        ("consumed-setup-token-left-a-password" ("s-6")
         ,no-password ,(setup-token 85 "s-6" :issued -1 :consumed 0))
        ("api-token-label-normalized" ,ren ,(change "api_tokens" 66 "label = '  '"))
        ("api-token-label-normalized" ,ren
         ,(change "api_tokens" 66 "label = 'Ame' || char(769) || 'lie'"))
        ("active-api-token-has-active-account" ("s-2") ,(api-token 85 "s-2" "NULL"))
        ("active-api-token-has-active-account" ("s-3") ,(api-token 85 "s-3" "NULL"))
        ("no-active-api-token-from-before-a-disablement" ,ren
         ,(change "api_tokens" 63 "revoked_at_ms = NULL"))
        ("no-active-api-token-from-before-a-disablement" ,ren
         ,(change "api_tokens" 63 "revoked_at_ms = NULL")
         ,(change "audit_events" 74 "kind = 'api_token_rotated'"))
        ("no-active-session-from-before-a-disablement" ,ren
         ,(change "sessions" 62 "revoked_at_ms = NULL"))
        ("endless-api-token-names-an-accepted-generation" ,ren
         ,(change "api_tokens" 67 "expires_at_ms = NULL, generation = 't9'"))
        ("endless-api-token-names-an-accepted-generation" ,ren
         ,(change "api_tokens" 67 "expires_at_ms = NULL, generation = 's2'"))
        ("api-token-with-revocation-event-is-revoked" ,ren
         ,(change "api_tokens" 68 "revoked_at_ms = NULL"))
        ("api-token-account-has-password" ("s-6") ,no-password ,(api-token 85 "s-6" 6))
        ("api-token-permission-has-token" (,(uuid 85))
         ,(format nil "INSERT INTO api_token_permissions VALUES ('~A', 'admin')" (uuid 85)))
        ("api-token-permission-known" (,(uuid 63))
         ,(format nil "INSERT INTO api_token_permissions VALUES ('~A', 'reader')" (uuid 63)))
        ("api-token-permission-known" (,(uuid 63))
         ,(format nil "INSERT INTO api_token_permissions VALUES ('~A', NULL)" (uuid 63)))
        ("api-token-permission-held-once" (,(uuid 66))
         ,(format nil "INSERT INTO api_token_permissions VALUES ('~A', 'admin')" (uuid 66)))
        ("record-subject-names-a-record" ,ren
         "DELETE FROM idempotency_records WHERE idempotency_key = 'k-2'")
        ,@(mapcar (lambda (change)
                    `("record-subject-names-a-record" ,ren
                      ,(format nil "UPDATE idempotency_record_subjects SET ~A" change)))
                  '("subject = 's-2'" "method = 'PUT'" "path = '/'" "operation = 'p'"
                    "idempotency_key = 'k-3'" "stored_at_ms = 2" "subject = NULL"))
        ,@(mapcar (lambda (operation)
                    `("record-about-an-account-says-whom" ("s-1")
                      ,(format nil "UPDATE idempotency_records SET operation = '~A' WHERE idempotency_key = 'k'"
                               operation)))
                  '("accounts.createSubject" "accounts.createPasswordSetup"))
        ("record-subject-has-account" ("s-9")
         "UPDATE idempotency_record_subjects SET about_subject = 's-9'")
        ("one-subject-per-record" ,ren
         "INSERT INTO idempotency_record_subjects SELECT 's-1', subject, method, path, operation, idempotency_key, stored_at_ms FROM idempotency_record_subjects")
        ,@(mapcar (lambda (change)
                    `("stored-response-holds-no-credential" ("s-1")
                      ,(format nil "UPDATE idempotency_records SET ~A WHERE idempotency_key = 'k-2'"
                               change)))
                  '("body = CAST('{\"token\":\"konbini_setup_0\"}' AS BLOB)"
                    "body = CAST('{\"token\":\"konbini_api_0\"}' AS BLOB)"
                    "headers = '[[\"set-cookie\",\"konbini_session_0\"]]'"))
        ;; who acted
        ,@(mapcar (lambda (number)
                    `("event-has-its-actor" (,(uuid number))
                      ,(change "audit_events" number "actor = NULL")))
                  '(71 74 76 77 80 82))
        ,@(mapcar (lambda (number)
                    `("event-has-its-actor" (,(uuid number))
                      ,(change "audit_events" number (format nil "actor = '~A'" (uuid 11)))))
                  '(74 80))
        ;; a redemption with an actor, and one that names nobody, a session, an API token or
        ;; the setup token of another account
        ("password-change-has-its-actor-or-its-setup-token" (,(uuid 72))
         ,(change "audit_events" 72 (format nil "actor = '~A'" (uuid 60))) ,second-version)
        ("password-change-has-its-actor-or-its-setup-token" (,(uuid 87))
         ,(invariant-event 87 "password_changed" :resource 89))
        ,@(mapcar (lambda (resource)
                    `("password-change-has-its-actor-or-its-setup-token" (,(uuid 87))
                      ,(invariant-event 87 "password_changed" :subject 60 :resource resource)
                      ,second-version ,no-session))
                  '(65 67))
        ("password-change-has-its-actor-or-its-setup-token" (,(uuid 87))
         ,(setup-token 88 "s-2" :issued -1 :consumed 0)
         ,(invariant-event 87 "password_changed" :subject 60 :resource 88) ,second-version
         ,no-session)
        ;; a first password that a redemption gave has one event and no more, and one that
        ;; create-admin gave has none
        ("password-version-covers-its-events" ,ren
         ,(invariant-event 87 "password_rehashed" :subject 60 :actor 60))
        ("password-version-covers-its-events" ,ren ,(change "audit_events" 70 "actor = NULL"))
        ,@(mapcar (lambda (number)
                    `("token-event-names-token-and-account" (,(uuid number))
                      ,(change "audit_events" number "resource = NULL")))
                  '(71 74 80 82))
        ("token-event-names-token-and-account" (,(uuid 82))
         ,(change "audit_events" 82 "subject = NULL")))))
  "As *INVARIANT-OWNER-PLANTS*, over *INVARIANT-TOKEN-ROWS*.")

(defparameter *invariant-deletion-plants*
  (let* ((gone (invariant-uuid 13))
         (done (invariant-uuid 14))
         (event (invariant-uuid 15)))
    (labels ((operation (id change)
               (format nil "UPDATE deletion_operations SET ~A WHERE id = '~A'" change id))
             (participant (change)
               (format nil "UPDATE deletion_participants SET ~A WHERE participant = 'reader'" change))
             (each (name subjects function changes)
               (mapcar (lambda (change) (list name subjects (funcall function change))) changes))
             (of (id) (lambda (change) (operation id change))))
      `(("one-deletion-for-a-subject" ("s-7")
         "INSERT INTO deletion_operations SELECT 'd-9', subject, requested_by, state, attempts, 0, 0, next_due_ms, NULL, NULL, NULL, NULL, 1, NULL FROM deletion_operations WHERE id = 'd-7'")
        ("one-deletion-per-id" ("s-7" "s-8") ,(operation "d-8" "id = 'd-7'"))
        ("deletion-has-id-and-subject" ("s-8") ,(operation "d-8" "id = NULL"))
        ,@(each "deletion-state-known" '("s-8") (of "d-8") '("state = 'done'" "state = NULL"))
        ,@(each "deletion-trigger-known" '("s-8") (of "d-8")
                '("requested_by = 'hana'" "requested_by = NULL"))
        ,@(each "deletion-counts-are-counts" '("s-8") (of "d-8")
                '("attempts = -1" "attempts = NULL" "finalization_failures = -1"
                  "finalization_failures = 'abc'" "process_recoveries = -1"
                  "process_recoveries = NULL"))
        ,@(each "deletion-times-are-times" '("s-7") (of "d-7")
                '("created_at_ms = NULL" "next_due_ms = NULL" "next_due_ms = 'abc'"
                  "completed_at_ms = 5"))
        ("deletion-times-are-times" ("s-3") ,(operation "d-3" "next_due_ms = 5"))
        ("deletion-times-are-times" (,gone) ,(operation done "completed_at_ms = NULL"))
        ,@(each "lease-is-whole" '("s-3") (of "d-3")
                '("lease_token = NULL" "lease_token = ''" "lease_expires_at_ms = NULL"
                  "lease_generation = NULL" "attempts = 0"))
        ,@(each "lease-is-whole" '("s-7") (of "d-7")
                '("lease_token = 'a token'" "lease_expires_at_ms = 5" "lease_generation = 'another'"))
        ("one-lease-at-most" ("s-3")
         ,(operation "d-7" "state = 'leased', next_due_ms = NULL, reason = NULL, lease_token = 'another', lease_expires_at_ms = 5, lease_generation = 'a generation'"))
        ,@(each "deletion-reason-is-a-word" '("s-8") (of "d-8")
                '("reason = NULL" "reason = ''" "reason = 'Rui'" "reason = 'no such table: x'"
                  "reason = '1st'" "reason = zeroblob(4)"))
        ("deletion-reason-is-a-word" ("s-3") ,(operation "d-3" "reason = 'lease_expired'"))
        ("pending-account-has-an-open-deletion" ("s-2")
         "UPDATE accounts SET state = 'deletion-pending' WHERE subject = 's-2'")
        ("pending-account-has-an-open-deletion" ("s-8")
         "DELETE FROM deletion_operations WHERE id = 'd-8'")
        ("open-deletion-has-a-pending-account" ("s-8")
         "UPDATE accounts SET state = 'disabled' WHERE subject = 's-8'")
        ("open-deletion-has-a-pending-account" ("s-8") "DELETE FROM accounts WHERE subject = 's-8'")
        ("pending-account-has-no-permission" ("s-7")
         "INSERT INTO account_permissions VALUES ('s-7', 'admin')")
        ("participant-has-its-deletion" ("d-9")
         "INSERT INTO deletion_participants VALUES ('d-9', 'archives', 'unacknowledged', 0, NULL)")
        ("one-row-per-participant" ("d-7")
         "INSERT INTO deletion_participants VALUES ('d-7', 'archives', 'acknowledged', 0, 5)")
        ,@(each "participant-is-settled-with-its-time" '("d-3") #'participant
                '("participant = ''" "participant = NULL" "failures = -1" "failures = NULL"
                  "status = 'purged'" "status = NULL" "status = 'unacknowledged'"
                  "settled_at_ms = NULL" "settled_at_ms = 'abc'"))
        ("completed-deletion-is-settled" (,gone)
         ,(format nil "INSERT INTO deletion_participants VALUES ('~A', 'reader', 'unacknowledged', 0, NULL)"
                  done))
        ("completed-deletion-has-a-tombstone" (,gone) "DELETE FROM tombstones")
        ("tombstone-names-a-completed-deletion" (,gone) "UPDATE tombstones SET operation = 'd-9'")
        ("tombstone-names-a-completed-deletion" (,gone) "UPDATE tombstones SET operation = 'd-8'")
        ("tombstone-names-a-completed-deletion" (,gone) "UPDATE tombstones SET deleted_at_ms = NULL")
        ("tombstone-names-a-completed-deletion" ("s-9")
         ,(format nil "INSERT INTO tombstones VALUES ('s-9', '~A', 9)" done))
        ("one-tombstone-for-a-subject" (,gone)
         "INSERT INTO tombstones SELECT * FROM tombstones")
        ("tombstone-has-no-account" (,gone)
         ,(format nil "INSERT INTO accounts VALUES ('~A', 'nao', 'Nao', 'active', 1, 1, 1)" gone))
        ("completed-deletion-has-its-event" (,gone)
         "DELETE FROM audit_events WHERE kind = 'deletion_finalized'")
        ("completed-deletion-has-its-event" (,gone)
         ,(format nil "UPDATE audit_events SET resource = '~A' WHERE id = '~A'" gone event))
        ;; every stored kind of a deletion, each without the one and without the other
        ,@(alexandria:mappend (lambda (kind)
                     (let ((actor (and (member kind '("deletion_requested" "deletion_resumed")
                                               :test #'string=)
                                       11)))
                       (mapcar (lambda (named)
                                 `("deletion-event-names-deletion-and-account"
                                   (,(invariant-uuid 50))
                                   ,(apply #'invariant-event 50 kind :actor actor named)))
                               '((:subject 11) (:resource 11)))))
                   (remove-if-not (lambda (kind)
                                    (or (alexandria:starts-with-subseq "deletion_" kind)
                                        (alexandria:starts-with-subseq "tombstone_" kind)))
                                  (mapcar #'cdr +audit-event-kinds+)))
        ,@(mapcar (lambda (kind)
                    `("event-has-its-actor" (,(invariant-uuid 50))
                      ,(invariant-event 50 kind :subject 11 :resource 12)))
                  '("deletion_requested" "deletion_resumed"))
        ,@(each "deletion-event-of-no-account-has-no-actor-and-no-request" (list event)
                (lambda (column)
                  (format nil "UPDATE audit_events SET ~A = '~A' WHERE id = '~A'" column gone event))
                '("actor" "request_id"))
        ;; the other two kinds that no account and no request causes
        ,@(alexandria:mappend
           (lambda (kind)
             (mapcar (lambda (column)
                       `("deletion-event-of-no-account-has-no-actor-and-no-request"
                         (,(invariant-uuid 50))
                         ,(invariant-event 50 kind :subject 11 :resource 12)
                         ,(format nil "UPDATE audit_events SET ~A = '~A' WHERE id = '~A'"
                                  column gone (invariant-uuid 50))))
                     '("actor" "request_id")))
           '("deletion_readmitted" "tombstone_recorded"))
        ;; KAC-07: "advance revision once"
        ("account-revision-covers-its-events" (,(invariant-uuid 21))
         ,(format nil "INSERT INTO accounts VALUES ('~A', 'yu', 'Yu', 'deletion-pending', 1, 1, 1)"
                  (invariant-uuid 21))
         ,(format nil "INSERT INTO deletion_operations VALUES ('~A', '~A', 'owner', 'pending', 0, 0, 0, 1, NULL, NULL, NULL, NULL, 1, NULL)"
                  (invariant-uuid 22) (invariant-uuid 21))
         ,(invariant-event 50 "deletion_requested" :subject 21 :resource 22 :actor 21)))))
  "As *INVARIANT-PLANTS*, of the rows of deletions in *INVARIANT-SOUND-ROWS*, and with one statement or
more.")

(defun loosen! (connection)
  "Replace every table of the database by one with the same columns and rows and no
constraint, so that a row the schema refuses can be written."
  (dolist (row (query-rows connection "SELECT name FROM sqlite_schema WHERE type = 'table' AND name NOT LIKE 'sqlite_%' ORDER BY name = 'accounts', name"))
    (let ((table (first row)))
      ;; twice copied: the library refuses the renaming of a table
      (execute! connection (format nil "CREATE TABLE loose AS SELECT * FROM ~A" table))
      (execute! connection (format nil "DROP TABLE ~A" table))
      (execute! connection (format nil "CREATE TABLE ~A AS SELECT * FROM loose" table))
      (execute! connection "DROP TABLE loose"))))

(defun invariant-findings-after (&rest statements)
  "What the verifier finds in a loosened database with the sound rows, after STATEMENTS."
  (with-database (path)
    (with-connection (connection path)
      (loosen! connection)
      (dolist (statement (append *invariant-sound-rows* statements))
        (execute! connection statement)))
    (verify-invariants path)))

(define-test a-sound-database-has-no-finding
  (is equal '() (invariant-findings-after))
  ;; an empty database is sound, and has no administrator to miss
  (with-database (path)
    (is equal '() (verify-invariants path))
    (with-connection (connection path)
      ;; the sound rows break no constraint either
      (dolist (statement *invariant-sound-rows*) (execute! connection statement)))
    (is equal '() (verify-invariants path))
    (with-connection (connection path)
      (dolist (statement (append *invariant-owner-rows* *invariant-token-rows*))
        (execute! connection statement)))
    (is equal '() (verify-invariants path)))
  (is equal '() (apply #'invariant-findings-after *invariant-owner-rows*))
  (is equal '() (apply #'invariant-findings-after *invariant-token-rows*)))

(defun invariant-plant-is-found (rows plant)
  "Assert that the check of PLANT alone reports the sound rows with ROWS and its statements."
  (destructuring-bind (name subjects &rest statements) plant
    (let ((findings (apply #'invariant-findings-after (append rows statements))))
      (is equal (list name) (mapcar #'finding-name findings) "after ~A" statements)
      (is equal subjects (and findings (finding-subjects (first findings))) "after ~A" statements)
      (is = (max 1 (length subjects)) (if findings (finding-count (first findings)) 0))
      (is eq (if (member name '("no-active-admin" "one-lease-at-most") :test #'string=)
                 :warning
                 :violation)
          (and findings (finding-severity (first findings)))))))

(define-test each-check-reports-what-breaks-it-and-no-other-does
  (dolist (plant (append *invariant-plants* *invariant-deletion-plants*))
    (invariant-plant-is-found '() plant))
  (dolist (plant *invariant-owner-plants*)
    (invariant-plant-is-found *invariant-owner-rows* plant))
  (dolist (plant *invariant-token-plants*)
    (invariant-plant-is-found *invariant-token-rows* plant)))

(define-test a-sign-in-whose-event-is-gone-says-nothing-of-its-sessions
  ;; AUD-02 may remove the event before SES-07 removes the row
  (is equal '()
      (mapcar #'finding-name
              (apply #'invariant-findings-after
                     (append *invariant-owner-rows*
                             (list "DELETE FROM audit_events WHERE kind = 'session_issued'"))))))

(define-test a-row-that-ended-or-expires-may-name-a-retired-generation
  ;; KEY-03 retires a generation when nothing effective depends on it, and leaves the rows. Whether what
  ;; is not revoked has expired depends on a clock that the verifier does not have
  (flet ((change (table number change)
           (format nil "UPDATE ~A SET generation = 't0'~A WHERE id = '~A'" table change
                   (invariant-uuid number))))
    (is equal '()
        (apply #'invariant-findings-after
               (append *invariant-token-rows*
                       (list (change "sessions" 65 "") (change "password_setup_tokens" 69 "")
                             (change "api_tokens" 67 "")
                             ;; revoked, and without an expiry
                             (change "api_tokens" 68 ""))))))
  ;; before the first start since the table was made there is nothing to compare with
  (is equal '()
      (apply #'invariant-findings-after
             (append *invariant-token-rows*
                     (list (format nil "UPDATE api_tokens SET expires_at_ms = NULL WHERE id = '~A'"
                                   (invariant-uuid 67))
                           "DELETE FROM verifier_key_generations")))))

(define-test what-retention-took-half-of-is-no-violation
  ;; a run removes the events in batches, the oldest first, and a batch may end between two of one
  ;; millisecond; the process may die there. WATCHED: with <= for the consumption, and without the
  ;; older event for the sign-ins
  (flet ((left (rows &rest numbers)
           "What is found with the events NUMBERS and those after them removed as a batch would."
           (mapcar #'finding-name
                   (apply #'invariant-findings-after
                          (append rows
                                  (list "DELETE FROM audit_events WHERE occurred_at_ms < 5")
                                  (mapcar (lambda (number)
                                            (format nil "DELETE FROM audit_events WHERE id = '~A'"
                                                    (invariant-uuid number)))
                                          numbers))))))
    ;; four sign-ins in the millisecond 5, of which two sessions stand and one event does
    (is equal '() (left *invariant-owner-rows* 41 42 43 44 45 46))
    ;; the redemption in the millisecond 5, and another event of the same one
    (is equal '() (left (append *invariant-token-rows*
                                (list (format nil "UPDATE audit_events SET occurred_at_ms = 5 WHERE id >= '~A'"
                                              (invariant-uuid 72))))
                        72))))

;;; A check that was rewritten for its cost, beside the query it replaced

(defparameter *invariant-old-revocation-query*
  "SELECT subject FROM sessions AS held WHERE revoked_at_ms IS NULL AND EXISTS (SELECT 1 FROM audit_events WHERE resource = held.id AND kind = 'session_revoked')")

(defun invariant-revocation-rows (connection)
  "Two values: the sorted rows of the old query and of the check that is there now."
  (flet ((rows (query)
           (sort (mapcar (lambda (row) (or (first row) "")) (query-rows connection query))
                 #'string<)))
    (values (rows *invariant-old-revocation-query*)
            (rows (invariant-query (find "session-with-revocation-event-is-revoked"
                                         *koseki-invariants*
                                         :key #'invariant-name :test #'string=))))))

(defun invariant-map-plants (function)
  "Call FUNCTION with the rows under each planted violation and with its statements."
  (flet ((each (rows plants)
           (dolist (plant plants) (funcall function rows (cddr plant)))))
    (each '() (append *invariant-plants* *invariant-deletion-plants*))
    (each *invariant-owner-rows* *invariant-owner-plants*)
    (each *invariant-token-rows* *invariant-token-plants*)))

(define-test the-check-of-revoked-sessions-reports-what-the-query-it-replaced-did
  ;; WATCHED: the events not grouped, so that a session with two is counted twice
  (with-database (path)
    (with-connection (connection path)
      (loosen! connection)
      (dolist (statement (append *invariant-sound-rows* *invariant-owner-rows*
                                 (list (format nil "UPDATE sessions SET revoked_at_ms = NULL WHERE id = '~A'"
                                               (invariant-uuid 36))
                                       ;; two revocations of one session
                                       (invariant-event 90 "session_revoked" :subject 20
                                                                             :resource 36 :actor 11)
                                       (invariant-event 91 "session_revoked" :subject 20 :actor 11))))
        (execute! connection statement))
      (multiple-value-bind (old new) (invariant-revocation-rows connection)
        (is equal (list (invariant-uuid 20)) old)
        (is equal old new))))
  ;; every planted violation of every check
  (invariant-map-plants
   (lambda (rows statements)
     (with-database (path)
       (with-connection (connection path)
         (loosen! connection)
         (dolist (statement (append *invariant-sound-rows* rows statements))
           (execute! connection statement))
         (multiple-value-bind (old new) (invariant-revocation-rows connection)
           (is equal old new "after ~A" statements))))))
  ;; and the rows of 200 histories, as they are and with every session made to stand
  (let ((reported 0))
    (with-database (path)
      (true (history-property
             "the old query and the new report the same sessions"
             (lambda (history)
               (with-connection (connection path)
                 (with-write-transaction (connection)
                   (dolist (table *history-tables*)
                     (execute! connection (format nil "DELETE FROM ~A" table)))
                   (store-state! connection (history-end history)))
                 (flet ((same? ()
                          (multiple-value-bind (old new) (invariant-revocation-rows connection)
                            (incf reported (length old))
                            (equal old new))))
                   (and (same?)
                        (progn (execute! connection "UPDATE sessions SET revoked_at_ms = NULL")
                               (same?))))))
             :cases 200)))
    ;; or nothing was compared
    (true (< 50 reported))))

(define-test every-check-has-a-violation-planted
  (is equal '()
      (set-exclusive-or (mapcar #'invariant-name *koseki-invariants*)
                        (mapcar #'first (append *invariant-plants* *invariant-owner-plants*
                                                *invariant-token-plants*
                                                *invariant-deletion-plants*))
                        :test #'string=))
  (is = (length *koseki-invariants*)
      (length (remove-duplicates *koseki-invariants* :key #'invariant-name :test #'string=))))

(define-test two-faults-are-two-findings
  (is equal '("account-state-known" "permission-has-account")
      (mapcar #'finding-name
              (invariant-findings-after
               "UPDATE accounts SET state = 'x' WHERE subject = 's-2'"
               "INSERT INTO account_permissions VALUES ('s-9', 'admin')")))
  ;; an administrator is one by that permission and no other
  (is equal '("account-permission-known" "no-active-admin")
      (mapcar #'finding-name
              (invariant-findings-after
               "UPDATE account_permissions SET permission = 'reader'")))
  ;; an event without a kind is not the one that may be about nobody
  (is equal '("event-is-about-something" "event-kind-known")
      (mapcar #'finding-name
              (invariant-findings-after
               "UPDATE audit_events SET kind = NULL WHERE kind = 'verifier_key_changed'"))))

(define-test a-tombstone-without-a-subject-hides-nothing
  ;; as below, of the checks of deletions
  (is equal '("completed-deletion-has-a-tombstone" "tombstone-names-a-completed-deletion")
      (mapcar #'finding-name (invariant-findings-after "UPDATE tombstones SET subject = NULL")))
  (is equal '("account-has-subject" "open-deletion-has-a-pending-account")
      (mapcar #'finding-name
              (invariant-findings-after
               "INSERT INTO accounts VALUES (NULL, 'other', 'Other', 'active', 1, 1, 1)"
               "DELETE FROM accounts WHERE subject = 's-8'"))))

(define-test a-completed-deletion-is-no-open-one
  ;; WATCHED: PENDING-ACCOUNT-HAS-AN-OPEN-DELETION content with an operation in any state
  (is equal '("pending-account-has-an-open-deletion" "tombstone-has-no-account")
      (mapcar #'finding-name
              (invariant-findings-after
               (format nil "INSERT INTO accounts VALUES ('~A', 'nao', 'Nao', 'deletion-pending', 2, 1, 1)"
                       (invariant-uuid 13))))))

(define-test a-completed-deletion-outlives-its-events
  ;; AUD-02 removes the event of a completion, and the operation stays for good. WATCHED: the event asked for
  ;; when no older one is left
  (is equal '() (mapcar #'finding-name (invariant-findings-after "DELETE FROM audit_events"))))

(define-test an-account-without-a-subject-hides-no-orphan
  ;; NOT IN answers NULL, not true, once the list holds a NULL
  (dolist (orphan '(("permission-has-account"
                     "INSERT INTO account_permissions VALUES ('s-9', 'admin')")
                    ("password-has-account"
                     "INSERT INTO password_credentials SELECT 's-9', phc, 1 FROM password_credentials WHERE subject = 's-1'")
                    ("idempotency-record-has-account"
                     "UPDATE idempotency_records SET subject = 's-9'")
                    ("session-has-account"
                     "UPDATE sessions SET subject = 's-9' WHERE id = 'e-5'")
                    ("setup-token-has-account"
                     "INSERT INTO password_setup_tokens VALUES ('p-1', 's-9', zeroblob(32), 't2', 1, 2, NULL, 2)")
                    ("api-token-has-account"
                     "INSERT INTO api_tokens VALUES ('p-1', 's-9', NULL, zeroblob(32), 't2', 1, NULL, NULL, 2)")))
    (is equal (list "account-has-subject" (first orphan))
        (mapcar #'finding-name
                (invariant-findings-after
                 "INSERT INTO accounts VALUES (NULL, 'other', 'Other', 'active', 1, 1, 1)"
                 (second orphan))))))

(defun invariant-person-columns (path)
  "Each (TABLE COLUMN) of the schema at PATH that can hold a subject, but for the tables where a deleted
one stays: read from the schema, so that a table of a later migration is among them."
  (mapcar (lambda (row) (subseq row 0 2))
          (remove-if-not (lambda (row)
                           (and (search "subject" (second row))
                                (not (member (first row)
                                             '("accounts" "audit_events" "deletion_operations" "tombstones")
                                             :test #'string=))))
                         (finalization-schema path))))

(define-test nothing-that-a-deleted-account-left-goes-unseen
  ;; "A deleted account is a tombstone only": a row with its subject in any table of the schema. A record
  ;; that it is the caller of and one that is about it are two columns of one table
  (with-database (path)
    (let ((columns (invariant-person-columns path)))
      (true (<= 5 (length columns)) "~S" columns)
      (dolist (place columns)
        (destructuring-bind (table column) place
          (true (invariant-findings-after
                 (format nil "INSERT INTO ~A (~A) VALUES ('~A')" table column (invariant-uuid 13)))
                "~A" place))))))

(define-test an-installation-whose-accounts-are-all-deleted-has-no-administrator
  (is equal '("no-active-admin")
      (mapcar #'finding-name
              (apply #'invariant-findings-after
                     (append (mapcar (lambda (table) (format nil "DELETE FROM ~A" table))
                                     '("accounts" "account_permissions" "password_credentials" "sessions"
                                       "idempotency_records"))
                             (list "DELETE FROM deletion_participants WHERE operation LIKE 'd-%'"
                                   "DELETE FROM deletion_operations WHERE id LIKE 'd-%'"))))))

(define-test the-verifier-names-at-most-five-subjects-and-counts-them-all
  (let ((finding (first (apply #'invariant-findings-after
                               (mapcar (lambda (number)
                                         (format nil "INSERT INTO account_permissions VALUES ('x-~D', 'admin')" number))
                                       '(1 2 3 4 5 6 7))))))
    (is = 7 (finding-count finding))
    (is equal '("x-1" "x-2" "x-3" "x-4" "x-5") (finding-subjects finding))))

(define-test a-check-of-each-row-counts-them-all-and-names-at-most-five
  (let ((findings (invariant-findings-after
                   "INSERT INTO accounts SELECT 'x-' || column1, 'n-' || column1, 'N', 'active', 1, 1, 1 FROM (VALUES (7), (6), (5), (4), (3), (2), (1))"
                   "INSERT INTO password_credentials SELECT subject, 'canary', 1 FROM accounts WHERE subject LIKE 'x-%'")))
    (is equal '("password-phc-acceptable") (mapcar #'finding-name findings))
    (is = 7 (finding-count (first findings)))
    (is equal '("x-1" "x-2" "x-3" "x-4" "x-5") (finding-subjects (first findings)))))

(define-test the-command-shows-no-hash
  (destructuring-bind (status text)
      (invariant-report "UPDATE password_credentials SET phc = 'canary' WHERE subject = 's-2'")
    (is = 1 status)
    (true (search (format nil "violation password-phc-acceptable: 1 (s-2)~%") text))
    (false (search "canary" text))
    (false (search "argon2" text))))

(define-test the-command-shows-nothing-of-an-event-that-holds-a-name
  ;; two checks fail: the one that could name the event does, and by its identifier only
  (destructuring-bind (status text)
      (invariant-report "UPDATE audit_events SET subject = 'canary', kind = 'canary' WHERE kind = 'session_issued'")
    (is = 1 status)
    (true (search (format nil "violation event-identifiers-opaque: 1~%") text))
    (true (search (format nil "violation event-kind-known: 1 (~A)~%" (invariant-uuid 2)) text))
    (false (search "canary" text))))

(define-test the-verifier-knows-every-kind-that-is-written
  ;; the list of the verifier is written out, so a stored text that is renamed is found. Written as
  ;; production writes them, into the table with its own constraints
  (with-database (path)
    (with-connection (connection path)
      (mapc (lambda (kind number)
              (with-write-transaction (connection)
                (append-audit-event! connection :id (invariant-uuid number) :kind (car kind)
                                                :subject (invariant-uuid 11)
                                                ;; one by its owner has no resource
                                                :resource (unless (eq :password-changed (car kind))
                                                            (invariant-uuid 12))
                                                ;; at a start nobody acts, and nobody finalizes
                                                :actor (unless (member (car kind)
                                                                       '(:verifier-key-changed
                                                                         :deletion-readmitted
                                                                         :deletion-finalized
                                                                         :tombstone-recorded))
                                                         (invariant-uuid 11))
                                                :now 1)))
            +audit-event-kinds+
            (alexandria:iota (length +audit-event-kinds+) :start 100))
      (is = (length +audit-event-kinds+)
          (query-value connection "SELECT count(*) FROM audit_events")))
    (is equal '() (verify-invariants path))))

(define-test the-verifier-knows-every-word-that-was-decided
  ;; the owner, 2026-12-31: the words of the audit list, those that nothing writes yet included
  (is equal '()
      (apply #'invariant-findings-after
             (mapcar (lambda (kind number)
                       (invariant-event number kind
                                        :subject 11
                                        :actor (unless (member kind '("verifier_key_changed"
                                                                      "deletion_readmitted"
                                                                      "deletion_finalized"
                                                                      "tombstone_recorded")
                                                               :test #'string=)
                                                 11)
                                        :resource (unless (string= "password_changed" kind) 12)))
                     '("session_rotated" "session_revoked" "password_changed" "account_changed"
                       "account_disabled" "account_enabled" "setup_token_issued"
                       "api_token_issued" "api_token_rotated" "api_token_revoked"
                       "verifier_key_changed" "deletion_requested" "deletion_readmitted"
                       "deletion_resumed" "deletion_finalized" "tombstone_recorded")
                     (alexandria:iota 16 :start 100)))))

(define-test the-verifier-changes-nothing
  ;; a process that was killed leaves a log; any other role moves it into the main file and
  ;; removes it when it closes
  (with-logged-copy (copy)
    (let ((before (file-contents copy)))
      ;; the account is in the log only
      (is equal '("no-active-admin") (mapcar #'finding-name (verify-invariants copy)))
      (is equalp before (file-contents copy)))))

(define-test the-verifier-reads-one-snapshot
  ;; another connection commits a violation after the first check's first query
  (with-database (path)
    (with-connection (writer path)
      (loosen! writer)
      (let ((queries 0))
        (sb-int:encapsulate
         'query-value 'invariant-writer
         (lambda (function &rest arguments)
           (multiple-value-prog1 (apply function arguments)
             (when (= 1 (incf queries))
               (execute! writer "INSERT INTO account_permissions VALUES ('s-9', 'admin')")))))
        (unwind-protect (is equal '() (verify-invariants path))
          (sb-int:unencapsulate 'query-value 'invariant-writer))
        (true (> queries 1))))
    (is equal '("permission-has-account") (mapcar #'finding-name (verify-invariants path)))))

(defun invariant-report (&rest statements)
  "The exit status and the text of the command after STATEMENTS."
  (with-database (path)
    (with-connection (connection path)
      (loosen! connection)
      (dolist (statement (append *invariant-sound-rows* statements))
        (execute! connection statement)))
    (let* ((status nil)
           (text (with-output-to-string (stream)
                   (setf status (invariant-command path stream)))))
      (list status text))))

(define-test the-command-answers-an-exit-status-and-names-no-person
  (is equal (list 0 (format nil "~D checks, 0 violations, 0 warnings~%"
                            (length *koseki-invariants*)))
      (invariant-report))
  (destructuring-bind (status text)
      (invariant-report "INSERT INTO accounts VALUES ('s-4', 'hana', 'Other', 'active', 1, 1, 1)")
    (is = 1 status)
    (true (search (format nil "violation login-name-unique: 2 (s-1, s-4)~%") text))
    (true (search "1 violations, 0 warnings" text))
    (false (search "hana" text))
    (false (search "Other" text)))
  ;; a warning is no failure (the verification plan)
  (destructuring-bind (status text) (invariant-report "DELETE FROM account_permissions")
    (is = 0 status)
    (true (search (format nil "warning no-active-admin: 1~%") text))))

(define-test the-command-says-what-it-could-not-verify
  (flet ((answer (path)
           (let ((status nil))
             (list (with-output-to-string (stream)
                     (setf status (invariant-command path stream)))
                   status))))
    (with-path (path)
      (is equal (list (format nil "not verified: absent~%") 2) (answer path))
      (is equal '() (file-names path))
      (alexandria:write-string-into-file (make-string 200 :initial-element #\x) path)
      (is equal (list (format nil "not verified: not-a-database~%") 2) (answer path)))
    (with-database (path)
      (with-connection (connection path)
        (execute! connection "DROP TABLE password_credentials")
        (execute! connection "DROP TABLE account_permissions")
        (execute! connection "DROP TABLE sessions")
        (execute! connection "DROP TABLE audit_events"))
      (is equal (list (format nil "not verified: no table account_permissions, audit_events, password_credentials, sessions~%")
                      2)
          (answer path)))))
