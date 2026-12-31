(in-package #:konbini.service.koseki)

;;;; The operator command create-admin (ADR 0014, "First administrator"). Shell. The application
;;;; parses the line, takes the lock, requires a migrated database and resolves the reference
;;;; before it calls this (Phase 3 plan, WP11).

(defun %password-reason (problem)
  "The reason word of PROBLEM, an answer of PASSWORD-PROBLEM that is not NIL."
  (ecase problem
    (:too-short "password_too_short")
    (:too-long "password_too_long")
    (:blocked "password_blocked")))

(defun %hash-of-command (service password)
  "The PHC string of PASSWORD by a hasher of one slot made here: SERVICE is not started."
  (with-hash-slot (slot (make-password-hasher (open-argon2!)
                                              :random-octets (%random-octets service)
                                              :slots 1
                                              :wait-ms (%setting service "auth.hash-wait-ms")))
    (hash-password slot password)))

(defun %provision-admin! (service connection login-name display-name password)
  "The part of CREATE-ADMIN! that has a PASSWORD, which its caller wipes, and both names
normalized."
  (let ((problem (password-problem password
                                   (make-blocklist
                                    (%secret-of (%setting service "password-blocklist-ref"))))))
    (if problem
        (values :refused (%password-reason problem))
        (let* ((phc (%hash-of-command service password))
               (now (service-now service))
               (subject (service-identifier service now)))
          (ecase (provision-account! connection :subject subject :login-name login-name
                                                :display-name display-name :permissions '(:admin)
                                                :phc phc
                                                :event-id (service-identifier service now)
                                                :now now)
            (:created (log-service-event! service :info "admin_created" "subject_id" subject)
             :done)
            (:login-name-conflict (values :refused "login_name_conflict")))))))

(defun create-admin! (service connection &key login-name password-ref display-name)
  "Create an active administrator with a password. SERVICE is constructed and not started, so the
blocklist and a hasher of one slot are made here (OPEN-ARGON2!); CONNECTION is open and in no
transaction. LOGIN-NAME is the text typed, PASSWORD-REF a SECRET-HANDLE, and DISPLAY-NAME a text or
NIL for the login name as normalized.

:DONE, after the event \"admin_created\" at :INFO, whose one field, subject_id, is the new subject.
Or (values :REFUSED REASON) with nothing written, the first that holds of:

  \"login_name_invalid\"    NORMALIZED-LOGIN-NAME answers none
  \"display_name_invalid\"  nor does NORMALIZED-DISPLAY-NAME
  \"password_too_short\", \"password_too_long\", \"password_blocked\"  by PASSWORD-PROBLEM
  \"login_name_conflict\"   PROVISION-ACCOUNT!'s :LOGIN-NAME-CONFLICT

The hash is made before the transaction opens. The password is wiped however this ends. The event
follows the commit. The audit event has no actor and no request identifier. No event, condition or
reason holds a login name, the password or the hash. An argument of a wrong type is a TYPE-ERROR
that does not hold it. ARGON2-UNAVAILABLE, ARGON2-FAILED and a DATABASE-ERROR pass through: the
application reports command_error or its own reason."
  (%require-unprinted service 'koseki)
  (%require-unprinted connection 'connection)
  (%require-unprinted password-ref 'secret-handle)
  (%require-unprinted display-name '(or null string))
  (let* ((login-name (normalized-login-name login-name))
         (display-name (if display-name (normalized-display-name display-name) login-name)))
    (cond ((null login-name) (values :refused "login_name_invalid"))
          ((null display-name) (values :refused "display_name_invalid"))
          (t (let ((password (make-password (%secret-of password-ref))))
               (unwind-protect
                    (%provision-admin! service connection login-name display-name password)
                 (wipe-password! password)))))))
