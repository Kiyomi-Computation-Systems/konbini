(in-package #:konbini.service.fake-koseki)

;;;; The operator command add-account (Phase 3 plan, WP11), of the shape of ADR
;;;; 0014's create-admin and no more: it hashes nothing and judges no password.

(defun add-account! (service connection &key login-name password-ref)
  "Add the account LOGIN-NAME with the secret of PASSWORD-REF, a SECRET-HANDLE, in one
transaction of CONNECTION. Refused with \"login_name_conflict\", nothing written, when
the account exists. The event \"account_added\" holds neither."
  (check-type service fake-koseki)
  (check-type login-name string)
  (check-type password-ref konbini.lib.config:secret-handle)
  (let ((added? (konbini.lib.sqlite:with-write-transaction (connection)
                  (unless (nth-value 1 (konbini.lib.sqlite:query-value
                                        connection "SELECT 1 FROM accounts WHERE id = ?"
                                        login-name))
                    (konbini.lib.sqlite:execute!
                     connection "INSERT INTO accounts (id) VALUES (?)" login-name)
                    ;; The fixture keeps the text; the real service keeps a hash.
                    (konbini.lib.sqlite:execute!
                     connection
                     "INSERT INTO credentials (kind, secret, subject_id, admin) VALUES ('password', ?, ?, 0)"
                     (format nil "~A:~A" login-name
                             (konbini.lib.config:reveal-secret password-ref))
                     login-name)
                    t))))
    (cond (added? (funcall (%log-event service)
                           (konbini.lib.logging:make-event (funcall (%wall-clock service))
                                                           :info "account_added"))
                  :done)
          (t (values :refused "login_name_conflict")))))
