;;;; Put one session and one administrator's API token into a migrated
;;;; fake-koseki database, for the process tests of a real authenticator
;;;; (scripts/tests/full-test.sh). The fixture keeps the text of a credential.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH SUBJECT-ID SESSION CSRF-TOKEN TOKEN
(require "asdf")
(asdf:load-system "konbini.lib.sqlite")

(destructuring-bind (&optional path subject-id session csrf-token token)
    (uiop:command-line-arguments)
  (unless token
    (format *error-output* "add-credentials: five arguments are needed~%")
    (sb-ext:exit :code 2))
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect
         (flet ((add (kind secret admin csrf-token)
                  (konbini.lib.sqlite:execute!
                   connection
                   "INSERT INTO credentials (kind, secret, subject_id, admin, csrf_token) VALUES (?, ?, ?, ?, ?)"
                   kind secret subject-id admin csrf-token)))
           (konbini.lib.sqlite:with-write-transaction (connection)
             (add "session" session 0 csrf-token)
             (add "api_token" token 1 nil)))
      (konbini.lib.sqlite:close-connection! connection)))
  (format t "add-credentials: done~%"))
