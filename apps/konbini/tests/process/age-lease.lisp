;;;; The one deletion operation of a Koseki database, for the process tests
;;;; (scripts/tests/deletion-test.sh): the line "deletion STATE ATTEMPTS PROCESS-RECOVERIES".
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH [age]
;;;;
;;;; With "age" the lease of the operation ends one second after the operation was made. That stands for a
;;;; wait: the shortest lease that the configuration allows is 60 seconds (ADR 0012), and no test makes it
;;;; shorter. No process may have the database open.
(require "asdf")
(asdf:load-system "konbini.lib.sqlite")

(destructuring-bind (&optional path age) (uiop:command-line-arguments)
  (unless (and path (or (null age) (string= "age" age)))
    (format *error-output* "age-lease: a database and, or not, the word age are needed~%")
    (sb-ext:exit :code 2))
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect
         (progn
           (when age
             (konbini.lib.sqlite:execute!
              connection
              "UPDATE deletion_operations SET lease_expires_at_ms = created_at_ms + 1000 WHERE state = 'leased'"))
           (dolist (row (konbini.lib.sqlite:query-rows
                         connection
                         "SELECT state, attempts, process_recoveries FROM deletion_operations"))
             (format t "deletion ~{~A~^ ~}~%" row)))
      (konbini.lib.sqlite:close-connection! connection))))
