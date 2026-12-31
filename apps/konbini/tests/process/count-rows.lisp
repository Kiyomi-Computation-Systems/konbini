;;;; The rows of each table of a database, for the process tests
;;;; (scripts/tests/full-test.sh): one line "TABLE COUNT" for each table, by name. The
;;;; database is read through a connection that refuses writes, and no row is printed.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH
(require "asdf")
(asdf:load-system "konbini.lib.sqlite")

(destructuring-bind (&optional path) (uiop:command-line-arguments)
  (unless path
    (format *error-output* "count-rows: one argument is needed~%")
    (sb-ext:exit :code 2))
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect
         (dolist (row (konbini.lib.sqlite:query-rows
                       connection
                       "SELECT name FROM sqlite_master WHERE type = 'table' ORDER BY name"))
           (let ((name (first row)))
             (format t "count ~A ~D~%" name
                     (konbini.lib.sqlite:query-value
                      connection (format nil "SELECT count(*) FROM \"~A\"" name)))))
      (konbini.lib.sqlite:close-connection! connection))))
