;;;; Every value of every row of a database, for the process tests (scripts/tests/deletion-test.sh), which
;;;; search them for a person who has been deleted: one line for each value, a blob as one character for
;;;; each octet. It prints what is stored, secrets too, so the output stays in the test's own directory. The
;;;; database is read through a connection that refuses writes.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH
(require "asdf")
(asdf:load-system "konbini.lib.sqlite")

(destructuring-bind (&optional path) (uiop:command-line-arguments)
  (unless path
    (format *error-output* "dump-rows: one argument is needed~%")
    (sb-ext:exit :code 2))
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect
         (dolist (row (konbini.lib.sqlite:query-rows
                       connection
                       "SELECT name FROM sqlite_master WHERE type = 'table' ORDER BY name"))
           (dolist (values (konbini.lib.sqlite:query-rows
                            connection (format nil "SELECT * FROM \"~A\"" (first row))))
             (dolist (value values)
               (write-line (if (and (vectorp value) (not (stringp value)))
                               (map 'string #'code-char value)
                               (princ-to-string value))))))
      (konbini.lib.sqlite:close-connection! connection))))
