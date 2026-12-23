;;;; Fill a migrated spine-store database with notes, so that a backup of it
;;;; takes long enough for a signal to land (scripts/tests/operator-test.sh).
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH COUNT SIZE
;;;;
;;;; Inserts COUNT notes of SIZE characters each.
(require "asdf")
(asdf:load-system "konbini.app/spine")

(let* ((arguments (uiop:command-line-arguments))
       (path (first arguments))
       (count (parse-integer (or (second arguments) "0")))
       (size (parse-integer (or (third arguments) "0"))))
  (unless path
    (format *error-output* "fill-notes: no database path~%")
    (sb-ext:exit :code 2))
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker))
        (body (make-string size :initial-element #\x)))
    (unwind-protect
         (konbini.lib.sqlite:with-write-transaction (connection)
           (dotimes (i count)
             (konbini.lib.sqlite:execute!
              connection "INSERT INTO notes (body) VALUES (?)" body)))
      (konbini.lib.sqlite:close-connection! connection)))
  (format t "fill-notes: ~A notes of ~A characters~%" count size))
