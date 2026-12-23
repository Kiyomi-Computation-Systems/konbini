;;;; Bring a database up to the store fixture's history as an earlier build
;;;; had it, for the process tests of an upgrade
;;;; (scripts/tests/operator-test.sh). The executable's own `migrate` does
;;;; the rest.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH [THROUGH]
;;;;
;;;; THROUGH is the number of migrations the earlier build knew, 1 or 2; the
;;;; default is 1. The process holds the database lock until it ends, and
;;;; ends at once.
(require "asdf")
(asdf:load-system "konbini.app/spine")

(let ((path (first (uiop:command-line-arguments)))
      (through (parse-integer (or (second (uiop:command-line-arguments)) "1"))))
  (unless path
    (format *error-output* "migrate-spine: no database path~%")
    (sb-ext:exit :code 2))
  (konbini.lib.sqlite:migrate-database!
   (konbini.lib.sqlite:acquire-database-lock! path)
   (konbini.service.spine-store:spine-store-registry :through through)
   (constantly "2026-01-01T00:00:00Z") "test")
  (format t "migrate-spine: ~A~%" path))
