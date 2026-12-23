;;;; Bring a database up to the store fixture's history, for the process
;;;; tests of `serve` (scripts/tests/serve-test.sh). The `migrate` command
;;;; that does this for an operator is work package 11b.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH
;;;;
;;;; The process holds the database lock until it ends, and ends at once.
(require "asdf")
(asdf:load-system "konbini.app/spine")

(let ((path (first (uiop:command-line-arguments))))
  (unless path
    (format *error-output* "migrate-spine: no database path~%")
    (sb-ext:exit :code 2))
  (konbini.lib.sqlite:migrate-database!
   (konbini.lib.sqlite:acquire-database-lock! path)
   (konbini.service.spine-store:spine-store-registry)
   (constantly "2026-01-01T00:00:00Z") "test")
  (format t "migrate-spine: ~A~%" path))
