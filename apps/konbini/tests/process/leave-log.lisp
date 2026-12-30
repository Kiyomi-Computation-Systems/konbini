;;;; Leave a database as a killed writer does: the last commit is in its -wal
;;;; alone (FL-APP-19; scripts/tests/operator-test.sh and full-test.sh).
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH SQL
;;;;
;;;; Runs SQL, one statement, on the migrated database and ends without closing
;;;; the connection: a close would move the commit into the main file.
(require "asdf")
(asdf:load-system "konbini.lib.sqlite")

(destructuring-bind (&optional path sql) (uiop:command-line-arguments)
  (unless sql
    (format *error-output* "leave-log: two arguments are needed~%")
    (sb-ext:exit :code 2))
  (konbini.lib.sqlite:execute! (konbini.lib.sqlite:open-connection! path :worker) sql)
  (format t "leave-log: done~%")
  (finish-output)
  (sb-ext:exit :code 0 :abort t))
