;;;; Hold the write lock of a database, for the process tests (scripts/tests/deletion-test.sh): who else
;;;; writes to it meanwhile waits, for as long as its busy timeout.
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive --load THIS-FILE \
;;;;     --end-toplevel-options DATABASE-PATH
;;;;
;;;; Prints "held" once it has the lock, and gives it back when its standard input ends. It writes nothing.
(require "asdf")
(asdf:load-system "konbini.lib.sqlite")

(destructuring-bind (&optional path) (uiop:command-line-arguments)
  (unless path
    (format *error-output* "hold-database: one argument is needed~%")
    (sb-ext:exit :code 2))
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect
         (konbini.lib.sqlite:with-write-transaction (connection)
           (format t "held~%")
           (finish-output)
           (peek-char nil *standard-input* nil nil))
      (konbini.lib.sqlite:close-connection! connection))))
