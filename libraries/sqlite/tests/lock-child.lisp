;;;; A data file, not an ASDF component: the child process of the lock
;;;; process tests loads it with --load. It takes the lock of the database
;;;; path given as the last command-line argument, prints one line, "held"
;;;; or "refused", and waits for a line on standard input before it exits.

(asdf:load-system "konbini.lib.sqlite")

(let ((path (car (last sb-ext:*posix-argv*))))
  (handler-case (progn (konbini.lib.sqlite:acquire-database-lock! path)
                       (write-line "held"))
    (konbini.lib.sqlite:database-lock-held () (write-line "refused")))
  (finish-output)
  (read-line *standard-input* nil))
