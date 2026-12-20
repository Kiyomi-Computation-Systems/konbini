;;;; Run by hunchentoot.lisp in a process of its own, because the error this
;;;; provokes is unhandled in Hunchentoot's listener thread.
;;;; The port to listen on is in PROBE_PORT.

(pushnew :hunchentoot-no-ssl *features*)
(asdf:load-system "hunchentoot")

(let ((acceptor (make-instance 'hunchentoot:easy-acceptor
                               :address "127.0.0.1"
                               :port (parse-integer (uiop:getenv "PROBE_PORT"))
                               :read-timeout 2 :write-timeout 3
                               :access-log-destination nil)))
  (hunchentoot:start acceptor)
  (format t "~&child: started ~A without an error~%" acceptor)
  (finish-output)
  (sleep 8)
  (format t "~&child: still alive after 8 seconds~%")
  (uiop:quit 0))
