;;;; A server process for shutdown.lisp. PROBE_PORT is the port; PROBE_MODE is
;;;;   default  leave SIGTERM to SBCL
;;;;   drain    on SIGTERM, wait for handlers in flight up to PROBE_DEADLINE
;;;;            seconds, then stop the listener and exit 0, or 3 if the
;;;;            deadline passed with a handler still running

(load (merge-pathnames "http.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(in-package #:platform-facts)

(defparameter *port* (parse-integer (uiop:getenv "PROBE_PORT")))
(defparameter *mode* (uiop:getenv "PROBE_MODE"))
(defparameter *deadline* (parse-integer (or (uiop:getenv "PROBE_DEADLINE") "5")))
(defparameter *signalled* (list nil))

(defun say (control &rest arguments)
  (format t "~&child: ~?~%" control arguments)
  (finish-output))

(when (string= *mode* "drain")
  (sb-sys:enable-interrupt
   sb-unix:sigterm
   (lambda (signal info context)
     (declare (ignore signal info context))
     ;; Only record it. The main thread does the work.
     (setf (first *signalled*) (sb-thread:thread-name sb-thread:*current-thread*)))))

(defparameter *server* (start-server *port* :max-thread-count 4 :max-accept-count 6
                                            :persistent-connections-p nil))
(say "listening, mode ~A" *mode*)

(if (string= *mode* "default")
    (progn (sleep 30) (say "not signalled within 30 seconds") (uiop:quit 9))
    (progn
      (wait-until (lambda () (first *signalled*)) :timeout 30)
      (say "SIGTERM handler ran in thread ~S; ~D handler~:P in flight"
           (first *signalled*) (first *running*))
      (let* ((start (now))
             (drained? (wait-until (lambda () (zerop (first *running*))) :timeout *deadline*)))
        (say "drain ~:[deadline passed~;complete~] after ~,2F s; ~D still in flight"
             drained? (seconds-since start) (first *running*))
        (let ((stop-start (now)))
          (clack:stop *server*)
          (say "clack:stop returned after ~,2F s" (seconds-since stop-start)))
        (finish-output)
        ;; :abort t so a handler still running cannot delay the exit.
        (sb-ext:exit :code (if drained? 0 3) :abort t))))
