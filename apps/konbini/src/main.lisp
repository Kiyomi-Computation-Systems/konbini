;;;; The toplevel of the executable: the imperative shell of command.lisp.

(in-package #:konbini.app)

(defun make-toplevel (facts)
  "The function a build saves as the toplevel of its executable. FACTS, a
BUILD-FACTS, is fixed in it. When the executable starts, the function
disables the debugger, so an unhandled condition ends the process with a
nonzero status and never with a prompt (ADR 0015); it gives the arguments
after the program name to COMMAND-OUTCOME, writes the two texts and exits
with the status. For the action :SERVE it calls SERVE! on the profile that
FACTS' factory makes, so FACTS must hold one, and exits with the status that
returns. That exit does not unwind and waits for no thread: after an
incomplete shutdown a request or a worker may still be running, and the
process must end within its bound (ADR 0007), and no thread of it may be
unwound out of a database call. SERVE! has written its last line by then,
and the log's writer flushes each line as it writes it."
  (check-type facts build-facts)
  (let ((factory (build-facts-profile-factory facts)))
    (check-type factory function)
    (lambda ()
      (sb-ext:disable-debugger)
      (multiple-value-bind (status out err action)
          (command-outcome (rest sb-ext:*posix-argv*) facts
                           (floor (sb-ext:dynamic-space-size) (* 1024 1024)))
        (write-string out *standard-output*)
        (finish-output *standard-output*)
        (write-string err *error-output*)
        (finish-output *error-output*)
        (ecase action
          ((nil) (sb-ext:exit :code status))
          (:serve (sb-ext:exit :code (serve! (funcall factory)) :abort t)))))))
