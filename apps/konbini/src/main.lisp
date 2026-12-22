;;;; The toplevel of the executable: the imperative shell of command.lisp.

(in-package #:konbini.app)

(defun make-toplevel (facts)
  "The function a build saves as the toplevel of its executable. FACTS, a
BUILD-FACTS, is fixed in it. When the executable starts, the function
disables the debugger, so an unhandled condition ends the process with a
nonzero status and never with a prompt (ADR 0015); it gives the arguments
after the program name to COMMAND-OUTCOME, writes the two texts and exits
with the status."
  (check-type facts build-facts)
  (lambda ()
    (sb-ext:disable-debugger)
    (multiple-value-bind (status out err)
        (command-outcome (rest sb-ext:*posix-argv*) facts
                         (floor (sb-ext:dynamic-space-size) (* 1024 1024)))
      (write-string out *standard-output*)
      (finish-output *standard-output*)
      (write-string err *error-output*)
      (finish-output *error-output*)
      (sb-ext:exit :code status))))
