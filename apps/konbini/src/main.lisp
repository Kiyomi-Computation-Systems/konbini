;;;; The toplevel of the executable: the imperative shell of command.lisp.

(in-package #:konbini.app)

(defun make-toplevel (facts)
  "The function a build saves as the toplevel of its executable. FACTS, a
BUILD-FACTS, is fixed in it. When the executable starts, the function, in
this order (ADR 0015, \"Failing safely\" and \"Randomness and encoding\"):

1. disables the debugger, so nothing in the process ever waits at a prompt;
2. installs the failure hook (INSTALL-FAILURE-HOOK!): from here on a
   condition that no thread handles is one JSON line on standard error and
   never a backtrace;
3. when the arguments are exactly `serve`, installs the signal handlers, so
   the time in which SIGTERM or SIGINT still gets SBCL's default is as short
   as it can be made; it cannot be made nothing;
4. makes the streams UTF-8 (USE-UTF-8-STREAMS!);
5. gives the arguments after the program name to COMMAND-OUTCOME, writes the
   two texts and exits with the status. For the action :SERVE it reseeds
   *RANDOM-STATE* (RESEED-RANDOM-STATE!: the other actions use no random
   number and so read no random source), installs the collector's hook and
   calls SERVE! on the profile that FACTS' factory
   makes, so FACTS must hold one, with the boxes its hooks and handlers
   count in, and exits with the status that returns. For the action
   :EFFECTIVE-CONFIG it calls RUN-EFFECTIVE-CONFIG! on the profile and exits
   with its status. For the action of an
   operator command it makes SIGTERM and SIGINT interrupt the command
   (INSTALL-COMMAND-SIGNAL-HANDLERS!), calls RUN-OPERATOR-COMMAND! on the
   profile and exits with its status. The command unwinds inside
   RUN-OPERATOR-COMMAND!, where its cleanup forms run; the exit itself does
   not unwind again.

The exit of `serve` does not unwind and waits for no thread: after an incomplete
shutdown a request or a worker may still be running, and the process must
end within its bound (ADR 0007), and no thread of it may be unwound out of a
database call. SERVE! has written its last line by then, and the log's writer
flushes each line as it writes it."
  (check-type facts build-facts)
  (let ((factory (build-facts-profile-factory facts)))
    (check-type factory function)
    (lambda ()
      (sb-ext:disable-debugger)
      (let ((failure-box (make-failure-box))
            (signal-box (make-signal-box))
            (arguments (rest sb-ext:*posix-argv*)))
        (install-failure-hook! failure-box)
        (when (equal '("serve") arguments)
          (install-signal-handlers! signal-box))
        (use-utf-8-streams!)
        (multiple-value-bind (status out err action)
            (command-outcome arguments facts (running-heap-mb))
          (write-string out *standard-output*)
          (finish-output *standard-output*)
          (write-string err *error-output*)
          (finish-output *error-output*)
          (case action
            ((nil) (sb-ext:exit :code status))
            (:serve
             (let ((gc-box (make-gc-box (gc-total-ms))))
               (reseed-random-state!)
               (install-gc-hook! gc-box)
               (sb-ext:exit :code (serve! (funcall factory)
                                          :signal-box signal-box
                                          :install-signal-handlers? nil
                                          :failure-box failure-box
                                          :gc-box gc-box
                                          :facts facts)
                            :abort t)))
            (:effective-config
             (let ((status (run-effective-config! (funcall factory))))
               (finish-output *standard-output*)
               (sb-ext:exit :code status :abort t)))
            (t
             ;; An operator command: one thread, which unwinds before it exits.
             (install-command-signal-handlers!)
             (let ((status (run-operator-command! action (funcall factory) facts)))
               (finish-output *standard-output*)
               ;; The command has unwound and written its last line. A signal
               ;; from here on finds nothing to interrupt.
               (sb-ext:exit :code status :abort t)))))))))
