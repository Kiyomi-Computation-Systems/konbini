;;; The test entry point: `make test`, `make test-verbose` and
;;; `make test-system` load this file under the development compiler policy. The
;;; arguments after --end-toplevel-options are the report mode and a system
;;; name. SBCL removes its own options from the command line, so they are
;;; all that is left; they reach TEST-COMMAND! as strings and are never read
;;; as Lisp.
;;; The process exits 0 only when every test passed.

;;; SBCL ends a process that SIGTERM stops with status 0, which would read as
;;; tests that passed. End it at once with the status a shell gives a process
;;; that the signal killed.
(sb-sys:enable-interrupt sb-unix:sigterm
                         (lambda (signal information context)
                           (declare (ignore signal information context))
                           (sb-ext:exit :code 143 :abort t)))

(asdf:load-system "konbini.lib.test-support")

(uiop:quit (konbini.lib.test-support:test-command! (uiop:command-line-arguments)))
