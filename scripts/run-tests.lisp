;;; The test entry point: `make test`, `make test-verbose` and
;;; `make test-system` load this file under the development compiler policy. The
;;; arguments after --end-toplevel-options are the report mode and a system
;;; name. SBCL removes its own options from the command line, so they are
;;; all that is left; they reach TEST-COMMAND! as strings and are never read
;;; as Lisp.
;;; The process exits 0 only when every test passed.
(asdf:load-system "konbini.lib.test-support")

(uiop:quit (konbini.lib.test-support:test-command! (uiop:command-line-arguments)))
