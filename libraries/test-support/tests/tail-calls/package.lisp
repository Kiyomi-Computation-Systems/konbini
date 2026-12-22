(defpackage #:konbini.lib.test-support.tail-calls
  (:documentation "The deep-recursion tests of AGENTS.md, \"Compiler
policy\". They are a system of their own so that `make test` runs them
under the development policy and `make test-production` under the
production policy, each compiled into that policy's own fasl cache.")
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet)
  (:import-from #:parachute #:define-test #:is #:true))
