(defpackage #:konbini.lib.config
  (:documentation "Typed, owner-scoped configuration (ADR 0009).

A KEY-DECLARATION describes one key. ASSEMBLE-CONFIGURATION turns a list of
declarations, the environment an injected reader returns, and an injected
secret resolver into an immutable EFFECTIVE-CONFIG, or signals
INVALID-CONFIGURATION with every CONFIG-PROBLEM it found. A problem names
keys and an error class and never a supplied value.

This library is pure. It never reads the environment or a file: the
application shell supplies the reader and the resolver.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:mappend)
  (:import-from #:serapeum #:nlet)
  (:import-from #:trivia #:ematch)
  (:export
   ;; Values
   #:+redacted+
   #:environment-name
   #:parse-config-value
   #:secret-reference
   #:secret-reference-scheme
   #:secret-reference-payload
   #:parse-secret-reference
   #:secret-handle
   #:make-secret-handle
   #:reveal-secret
   #:resolve-secret-reference
   #:secret-key-text?
   #:secret-key-octets
   ;; Declarations
   #:key-declaration
   #:make-declaration
   #:declaration-key
   #:declaration-owner
   #:declaration-type
   #:declaration-sensitivity
   #:declaration-required?
   #:declaration-default-kind
   #:declaration-environment-name
   #:rule
   #:make-rule
   #:rule-keys
   #:rule-names
   #:declaration-set-problems
   ;; Conditions
   #:config-problem
   #:make-config-problem
   #:config-problem-class
   #:config-problem-names
   #:invalid-configuration
   #:invalid-configuration-problems
   #:secret-key-malformed
   #:secret-over-limit
   #:secret-over-limit-limit
   #:config-problem-limit
   #:secret-reference-max-octets
   #:declaration-max-octets
   #:invalid-declaration
   #:invalid-declaration-key
   #:invalid-declaration-reason
   #:invalid-declaration-set
   #:invalid-declaration-set-problems
   #:unknown-config-key
   #:unknown-config-key-key
   #:inapplicable-config-key
   #:inapplicable-config-key-key
   #:config-function-failed
   #:config-function-failed-role
   #:config-function-failed-key
   #:config-key-not-boolean
   #:config-key-not-boolean-key
   #:invalid-reader-entry
   ;; Assembly
   #:assemble-configuration
   #:effective-config
   #:config-context
   #:config-value
   #:config-true?
   #:config-applicable?
   #:config-slice
   ;; Report
   #:report-row
   #:report-row-key
   #:report-row-owner
   #:report-row-applicable?
   #:report-row-origin
   #:report-row-value
   #:effective-config-report))
