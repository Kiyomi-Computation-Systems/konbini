(defpackage #:konbini.lib.test-support
  (:documentation "Test support for every Konbini system.

The property-test harness: a seeded splitmix64 random source, generators
(plain functions of the source), a delta-debugging shrinker and
CHECK-PROPERTY. Assert on it from a Parachute test:
  (true (check-property name generator predicate))

The test runner behind `make test`: RUN-PACKAGE-TESTS! and TEST-COMMAND!.

The structural checks behind `make lint` and `make verify-sealed`:
KEYWORD-LOOP-LINES and SEAL-VIOLATIONS.")
  (:use #:common-lisp)
  (:import-from #:alexandria #:iota #:mappend)
  (:import-from #:serapeum #:nlet)
  (:import-from #:trivia #:ematch)
  (:export
   ;; The random source
   #:random-source
   #:make-random-source
   #:random-source-next!
   #:draw-below
   #:draw-between
   #:draw-choice
   #:draw-weighted
   #:draw-boolean
   ;; Generators
   #:call-times
   #:gen-integer
   #:gen-choice
   #:gen-list
   #:gen-tuple
   #:gen-text
   #:gen-uuid
   ;; Shrinking
   #:shrink-list
   #:shrink-text
   #:shrink-integer
   #:shrink-value
   ;; Properties
   #:parse-seed
   #:default-seed
   #:check-property
   #:property-input
   #:property-failure
   #:property-failure-name
   #:property-failure-seed
   #:property-failure-case-number
   #:property-failure-input
   #:property-failure-shrunk
   #:property-failure-detail
   ;; The test runner
   #:*verbose-report?*
   #:run-package-tests!
   #:tests-failed
   #:tests-failed-package-name
   #:no-tests-found
   #:no-tests-found-package-name
   #:test-command!
   ;; The keyword-loop lint
   #:keyword-loop-lines
   #:keyword-loop-findings
   #:loop-finding
   #:loop-finding-file
   #:loop-finding-line
   #:lint-command!
   ;; The seal check
   #:seal-roots
   #:make-seal-roots
   #:seal-roots-project
   #:seal-roots-project-files
   #:seal-roots-vendor
   #:seal-roots-implementation
   #:repository-seal-roots
   #:resolved-system
   #:make-resolved-system
   #:resolved-system-name
   #:resolved-system-file
   #:seal-violation
   #:seal-violation-system
   #:seal-violation-file
   #:seal-violation-reason
   #:seal-violations
   #:dependency-names
   #:system-closure
   #:project-system-names
   #:verify-sealed-command!))
