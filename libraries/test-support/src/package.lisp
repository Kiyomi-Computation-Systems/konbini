(defpackage #:konbini.lib.test-support
  (:documentation "Test support for every Konbini system.

The property-test harness: a seeded splitmix64 random source, generators
(plain functions of the source), a delta-debugging shrinker and
CHECK-PROPERTY. Assert on it from a Parachute test:
  (true (check-property name generator predicate))

The test runner behind `make test`: RUN-PACKAGE-TESTS! and TEST-COMMAND!.

The structural checks behind `make lint` and `make verify-sealed`:
KEYWORD-LOOP-LINES, NLET-PROBLEMS (an NLET self-call outside tail position)
and SEAL-VIOLATIONS.

The boundary checks behind `make check-boundaries` (ADR 0002, \"Enforcement
and verification\"): the pure decisions LAYOUT-FINDINGS, DEPENDENCY-FINDINGS
LOAD-FINDINGS, CLOSURE-FINDINGS and PROFILE-FINDINGS, and SYSTEM-FACTS,
OBSERVE-LOAD!, OBSERVE-PROFILE!, READ-PROFILE-DECLARATIONS and
BOUNDARY-COMMAND!, which read the facts they judge.

The model and traceability lint behind `make lint` (verification plan,
\"Layer 0\"): READ-ORG-DOCUMENT, the checks TRANSITION-ID-FINDINGS,
MATRIX-FINDINGS, SHARED-RULE-CITATION-FINDINGS, COVERAGE-MANIFEST-FINDINGS
and SHARED-RULE-TABLE-FINDINGS, all pure, and MODEL-LINT-FINDINGS and
MODEL-LINT-COMMAND!, which run them all.")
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
   ;; The nlet lint
   #:nlet-problems
   #:nlet-findings
   #:nlet-finding
   #:nlet-finding-file
   #:nlet-finding-line
   #:nlet-finding-name
   #:nlet-finding-kind
   #:nlet-finding-reason
   #:nlet-finding-operator
   ;; The Org reader of the model lint
   #:org-document
   #:org-document?
   #:org-document-name
   #:org-document-lines
   #:org-document-elements
   #:org-heading
   #:org-heading?
   #:org-heading-level
   #:org-heading-text
   #:org-heading-line
   #:org-table
   #:org-table?
   #:org-table-line
   #:org-table-heading
   #:org-table-header
   #:org-table-rows
   #:org-row
   #:org-row-line
   #:org-row-cells
   #:org-terminal-line
   #:org-terminal-line?
   #:org-terminal-line-line
   #:org-terminal-line-heading
   #:org-terminal-line-states
   #:read-org-document
   #:document-headings
   #:document-tables
   #:plain-text
   ;; The model and traceability lint
   #:lint-finding
   #:lint-finding-file
   #:lint-finding-line
   #:lint-finding-heading
   #:lint-finding-rule
   #:lint-finding-subject
   #:lint-finding-message
   #:lint-finding-text
   #:transition-row
   #:transition-row-id
   #:transition-row-line
   #:transition-row-withdrawn?
   #:transition-rows
   #:cited-transition-ids
   #:matrix-exempt?
   #:transition-id-findings
   #:cross-document-id-findings
   #:retired-ids
   #:retired-id-in-test-findings
   #:matrix-findings
   #:shared-rule-citation-findings
   #:shared-rule-table-findings
   #:coverage-manifest-findings
   #:coverage-test-findings
   #:defined-test-names
   #:system-definition-sources
   #:duplicate-definition-findings
   #:conformance-assignment
   #:make-conformance-assignment
   #:conformance-assignment-service
   #:conformance-assignment-group
   #:conformance-assignment-adapter
   #:read-conformance-groups
   ;; The conformance group and run protocol
   #:conformance-group
   #:conformance-group?
   #:make-conformance-group
   #:conformance-group-name
   #:conformance-group-documentation
   #:conformance-group-case-names
   #:conformance-group-invalid
   #:conformance-group-invalid-reason
   #:conformance-form-invalid
   #:conformance-form-invalid-reason
   #:check-conformance-group
   #:conformance-group-failures
   #:define-conformance-run
   #:conformance-run-test
   #:conformance-run-test-service
   #:conformance-run-test-group
   #:conformance-run-test-adapter-label
   #:conformance-runs
   #:conformance-run
   #:conformance-run?
   #:make-conformance-run
   #:conformance-run-service
   #:conformance-run-group
   #:conformance-run-adapter
   #:conformance-run-package-name
   #:conformance-run-case-names
   #:conformance-run-records
   #:conformance-run-test-case-names
   #:suite-groups
   #:conformance-suite-invalid
   #:conformance-suite-invalid-package-name
   #:conformance-suite-invalid-reason
   #:suite-group-names
   ;; The conformance lint
   #:service-conformance
   #:service-conformance?
   #:make-service-conformance
   #:service-conformance-service
   #:service-conformance-suites-depended-on
   #:service-conformance-suites-of-consumed-libraries
   #:service-conformance-runs
   #:conformance-lint-findings
   #:conformance-lint-command!
   #:+model-documents+
   #:+coverage-manifest-path+
   #:+conformance-groups-path+
   #:+verification-plan-path+
   #:model-lint-findings
   #:model-lint-command!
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
   #:system-definition-file
   #:project-system-names
   #:verify-sealed-command!
   ;; The boundary checks
   #:system-fact
   #:make-system-fact
   #:system-fact-name
   #:system-fact-file
   #:system-fact-depends-on
   #:system-fact-component-files
   #:system-fact-reaches
   #:profile-declaration
   #:make-profile-declaration
   #:profile-declaration-system
   #:profile-declaration-package
   #:profile-declaration-factory
   #:profile-declaration-build-only
   #:profile-observation
   #:make-profile-observation
   #:profile-observation-system
   #:profile-observation-status
   #:profile-observation-manifest-packages
   #:profile-observation-router-changes
   #:closure-findings
   #:provider-systems
   #:profile-findings
   #:read-profile-declarations
   #:observe-profile!
   #:package-fact
   #:make-package-fact
   #:package-fact-name
   #:package-fact-uses
   #:package-fact-imports-from
   #:package-fact-exports-from
   #:load-observation
   #:make-load-observation
   #:load-observation-system
   #:load-observation-mode
   #:load-observation-status
   #:load-observation-loaded-systems
   #:load-observation-packages
   #:load-observation-threads
   #:load-observation-descriptors
   #:load-observation-changed-globals
   #:load-observation-foreign-libraries
   #:boundary-finding
   #:make-boundary-finding
   #:boundary-finding-rule
   #:boundary-finding-subject
   #:boundary-finding-detail
   #:boundary-finding-text
   #:system-family
   #:layout-findings
   #:dependency-findings
   #:aggregation-findings
   #:binary-findings
   #:load-plan
   #:load-findings
   #:definition-files
   #:system-facts
   #:observe-load!
   #:boundary-command!))
