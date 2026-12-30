(defpackage #:konbini.lib.http.conformance
  (:documentation "The conformance suite of konbini.lib.http (ADR 0018,
\"Conformance suites\"; ADR 0002, \"Shared-library conformance secondary
system\"). It exports the group REQUEST-STAGE-ORDER and the adapter a service
supplies for it. Loading this system defines no test and runs nothing: a
service's /tests system runs the group with DEFINE-CONFORMANCE-RUN of
konbini.lib.test-support.

The suite is test code. It depends only on its library and on
konbini.lib.test-support, so it uses no other library's package; it makes no
request context itself, and gets one from the adapter.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http
                #:route-manifest #:manifest-operations #:operation-id #:operation-method
                #:operation-authentication #:operation-validator #:operation-body
                #:operation-template #:operation-query #:operation-idempotency-key
                #:template-parameter-names
                #:operation-token-rules #:operation-budget
                #:+request-stages+ #:route-answer-problem-code
                #:make-request-head #:head-content-type #:head-accept #:head-if-match
                #:head-idempotency-key
                #:make-application-stages #:make-refusal #:refusal? #:refusal-stage
                #:refusal-code #:outcome-problem-code)
  (:import-from #:konbini.lib.test-support #:make-conformance-group)
  (:export
   #:+request-defects+
   #:request-stage-adapter
   #:request-stage-adapter?
   #:make-request-stage-adapter
   #:request-stage-order
   #:request-stage-order-waivers
   #:conformance-groups))
