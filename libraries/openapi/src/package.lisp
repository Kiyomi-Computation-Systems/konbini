(defpackage #:konbini.lib.openapi
  (:documentation "The OpenAPI contract as pure values (ADR 0008): the
canonical form of a JSON value (RFC 8785) and its SHA-256 digest, and the
checks of the application base document and of one capability fragment. A
document is a konbini.lib.json value; this package reads no source, no file
and no environment, and keeps no state. The one exception is
EMBEDDED-DOCUMENT, which reads the JSON of a source while it is compiled. The checks here are those of one
document; what needs several of them, or the schema, is composition.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.json
                #:json-object? #:json-object-get #:json-object-members
                #:json-object-from-alist
                #:json-array? #:json-value?)
  (:import-from #:konbini.lib.http
                #:parse-route-template #:template-invalid #:template-invalid-reason
                #:+problem-type-prefix+ #:+problem-media-type+ #:+problem-members+
                #:problem-catalog #:extend-problem-catalog #:find-catalog-entry #:entry-owner
                #:entry-status #:entry-members
                #:catalog-invalid #:catalog-invalid-reason
                #:mount-map #:mount-map-entries #:group-mount-of
                #:route-table #:route-table-routes #:route-method #:route-path-template
                #:route-operation
                #:operation-id #:operation-kind #:operation-authentication #:operation-principal
                #:operation-budget
                #:operation-validator #:operation-body
                #:operation-idempotency-key)
  (:import-from #:konbini.lib.json
                #:json-equal? #:parse-json #:format-wire-timestamp #:parse-wire-timestamp
                #:wire-timestamp-malformed)
  (:import-from #:konbini.lib.uuidv7 #:uuidv7?)
  (:import-from #:serapeum #:nlet)
  (:export
   ;; canonical form
   #:canonical-json
   #:canonical-digest
   #:canonical-unwritable
   #:canonical-unwritable-reason
   ;; checks
   #:check-fragment
   #:fragment
   #:fragment?
   #:fragment-capability
   #:fragment-document
   #:check-base
   #:base
   #:base?
   #:base-document
   #:document-invalid
   #:document-invalid-reason
   #:document-invalid-pointer
   #:document-invalid-detail
   #:fragment-invalid
   #:base-invalid
   ;; schema evaluator
   #:+schema-profiles+
   #:check-schema
   #:validate
   #:violation
   #:violation?
   #:violation-instance-pointer
   #:violation-schema-pointer
   #:violation-keyword
   #:+violation-limit+
   #:schema-invalid
   #:schema-invalid-reason
   #:schema-invalid-pointer
   #:schema-invalid-keyword
   ;; the official schema
   #:+official-schema-name+
   #:+official-schema-digest+
   #:official-schema
   #:check-structure
   #:structure-invalid
   ;; route comparison
   #:route-triple
   #:route-triple?
   #:make-route-triple
   #:triple-method
   #:triple-template
   #:triple-operation-id
   #:table-triples
   #:document-triples
   #:compare-routes
   #:comparison-failed
   #:comparison-failed-reason
   #:comparison-failed-triple
   ;; composition
   #:+added-responses+
   #:compose
   #:composition-failed
   #:composition-failed-reason
   #:composition-failed-capability
   #:composition-failed-pointer
   #:composition-failed-detail
   #:compose-problems
   #:finding #:finding? #:finding-reason #:finding-pointer #:finding-detail
   #:publication-findings #:find-operation #:request-findings #:response-findings
   #:ledger-findings
   #:embedded-document #:generated-document-path
   #:embedded-document-unavailable #:embedded-document-unavailable-source
   #:embedded-document-unavailable-reason))
