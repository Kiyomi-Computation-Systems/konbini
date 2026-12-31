(defpackage #:konbini.lib.http
  (:documentation "The public HTTP surface as pure values: mounts, provider
route templates, route manifests and the composed route table (ADR 0003;
the descriptor fields of ADR 0008); and Problem Details: the catalog check,
the Problem value and its JSON, validation issues, and the shared outcome
names of ADR 0018; the request stages that take a request from the
in-flight limit to the service operation; and the wire conventions a provider
uses: cursors, the collection envelope, entity tags and creation.

Nothing here opens a socket, reads the clock or the environment, or keeps
state. It reads a request body only through the function its caller gives,
under a limit, in the request stages (ADR 0018). Every value made here is
immutable: its lists are fresh, and a caller that changes its own data
afterwards changes nothing here.

The manifest's data form is provisional until Phase 4 (decision 8 of the
Phase 2 plan): a provider writes plain data and needs no symbol of this
package to do it.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http.base64url
                #:base64url-text #:base64url-octets #:base64url-invalid)
  (:import-from #:konbini.lib.http.idempotency-key #:idempotency-key?)
  (:import-from #:konbini.lib.identity
                #:allows? #:context-principal-kind #:context-subject-id #:form-policy #:policy? #:policy-form)
  (:import-from #:konbini.lib.json
                #:snake-case-name? #:json-value? #:json-object-from-alist
                #:json-array-from-list #:parse-json #:json-malformed
                #:json-object #:json-object? #:json-object-get #:json-object-members
                #:json-array? #:write-json)
  (:import-from #:konbini.lib.uuidv7 #:uuidv7?)
  (:export
   ;; conditions
   #:http-surface-error
   #:mount-invalid #:mount-invalid-reason #:mount-invalid-capability
   #:mount-invalid-other-capability
   #:template-invalid #:template-invalid-reason #:template-invalid-position
   #:manifest-invalid #:manifest-invalid-reason #:manifest-invalid-position
   #:composition-invalid #:composition-invalid-reason
   #:composition-invalid-operations #:composition-invalid-capabilities
   #:catalog-invalid #:catalog-invalid-reason #:catalog-invalid-position
   #:catalog-invalid-code
   #:problem-invalid #:problem-invalid-reason
   ;; paths
   #:+api-version-root+
   #:mount-fault
   #:mounts-overlap?
   #:mount-map #:mount-map? #:validate-mounts #:mount-map-entries #:mount-of
   #:route-template #:route-template? #:parse-route-template
   #:template-string #:template-segments #:template-parameter-names
   #:template-structural-key
   ;; manifest
   #:+route-methods+ #:+route-kinds+
   #:route-manifest #:route-manifest? #:read-route-manifest
   #:manifest-operations
   #:operation #:operation? #:operation-method #:operation-template
   #:operation-id #:operation-kind #:operation-policy #:operation-contract
   #:operation-handler-factory
   #:operation-authentication #:operation-validator #:operation-body
   #:operation-idempotency-key #:operation-query #:operation-principal
   #:operation-token-rules #:operation-budget
   #:operation-allows?
   ;; table
   #:route-table #:route-table? #:compose-route-table #:route-table-routes
   #:route #:route? #:route-method #:route-path-template #:route-capability #:route-mount #:group-mount-of
   #:route-operation
   #:find-route
   ;; problems
   #:+problem-type-prefix+ #:+request-instance-prefix+ #:+problem-media-type+
   #:+required-problems+ #:+problem-members+
   #:problem-catalog #:problem-catalog? #:read-problem-catalog
   #:extend-problem-catalog #:entry-owner
   #:catalog-entries #:find-catalog-entry
   #:catalog-entry #:catalog-entry? #:entry-type #:entry-code #:entry-status
   #:entry-title #:entry-detail #:entry-members
   #:+issue-locations+
   #:validation-issue #:validation-issue? #:make-validation-issue
   #:issue-location #:issue-code #:issue-detail #:issue-pointer
   #:issue-parameter
   #:problem #:problem? #:make-problem
   #:problem-type #:problem-title #:problem-status #:problem-detail
   #:problem-instance #:problem-code #:problem-request-id #:problem-issues
   #:problem-json
   #:unexpected-condition-problem
   ;; outcomes
   #:+shared-outcomes+ #:outcome-problem-code #:outcome-problem
   #:route-answer-problem-code
   ;; stages
   #:+request-stages+
   #:stage-protocol-violated #:stage-protocol-violated-stage
   #:request-head #:request-head? #:make-request-head
   #:head-content-length #:head-content-type #:head-accept #:head-if-match
   #:head-idempotency-key
   #:refusal #:refusal? #:make-refusal #:outcome-refusal
   #:refusal-code #:refusal-issues #:refusal-retry-after #:refusal-allow
   #:refusal-members #:refusal-member-fault #:refusal-stage #:refusal-problem
   #:application-stages #:application-stages? #:make-application-stages
   #:operation-stages #:operation-stages? #:make-operation-stages
   #:operation-stages-fault #:operation-stages-fit? #:operation-stages-private-value?
   #:read-body-within
   #:run-request-stages
   ;; unknown members
   #:unknown-member-issues #:make-body-validator
   ;; cursors
   #:+cursor-lifetime-ms+ #:+cursor-clock-skew-ms+ #:+cursor-maximum-length+ #:cursor-unencodable
   #:cursor-key #:cursor-key? #:make-cursor-key
   #:cursor-scope #:cursor-scope? #:make-cursor-scope
   #:encode-cursor #:decode-cursor
   ;; pagination
   #:+page-limit-default+ #:+page-limit-maximum+
   #:page-request #:page-request? #:page-request-limit #:page-request-after
   #:read-page-request #:unknown-parameter-issues #:collection-envelope
   ;; validators and creation
   #:make-entity-tag #:if-none-match? #:if-match? #:retrieval-response #:created-response
   #:no-content-response))
