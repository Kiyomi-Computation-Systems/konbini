(defpackage #:konbini.lib.http
  (:documentation "The public HTTP surface as pure values: mounts, provider
route templates, route manifests and the composed route table (ADR 0003;
the descriptor fields of ADR 0008).

Nothing here opens a socket, reads a request body, reads the clock or the
environment, or keeps state. Every value made here is immutable: its lists
are fresh, and a caller that changes its own data afterwards changes
nothing here.

The manifest's data form is provisional until Phase 4 (decision 8 of the
Phase 2 plan): a provider writes plain data and needs no symbol of this
package to do it.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.json #:snake-case-name?)
  (:export
   ;; conditions
   #:http-surface-error
   #:mount-invalid #:mount-invalid-reason #:mount-invalid-capability
   #:mount-invalid-other-capability
   #:template-invalid #:template-invalid-reason #:template-invalid-position
   #:manifest-invalid #:manifest-invalid-reason #:manifest-invalid-position
   #:composition-invalid #:composition-invalid-reason
   #:composition-invalid-operations #:composition-invalid-capabilities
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
   ;; table
   #:route-table #:route-table? #:compose-route-table #:route-table-routes
   #:route #:route? #:route-method #:route-path-template #:route-capability
   #:route-operation
   #:find-route))
