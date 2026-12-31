(defpackage #:konbini.service.fake-akaibu.http
  (:documentation "The HTTP facet of konbini.service.fake-akaibu: the
capability archives, one small resource, items, each of the subject that made it, a
second creation that takes an idempotency key, and an operation that names its caller.
Every operation is authenticated and asks the deletion fence (ADR 0012).
Loading this system registers nothing: the application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http
                #:make-operation-stages #:make-refusal #:outcome-refusal
                #:make-validation-issue #:make-body-validator #:if-match?
                #:make-cursor-scope #:encode-cursor #:read-page-request
                #:page-request-limit #:page-request-after #:collection-envelope
                #:make-entity-tag #:retrieval-response #:created-response)
  (:import-from #:konbini.lib.idempotency
                #:make-record-name #:make-keyed-request #:make-stored-response
                #:stored-response-status #:stored-response-headers #:stored-response-body)
  (:import-from #:konbini.lib.identity #:context-subject-id #:context-principal-kind)
  (:import-from #:konbini.lib.json
                #:json-object-from-alist #:json-object-get #:parse-json #:write-json
                #:format-wire-timestamp)
  (:import-from #:konbini.service.fake-akaibu
                #:item-id #:item-title #:item-note #:item-revision #:item-created-at
                #:list-items #:item-count #:find-item #:create-item! #:replace-item!
                #:look-up-save #:save-item! #:subject-purged?)
  (:export #:fake-akaibu-manifest #:fake-akaibu-fragment #:save-stage-functions
           #:fake-akaibu-administration-manifest #:fake-akaibu-administration-fragment))
