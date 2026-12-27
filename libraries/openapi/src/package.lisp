(defpackage #:konbini.lib.openapi
  (:documentation "The OpenAPI contract as pure values (ADR 0008): the
canonical form of a JSON value (RFC 8785) and its SHA-256 digest, and the
checks of the application base document and of one capability fragment. A
document is a konbini.lib.json value; this package reads no source, no file
and no environment, and keeps no state. The checks here are those of one
document; what needs several of them, or the schema, is composition.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.json
                #:json-object? #:json-object-get #:json-object-members
                #:json-array? #:json-value?)
  (:import-from #:konbini.lib.http
                #:parse-route-template #:template-invalid #:template-invalid-reason)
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
   #:base-invalid))
