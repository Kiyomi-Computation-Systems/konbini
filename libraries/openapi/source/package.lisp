(defpackage #:konbini.lib.openapi.source
  (:documentation "The strict reader of the OpenAPI sources (ADR 0008,
\"Source layout and fragment profile\"). It reads libyaml's event stream
through cl-libyaml and gives a konbini.lib.json value, or SOURCE-REFUSED
with a reason, a line and a column. It is given text and reads no file, no
environment and no network. It is a tool of the build and the tests and is
in no build profile.")
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.json
                #:json-object-from-alist #:json-array-from-list #:parse-json
                #:json-malformed #:+json-max-depth+)
  (:export
   #:read-source
   #:source-refused
   #:source-refused-reason
   #:source-refused-line
   #:source-refused-column
   #:source-refused-message
   #:+source-max-depth+
   #:+source-max-octets+))
