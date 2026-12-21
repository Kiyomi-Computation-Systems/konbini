(defpackage #:konbini.lib.logging
  (:documentation "Structured logging: one event, one line of JSON
(AGENTS.md, \"Logs\"; ADR 0009, \"Secret handling and inspection\"; ADR
0015, \"Garbage collection\"). The docstrings of the exported names are the
contract.")
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet)
  (:export
   ;; levels
   #:+levels+ #:level? #:level-name #:parse-level #:level-enabled?
   ;; events
   #:+unprintable+ #:event-code? #:field-name?
   #:event #:make-event #:event-time-ms #:event-level #:event-code #:event-fields
   #:invalid-event #:invalid-event-reason
   ;; encoder
   #:format-rfc-3339 #:encode-event
   ;; garbage collection
   #:+gc-pause-threshold-ms+ #:gc-event
   ;; sink
   #:sink #:make-sink #:sink-minimum-level #:log-event!
   ;; stream writer
   #:stream-writer #:make-stream-writer #:write-line!
   #:stream-writer-dropped-lines #:stream-writer-line-function))
