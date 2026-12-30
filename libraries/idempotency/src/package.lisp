(defpackage #:konbini.lib.idempotency
  (:documentation "Idempotency records (ADR 0003, \"Idempotency and retries\";
ADR 0018, \"konbini.lib.idempotency\"). The docstrings of the exported names are
the contract.

A service makes a KEYED-REQUEST of a request that carries a key, at its
idempotency gate, and looks for the record with LOOK-UP-REQUEST. Inside the
write transaction of the operation it looks again with RECHECK-REQUEST, and
after its effects stores the response with STORE-RESPONSE!, on the same
connection and with the same time.

The library opens no transaction, reads no clock and runs no migration: a
service applies IDEMPOTENCY-FRAGMENT in migrations of its own (ADR 0005,
\"Library migration fragments\"). It looks at nothing inside a response. It logs
nothing, and no condition and no printed value of it holds a subject, a path, a
key, a digest or a part of a response.")
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.sqlite
                #:connection #:connection-in-write-transaction? #:execute!
                #:query-rows #:query-value #:make-migration-fragment)
  (:export
   ;; conditions
   #:idempotency-error
   #:idempotency-value-invalid #:idempotency-value-invalid-member
   #:write-transaction-required
   #:record-already-stored
   ;; the key and the request
   #:idempotency-key?
   #:record-name #:make-record-name #:record-name-subject #:record-name-method
   #:record-name-path #:record-name-operation #:record-name-key
   #:keyed-request #:make-keyed-request #:keyed-request-name
   ;; the response
   #:stored-response #:make-stored-response #:stored-response-status
   #:stored-response-headers #:stored-response-media-type #:stored-response-body
   ;; the table
   #:idempotency-fragment
   ;; the records
   #:+idempotency-window-ms+
   #:look-up-request #:recheck-request #:store-response!
   #:remove-expired-records! #:record-subjects #:delete-subject-records! #:delete-record!))
