(defpackage #:konbini.lib.deletion
  (:documentation "The participant side of account deletion (ADR 0012, \"Participants\";
ADR 0018, \"konbini.lib.deletion\"). The docstrings of the exported names are the
contract.

A service that holds subject data applies DELETION-RECEIPT-FRAGMENT in a migration of
its own (ADR 0005, \"Library migration fragments\") and supplies two functions: one
deletes a subject's rows, the other lists the subjects that hold rows. Its deletion
operations are then PURGE-SUBJECT!, DELETION-RECEIPTS and DATA-SUBJECTS, and each of its
write paths asks SUBJECT-FENCED? first.

A receipt is a pair, the subject's identifier and the identifier of the deletion
operation that purged it: (SUBJECT . OPERATION), two strings.

The library opens no transaction, reads no clock, runs no migration and logs nothing. It
knows its own table and none of the service's. No condition of it holds an identifier.")
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet)
  (:import-from #:konbini.lib.sqlite
                #:connection #:connection-in-write-transaction? #:execute!
                #:query-rows #:query-value #:make-migration-fragment
                #:with-write-transaction)
  (:export
   ;; conditions
   #:deletion-error
   #:deletion-value-invalid #:deletion-value-invalid-member
   #:purge-transaction-required
   ;; the table
   #:deletion-receipt-fragment
   ;; the participant
   #:subject-fenced? #:purge-subject! #:deletion-receipts #:data-subjects))
