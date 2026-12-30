(in-package #:konbini.lib.deletion)

;;;; The receipt table (ADR 0005, "Library migration fragments"). A published version is
;;;; never edited: a change is a new version.

(defun deletion-receipt-fragment ()
  "The MIGRATION-FRAGMENT of the receipt table. A service that consumes the library applies
each version, in order, in a migration of its own that holds nothing else, and its tests
assert that KONBINI.LIB.SQLITE:MIGRATION-FRAGMENT-FINDINGS of its registry and this fragment
is empty.

Version 1 creates the table deletion_receipts: one row for each purged subject, its
identifier and that of the deletion operation that purged it, and no other data (ADR 0012).
The rows belong to the service's database, are kept for ever, and this library alone reads
and writes them."
  (make-migration-fragment
   "konbini.lib.deletion"
   '((1
      "CREATE TABLE deletion_receipts (
  subject TEXT NOT NULL PRIMARY KEY,
  deletion_operation TEXT NOT NULL
) STRICT"))))
