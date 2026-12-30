(in-package #:konbini.lib.idempotency)

;;;; The record table (ADR 0005, "Library migration fragments"). A published
;;;; version is never edited: a change is a new version.

(defun idempotency-fragment ()
  "The MIGRATION-FRAGMENT of the record table. A service that consumes the library
applies each version, in order, in a migration of its own that holds nothing else,
and its tests assert that KONBINI.LIB.SQLITE:MIGRATION-FRAGMENT-FINDINGS of its
registry and this fragment is empty.

Version 1 creates the table idempotency_records: one row for each RECORD-NAME, the
digest of its request, the wall-clock time it was stored, in Unix milliseconds, and
the response. The rows belong to the service's database, and this library alone
reads and writes them."
  (make-migration-fragment
   "konbini.lib.idempotency"
   '((1
      "CREATE TABLE idempotency_records (
  subject TEXT NOT NULL,
  method TEXT NOT NULL,
  path TEXT NOT NULL,
  operation TEXT NOT NULL,
  idempotency_key TEXT NOT NULL,
  request_digest BLOB NOT NULL CHECK (length(request_digest) = 32),
  stored_at_ms INTEGER NOT NULL,
  status INTEGER NOT NULL CHECK (status BETWEEN 200 AND 599),
  headers TEXT NOT NULL,
  media_type TEXT,
  body BLOB,
  PRIMARY KEY (subject, method, path, operation, idempotency_key),
  CHECK ((media_type IS NULL) = (body IS NULL))
) STRICT"
      "CREATE INDEX idempotency_records_by_stored_at ON idempotency_records (stored_at_ms)"))))
