(in-package #:konbini.lib.idempotency)

;;;; The records of a service's database (ADR 0003, "Idempotency and retries").
;;;; NOW-MS is the wall clock in Unix milliseconds, which the caller reads.

(defconstant +idempotency-window-ms+ (* 24 60 60 1000)
  "The retention window: a record of this age, 24 hours, or older is expired.")

(defun newest-expired-ms (now-ms)
  "The latest stored time that is expired at NOW-MS. A record stored then or
earlier is ignored and may be removed; a later one is inside the window. Every
statement below compares with it, so that the look, the store and the cleanup never
judge one record differently."
  (- now-ms +idempotency-window-ms+))

(deftype row-limit ()
  "A number of rows that SQLite can be given."
  '(integer 1 #.(1- (expt 2 63))))

(defun require-write-transaction! (connection)
  "Signal WRITE-TRANSACTION-REQUIRED unless CONNECTION is inside a write
transaction."
  (unless (connection-in-write-transaction? connection)
    (error 'write-transaction-required)))

(defun name-parameters (name)
  "The five parts of NAME in the order the statements bind them."
  (list (name-%subject name) (name-%method name) (name-%path name)
        (name-%operation name) (name-%key name)))

(defun changed-rows (connection)
  "The number of rows that the last INSERT or DELETE on CONNECTION changed."
  (values (query-value connection "SELECT changes()")))

(defun %find-record (connection keyed now-ms)
  "LOOK-UP-REQUEST, its arguments checked."
  (let ((row (first (apply #'query-rows connection
                           "SELECT request_digest, status, headers, media_type, body FROM idempotency_records WHERE subject = ? AND method = ? AND path = ? AND operation = ? AND idempotency_key = ? AND stored_at_ms > ?"
                           (append (name-parameters (keyed-%name keyed))
                                   (list (newest-expired-ms now-ms)))))))
    (if (null row)
        (values :first-use nil)
        (destructuring-bind (digest status headers media-type body) row
          (if (equalp digest (keyed-%digest keyed))
              (values :replay
                      (%make-stored-response status (parse-headers headers) media-type
                                             (and body (coerce body 'octet-vector))))
              (values :idempotency-key-reused nil))))))

(defun look-up-request (connection keyed now-ms)
  "What the records say of KEYED, a KEYED-REQUEST, at NOW-MS. Two values:

  :FIRST-USE NIL               no record is inside the window: the request runs
  :REPLAY STORED-RESPONSE      it succeeded inside the window
  :IDEMPOTENCY-KEY-REUSED NIL  the key was used inside the window for another
                               request (ADR 0018's outcome of that name)

This is the look of the idempotency gate, outside a transaction. It may be called
inside a transaction of either kind, as an early look before a slow call to another
system; the look that holds is RECHECK-REQUEST. An expired record is ignored,
removed or not. Nothing is written.

A replay is the service's to answer: the outcome alone says that the request is a
repeat, and the stored response need not be what is sent. The conditions of
KONBINI.LIB.SQLITE:QUERY-ROWS pass through, here and in every function below. An
argument of the wrong type is IDEMPOTENCY-VALUE-INVALID where it could be a value of
the request, for the connection too, where exchanged arguments put one, and a
TYPE-ERROR for the time and a limit."
  (require-type! :connection connection 'connection)
  (require-type! :request keyed 'keyed-request)
  (check-type now-ms integer)
  (%find-record connection keyed now-ms))

(defun recheck-request (connection keyed now-ms)
  "LOOK-UP-REQUEST again inside the write transaction of the operation, before it
writes: two requests with one new key can both pass the gate, and the second finds
the record of the first here (ADR 0003; ADR 0018, stage 10). Signals
WRITE-TRANSACTION-REQUIRED outside a write transaction, where the answer could be
out of date before it is used."
  (require-type! :connection connection 'connection)
  (require-type! :request keyed 'keyed-request)
  (check-type now-ms integer)
  (require-write-transaction! connection)
  (%find-record connection keyed now-ms))

(defun store-response! (connection keyed now-ms response)
  "Store RESPONSE, a STORED-RESPONSE, as the record of KEYED, stored at NOW-MS, in
the write transaction that CONNECTION is in, so that it commits or goes back with
the effects of the request. An expired record of the same name is replaced. Returns
no value.

Call it for every keyed request that succeeds, one that changed nothing else
included, and for no request that is refused (ADR 0003); give it the NOW-MS that
RECHECK-REQUEST was given. An operation of several transactions calls it in the one
that its record names.

Signals WRITE-TRANSACTION-REQUIRED outside a write transaction, and
RECORD-ALREADY-STORED when a record inside the window has the name."
  (require-type! :connection connection 'connection)
  (require-type! :request keyed 'keyed-request)
  (check-type now-ms integer)
  (require-type! :response response 'stored-response)
  (require-write-transaction! connection)
  (let ((parameters (name-parameters (keyed-%name keyed))))
    (apply #'execute! connection
           "DELETE FROM idempotency_records WHERE subject = ? AND method = ? AND path = ? AND operation = ? AND idempotency_key = ? AND stored_at_ms <= ?"
           (append parameters (list (newest-expired-ms now-ms))))
    (when (apply #'query-value connection
                 "SELECT 1 FROM idempotency_records WHERE subject = ? AND method = ? AND path = ? AND operation = ? AND idempotency_key = ?"
                 parameters)
      (error 'record-already-stored))
    (apply #'execute! connection
           "INSERT INTO idempotency_records (subject, method, path, operation, idempotency_key, request_digest, stored_at_ms, status, headers, media_type, body) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
           (append parameters
                   (list (keyed-%digest keyed) now-ms (response-%status response)
                         (headers-text response) (response-%media-type response)
                         (response-%body response)))))
  (values))

;;; The subjects

(defun record-subjects (connection)
  "The subjects that hold a record, as a fresh list of strings, each once, in the
order of their UTF-8 octets. An expired record counts while its row exists: a
service that takes part in deletion lists its subject until it is gone (ADR 0012).
In a transaction of either kind or in none; nothing is written."
  (require-type! :connection connection 'connection)
  (mapcar #'first (query-rows connection
                              "SELECT DISTINCT subject FROM idempotency_records ORDER BY subject")))

;;; Removal

(defun remove-expired-records! (connection now-ms limit)
  "Remove at most LIMIT records, 1 to 2^63 - 1, that are expired at NOW-MS, the
oldest first and of any subject, in the write transaction that CONNECTION is in.
Returns how many were removed: fewer than LIMIT means that none is left. Signals
WRITE-TRANSACTION-REQUIRED outside a write transaction.

A maintenance worker calls it in a transaction for each batch. A service without
one calls it in the transaction of a keyed request, after STORE-RESPONSE!, which
has by then replaced the request's own expired record. What commits is then the same
as when that record is deleted first, then at most LIMIT others, and the new one is
inserted last (Tenki's LOC-11)."
  (require-type! :connection connection 'connection)
  (check-type now-ms integer)
  (check-type limit row-limit)
  (require-write-transaction! connection)
  (execute! connection
            "DELETE FROM idempotency_records WHERE rowid IN (SELECT rowid FROM idempotency_records WHERE stored_at_ms <= ? ORDER BY stored_at_ms LIMIT ?)"
            (newest-expired-ms now-ms) limit)
  (changed-rows connection))

(defun delete-subject-records! (connection subject)
  "Delete every record of SUBJECT, a subject's identifier, whatever its age, in the
write transaction that CONNECTION is in: the part of a purge that is this
library's (ADR 0018). Returns how many were deleted. Signals
WRITE-TRANSACTION-REQUIRED outside a write transaction, and
IDEMPOTENCY-VALUE-INVALID :SUBJECT when SUBJECT is no such text."
  (require-type! :connection connection 'connection)
  (let ((subject (checked-text :subject subject)))
    (require-write-transaction! connection)
    (execute! connection "DELETE FROM idempotency_records WHERE subject = ?" subject)
    (changed-rows connection)))

(defun delete-record! (connection name)
  "Delete the record of NAME, a RECORD-NAME, whatever its age, in the write
transaction that CONNECTION is in. Returns true when there was one. For a service
that knows which of its records speaks of a person who is not their subject (Phase
3, decision 26); a later request with that key runs as a new one. Signals
WRITE-TRANSACTION-REQUIRED outside a write transaction."
  (require-type! :connection connection 'connection)
  (require-type! :name name 'record-name)
  (require-write-transaction! connection)
  (apply #'execute! connection
         "DELETE FROM idempotency_records WHERE subject = ? AND method = ? AND path = ? AND operation = ? AND idempotency_key = ?"
         (name-parameters name))
  (plusp (changed-rows connection)))
