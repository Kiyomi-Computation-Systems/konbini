(in-package #:konbini.lib.deletion)

;;;; The purge, the fence and the listings of one participant's database (ADR 0012,
;;;; "Participant purge, receipt, and fence").

;;; The arguments

(defun require-type! (member value type)
  "Signal DELETION-VALUE-INVALID of MEMBER, a keyword, unless VALUE is of TYPE. CHECK-TYPE
is not used, for the connection neither: the report of its TYPE-ERROR prints the value, and
exchanged arguments put an identifier there."
  (unless (typep value type)
    (error 'deletion-value-invalid :member member)))

(defun identifier? (object)
  "True when OBJECT is a text with a character in it that SQLite stores and gives back: no
NUL, and no surrogate, which has no UTF-8 form. Its form beyond that is Koseki's."
  (and (stringp object)
       (plusp (length object))
       (notany (lambda (character)
                 (let ((code (char-code character)))
                   (or (zerop code) (<= #xD800 code #xDFFF))))
               object)))

(defun checked-identifier (member value)
  "A fresh copy of VALUE, the argument MEMBER, which must be an IDENTIFIER?."
  (require-type! member value '(satisfies identifier?))
  (copy-seq value))

;;; The fence and the purge

(defun stored-receipt (connection subject)
  "The receipt of SUBJECT, a fresh pair, or NIL."
  (let ((row (first (query-rows connection
                                "SELECT subject, deletion_operation FROM deletion_receipts WHERE subject = ?"
                                subject))))
    (and row (cons (first row) (second row)))))

(defun subject-fenced? (connection subject)
  "True when the database holds a receipt for SUBJECT, a subject's identifier: its data was
purged, and nothing may be written for it again. It reads the receipt table only, in a
transaction of either kind or in none, and writes nothing.

A request asks at its entry, directly after authentication, and again as the first step of
every transaction and every read that its handler makes, a no-op included: the first answer
can be out of date as soon as it is given. NIL holds only when it was asked inside the write
transaction that then writes, since no purge can commit until that one ends. A worker asks as the first step of each transaction that writes a row owned by a
subject. True is the outcome :SUBJECT-DELETED for a request and :DISCARDED for a worker (ADR
0012; ADR 0018, stages 2 and 7).

The conditions of KONBINI.LIB.SQLITE:QUERY-ROWS pass through, here and in every function
below: a fence that cannot be read is no answer. Signals DELETION-VALUE-INVALID :SUBJECT when
SUBJECT is no such text, and :CONNECTION, as every function below, when CONNECTION is none."
  (require-type! :connection connection 'connection)
  (and (stored-receipt connection (checked-identifier :subject subject)) t))

(defun purge-subject! (connection delete-function &key subject operation)
  "Purge SUBJECT for the deletion operation OPERATION, two identifiers, in the write
transaction that CONNECTION is in. Two values, the outcome and a receipt:

  :PURGED RECEIPT          DELETE-FUNCTION ran and RECEIPT, (SUBJECT . OPERATION), was written
  :ALREADY-PURGED RECEIPT  a receipt was there: nothing was deleted or written, and RECEIPT is
                           the stored one, whose operation may be an earlier one

DELETE-FUNCTION is the service's. It is called with CONNECTION and SUBJECT, removes every row
of the subject from every table of the service, and removes the subject's idempotency records
with KONBINI.LIB.IDEMPOTENCY:DELETE-SUBJECT-RECORDS! (ADR 0018). Its answer is ignored. What
it forgets stays for ever, those records too: every later purge finds the receipt and does
not call it again.

The caller owns the transaction, and :PURGED is answered before it commits: a caller that
rolls back afterwards holds :PURGED and no receipt. Act on the answer only after the
transaction form has returned it:

  (with-write-transaction (connection)
    (purge-subject! connection #'delete-rows! :subject subject :operation operation))

The delete and the receipt commit or go back together. When DELETE-FUNCTION or the write of
the receipt signals, or leaves in another way, neither remains, even if the caller goes on
and commits. A storage error passes through; the participant port makes it the retryable
failure of ADR 0012, whose other results are the port's own.

Signals PURGE-TRANSACTION-REQUIRED outside a write transaction, and DELETION-VALUE-INVALID
:DELETE-FUNCTION, :SUBJECT or :OPERATION."
  (require-type! :connection connection 'connection)
  (require-type! :delete-function delete-function 'function)
  (let ((subject (checked-identifier :subject subject))
        (operation (checked-identifier :operation operation)))
    (unless (connection-in-write-transaction? connection)
      (error 'purge-transaction-required))
    ;; a savepoint, since the transaction is the caller's
    (with-write-transaction (connection)
      (let ((stored (stored-receipt connection subject)))
        (cond (stored (values :already-purged stored))
              (t (funcall delete-function connection subject)
                 (execute! connection
                           "INSERT INTO deletion_receipts (subject, deletion_operation) VALUES (?, ?)"
                           subject operation)
                 (values :purged (cons subject operation))))))))

;;; The listings

(defun deletion-receipts (connection)
  "Every receipt that the database holds, as a fresh list of pairs (SUBJECT . OPERATION), in
the order of the UTF-8 octets of the subject: the service's :DELETION-RECEIPTS (ADR 0002). In
a transaction of either kind or in none; nothing is written."
  (require-type! :connection connection 'connection)
  (mapcar (lambda (row) (cons (first row) (second row)))
          (query-rows connection
                      "SELECT subject, deletion_operation FROM deletion_receipts ORDER BY subject")))

(defun without-repeats (sorted)
  "A fresh list of the strings of SORTED, equal ones side by side, each once."
  (nlet next ((rest sorted) (kept '()))
    (cond ((endp rest) (nreverse kept))
          ((and kept (string= (first rest) (first kept))) (next (rest rest) kept))
          (t (next (rest rest) (cons (first rest) kept))))))

(defun data-subjects (connection list-function)
  "The subjects that hold a row of the service, as a fresh list of strings, each once, in the
order of their UTF-8 octets: the service's :DELETION-SUBJECTS, ADR 0012's list-data-subjects.

LIST-FUNCTION is the service's. It is called with CONNECTION and answers a list of the
subjects of every row other than a receipt, in any order and with repeats, those of
KONBINI.LIB.IDEMPOTENCY:RECORD-SUBJECTS among them. Where its several queries must agree, the
caller makes a read transaction.

A subject that holds a row beside its receipt is listed: it is a defect, and is not hidden.
Nothing is written. Signals DELETION-VALUE-INVALID :LIST-FUNCTION, or :DATA-SUBJECTS when the
answer is not a list of identifiers."
  (require-type! :connection connection 'connection)
  (require-type! :list-function list-function 'function)
  (let ((subjects (funcall list-function connection)))
    (unless (and (alexandria:proper-list-p subjects) (every #'identifier? subjects))
      (error 'deletion-value-invalid :member :data-subjects))
    (without-repeats (sort (copy-list subjects) #'string<))))
