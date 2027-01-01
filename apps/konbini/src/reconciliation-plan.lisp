;;;; What the reconciliation of deletions has to repair (WP38; ADR 0012, "Tombstone authority and
;;;; reconciliation", steps 1 and 2): pure. reconciliation.lisp reads the lists and does what is answered
;;;; here. There are two functions and not one, since the second is asked with Koseki's lists as they are
;;;; after the repairs of the first (the owner's answer 16A).
;;;;
;;;; The shapes, as the operations that read them answer:
;;;;   a RECEIPT    (SUBJECT . OPERATION), at most one for a subject in a participant's database;
;;;;   a TOMBSTONE  (SUBJECT . OPERATION), at most one for a subject;
;;;;   a PENDING    (SUBJECT OPERATION PARTICIPANT...), a deletion that is not completed and the participants
;;;;                whose acknowledgement it records, at most one for a subject.
;;;; A list can be long: each function walks each of its lists once and looks things up in a hash table.

(in-package #:konbini.app)

(defun receipt-actions (receipts tombstones pending)
  "Step 1, \"Receipts Koseki does not know\": what Koseki is to be told, a list of (SUBJECT . OPERATION).
RECEIPTS is a list of (PARTICIPANT . RECEIPTs), TOMBSTONES and PENDING what Koseki holds.

There is one for each subject that has a receipt and neither a tombstone nor a pending deletion, whatever
the operation of the receipt is. Two participants' receipts of one subject give one, that of the participant
whose identifier comes first. The order is by participant, then by subject, so that the same databases are
always repaired in the same order. Whether Koseki then deletes an account again or writes a tombstone is
Koseki's to find: this function knows no account."
  (declare (ignore receipts tombstones pending))
  (error 'application-not-built :name 'receipt-actions))

(defun missing-purges (participant receipts tombstones pending)
  "Step 2, \"Purges a participant lacks\": what PARTICIPANT is to purge, a list of (SUBJECT . OPERATION),
ascending by subject. RECEIPTS are its own, TOMBSTONES and PENDING what Koseki holds after step 1.

- For each tombstone whose subject has no receipt: the tombstone's subject and operation.
- For each pending deletion that records the acknowledgement of PARTICIPANT, and whose subject has no
  receipt: the subject and the operation of that deletion. One that PARTICIPANT has not acknowledged needs
  nothing here: the deletion worker calls it.

A receipt whose operation is another than the tombstone's is a receipt: the purge has run."
  (declare (ignore participant receipts tombstones pending))
  (error 'application-not-built :name 'missing-purges))
