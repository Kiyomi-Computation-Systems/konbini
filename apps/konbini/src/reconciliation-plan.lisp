;;;; What the reconciliation of deletions has to repair (WP38; ADR 0012, "Tombstone authority and
;;;; reconciliation", steps 1 and 2): pure. reconciliation.lisp reads the lists and does what is answered
;;;; here. RECEIPT-ACTIONS and MISSING-PURGES are two functions and not one, since the second is asked with
;;;; Koseki's lists as they are after the repairs of the first (the owner's answer 16A).
;;;;
;;;; The shapes, as the operations that read them answer:
;;;;   a RECEIPT    (SUBJECT . OPERATION), at most one for a subject in a participant's database;
;;;;   a TOMBSTONE  (SUBJECT . OPERATION), at most one for a subject;
;;;;   a PENDING    (SUBJECT OPERATION PARTICIPANT...), a deletion that is not completed and the participants
;;;;                whose acknowledgement it records, at most one for a subject.
;;;; A list can be long: each function walks each of its lists once and looks things up in a hash table.

(in-package #:konbini.app)

(defun %subjects-of (&rest lists)
  "A hash table that has the subject, the first member, of each entry of LISTS as a key."
  (let ((subjects (make-hash-table :test 'equal)))
    (dolist (list lists subjects)
      (dolist (entry list)
        (setf (gethash (first entry) subjects) t)))))

(defun %first-of-each-subject (pairs known)
  "The members of PAIRS, (SUBJECT . OPERATION), whose subject is not a key of KNOWN, the first alone of each
subject, in their order. It adds their subjects to KNOWN, a hash table that the caller made for this call."
  (remove-if (lambda (pair) (shiftf (gethash (car pair) known) t)) pairs))

(defun receipt-actions (receipts tombstones pending)
  "Step 1, \"Receipts Koseki does not know\": what Koseki is to be told, a list of (SUBJECT . OPERATION).
RECEIPTS is a list of (PARTICIPANT . RECEIPTs), TOMBSTONES and PENDING what Koseki holds.

There is one for each subject that has a receipt and neither a tombstone nor a pending deletion, whatever
the operation of the receipt is. Two participants' receipts of one subject give one, that of the participant
whose identifier comes first. The order is by participant, then by subject, so that the same databases are
always repaired in the same order. Whether Koseki then deletes an account again or writes a tombstone is
Koseki's to find: this function knows no account."
  ;; ADR 0012, step 1: "For every receipt, in every participant database, whose subject Koseki holds neither
  ;; as =deleted= nor as =deletion-pending= (Koseki was restored from an older backup)". Nothing but a receipt
  ;; gives an entry, and its operation is not compared: the state model, "A receipt whose subject is
  ;; =deletion-pending= or =deleted= in Koseki needs no action", and ADR 0012, "The stored receipt may name an
  ;; earlier deletion operation than the one that is asking"
  (%first-of-each-subject
   (alexandria:mappend (lambda (entry) (sort (copy-list (rest entry)) #'string< :key #'car))
                       (sort (copy-list receipts) #'string< :key #'first))
   (%subjects-of tombstones pending)))

(defun clashing-receipt (additions tombstones pending)
  "The first of ADDITIONS, those of RECEIPT-ACTIONS that are to become a tombstone, in that order, whose
operation is another subject's: that of an entry of TOMBSTONES or PENDING, or of an addition before it. NIL
when there is none. An operation deletes one subject (ADR 0012), so Koseki cannot write such a tombstone."
  (let ((owners (make-hash-table :test 'equal)))
    (dolist (tombstone tombstones)
      (setf (gethash (cdr tombstone) owners) (car tombstone)))
    (dolist (deletion pending)
      (setf (gethash (second deletion) owners) (first deletion)))
    (find-if (lambda (addition)
               (string/= (car addition) (alexandria:ensure-gethash (cdr addition) owners (car addition))))
             additions)))

(defun missing-purges (participant receipts tombstones pending)
  "Step 2, \"Purges a participant lacks\": what PARTICIPANT is to purge, a list of (SUBJECT . OPERATION),
ascending by subject. RECEIPTS are its own, TOMBSTONES and PENDING what Koseki holds after step 1.

- For each tombstone whose subject has no receipt: the tombstone's subject and operation.
- For each pending deletion that records the acknowledgement of PARTICIPANT, and whose subject has no
  receipt: the subject and the operation of that deletion. One that PARTICIPANT has not acknowledged needs
  nothing here: the deletion worker calls it.

A receipt whose operation is another than the tombstone's is a receipt: the purge has run."
  (let ((acknowledged (remove-if-not (lambda (deletion)
                                       (member participant (cddr deletion) :test #'string=))
                                     pending)))
    (sort (%first-of-each-subject
           (append
            ;; ADR 0012, step 2: "for every Koseki tombstone with no receipt there, run that participant's
            ;; purge with the tombstone's subject ID and deletion operation ID"
            tombstones
            ;; "for every deletion-pending operation that records an acknowledgement of this participant while
            ;; no receipt for the subject exists there, run the purge with that operation's ID"
            (mapcar (lambda (deletion) (cons (first deletion) (second deletion))) acknowledged))
           (%subjects-of receipts))
          #'string< :key #'car)))
