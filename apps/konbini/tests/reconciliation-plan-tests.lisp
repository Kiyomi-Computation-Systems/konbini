;;;; What a reconciliation has to repair (WP38; ADR 0012, "Tombstone authority and reconciliation"): the pure
;;;; decisions of src/reconciliation-plan.lisp.

(in-package #:konbini.app.tests)

(define-test two-receipts-of-one-subject-give-one-action
  ;; ADR 0012, step 1. TO WATCH: one action for each receipt; the last participant's operation taken
  (is equal '(("s1" . "o1") ("s3" . "o3") ("s2" . "o2"))
      (konbini.app::receipt-actions
       '(("archives" ("s1" . "o1") ("s3" . "o3"))
         ("reader" ("s1" . "o9") ("s2" . "o2")))
       '() '())))

(define-test a-receipt-that-koseki-knows-the-deletion-of-gives-no-action
  ;; TO WATCH: the pending deletions not looked at
  (is equal '(("s4" . "o4"))
      (konbini.app::receipt-actions
       '(("archives" ("s1" . "o1") ("s2" . "o2") ("s4" . "o4")) ("reader"))
       ;; whatever the operation of the tombstone is
       '(("s1" . "o7"))
       '(("s2" "o2" "archives"))))
  (is equal '() (konbini.app::receipt-actions '() '() '())))

(define-test a-participant-lacks-the-purges-it-has-no-receipt-for
  ;; ADR 0012, step 2. TO WATCH: the acknowledgement of another participant counted
  (is equal '(("s1" . "o1") ("s3" . "o3"))
      (konbini.app::missing-purges
       "archives"
       ;; the receipt of s2 is of another operation than its tombstone
       '(("s2" . "o8"))
       '(("s1" . "o1") ("s2" . "o2"))
       '(("s3" "o3" "archives" "reader") ("s4" "o4" "reader") ("s5" "o5"))))
  (is equal '() (konbini.app::missing-purges "archives" '(("s1" . "o1")) '(("s1" . "o1"))
                                             '(("s1" "o1" "archives")))))
