;;;; What a reconciliation has to repair (WP38; ADR 0012, "Tombstone authority and reconciliation"): the pure
;;;; decisions of src/reconciliation-plan.lisp.

(in-package #:konbini.app.tests)

(define-test two-receipts-of-one-subject-give-one-action
  ;; ADR 0012, step 1. WATCHED: one action for each receipt; the last participant's operation taken
  (is equal '(("s1" . "o1") ("s3" . "o3") ("s2" . "o2"))
      (konbini.app::receipt-actions
       '(("archives" ("s1" . "o1") ("s3" . "o3"))
         ("reader" ("s1" . "o9") ("s2" . "o2")))
       '() '())))

(define-test a-receipt-that-koseki-knows-the-deletion-of-gives-no-action
  ;; WATCHED: the pending deletions not looked at
  (is equal '(("s4" . "o4"))
      (konbini.app::receipt-actions
       '(("archives" ("s1" . "o1") ("s2" . "o2") ("s4" . "o4")) ("reader"))
       ;; whatever the operation of the tombstone is
       '(("s1" . "o7"))
       '(("s2" "o2" "archives"))))
  (is equal '() (konbini.app::receipt-actions '() '() '())))

(define-test a-participant-lacks-the-purges-it-has-no-receipt-for
  ;; ADR 0012, step 2. WATCHED: the acknowledgement of another participant counted
  (is equal '(("s1" . "o1") ("s3" . "o3"))
      (konbini.app::missing-purges
       "archives"
       ;; the receipt of s2 is of another operation than its tombstone
       '(("s2" . "o8"))
       '(("s1" . "o1") ("s2" . "o2"))
       '(("s3" "o3" "archives" "reader") ("s4" "o4" "reader") ("s5" "o5"))))
  (is equal '() (konbini.app::missing-purges "archives" '(("s1" . "o1")) '(("s1" . "o1"))
                                             '(("s1" "o1" "archives")))))

(define-test a-tombstone-with-the-operation-of-another-subject-is-found
  ;; WATCHED: the pending deletions not looked at; the additions not compared with each other
  (flet ((clash (additions &key tombstones pending)
           (konbini.app::clashing-receipt additions tombstones pending)))
    (is equal nil (clash '(("s1" . "o1") ("s2" . "o2")) :tombstones '(("s3" . "o3")) :pending '(("s4" "o4"))))
    (is equal nil (clash '()))
    (is equal '("s2" . "o1") (clash '(("s1" . "o1") ("s2" . "o1") ("s3" . "o1"))))
    (is equal '("s2" . "o3") (clash '(("s1" . "o1") ("s2" . "o3")) :tombstones '(("s3" . "o3"))))
    (is equal '("s1" . "o4") (clash '(("s1" . "o4")) :pending '(("s4" "o4" "archives"))))))

;;; The plan over generated worlds. The world is this file's own model of Koseki and of three participants, and
;;; applies a repair as the records say it (REC-01 to REC-04; KAC-11, KAC-12). The helpers are prefixed RP-.

(defun rp-gen-world ()
  "For each of five subjects: what Koseki has of it (absent, active, disabled, deletion-pending, deleted), the
receipt at each of the three participants (none, one of Koseki's operation, one of an operation of its own),
the mask of the acknowledgements and that of the participants that hold data. Then whether each participant
has a database, has no file, or is not in the build."
  (apply #'gen-tuple
         (append (mappend (lambda (subject)
                            (declare (ignore subject))
                            (list (gen-integer 0 4) (gen-integer 0 2) (gen-integer 0 2) (gen-integer 0 2)
                                  (gen-integer 0 7) (gen-integer 0 7)))
                          '(0 1 2 3 4))
                 (list (gen-integer 0 3) (gen-integer 0 3) (gen-integer 0 3)))))

(defun rp-world (draws)
  "(KOSEKI . PARTICIPANTS) of DRAWS. KOSEKI has (SUBJECT STATE OPERATION ACKNOWLEDGED...) for each subject
that it knows; PARTICIPANTS has (NAME PRESENCE RECEIPTS DATA) for each of the three, PRESENCE being :THERE,
:ABSENT or :NOT-IN-BUILD. The order of the subjects is not ascending."
  (let* ((subjects '("s4" "s1" "s5" "s2" "s3"))
         (rows (mapcar (lambda (subject index) (cons subject (subseq draws (* 6 index) (* 6 (1+ index)))))
                       subjects '(0 1 2 3 4)))
         (names '("weather" "archives" "reader")))
    (cons (mappend
           (lambda (row)
             (destructuring-bind (subject state first second third acknowledged data) row
               (declare (ignore first second third data))
               (let ((operation (concatenate 'string "o-" subject)))
                 (ecase state
                   (0 '())
                   (1 (list (list subject :active nil)))
                   (2 (list (list subject :disabled nil)))
                   (3 (list (list* subject :deletion-pending operation
                                   (mappend (lambda (name bit)
                                              (and (logbitp bit acknowledged) (list name)))
                                            names '(0 1 2)))))
                   (4 (list (list subject :deleted operation)))))))
           rows)
          (mapcar
           (lambda (name index)
             (list name
                   (nth (nth (+ 30 index) draws) '(:there :there :absent :not-in-build))
                   (mappend (lambda (row)
                              (ecase (nth (+ 2 index) row)
                                (0 '())
                                (1 (list (cons (first row) (concatenate 'string "o-" (first row)))))
                                (2 (list (cons (first row) (format nil "x-~A-~A" name (first row)))))))
                            rows)
                   (mappend (lambda (row) (and (logbitp index (nth 6 row)) (list (first row)))) rows)))
           names '(0 1 2)))))

(defun rp-state (world subject) (second (assoc subject (car world) :test #'string=)))

(defun rp-there (world)
  "The participants of WORLD that a pass reads."
  (remove :there (cdr world) :key #'second :test-not #'eq))

(defun rp-tombstones (world)
  (mappend (lambda (entry) (and (eq :deleted (second entry)) (list (cons (first entry) (third entry)))))
           (car world)))

(defun rp-pending (world)
  (mappend (lambda (entry) (and (eq :deletion-pending (second entry)) (list (cons (first entry) (cddr entry)))))
           (car world)))

(defun rp-actions (world)
  (konbini.app::receipt-actions
   (mapcar (lambda (participant) (cons (first participant) (third participant))) (rp-there world))
   (rp-tombstones world) (rp-pending world)))

(defun rp-purges (world)
  "(NAME . PURGES) for each participant of WORLD that is there."
  (mapcar (lambda (participant)
            (cons (first participant)
                  (konbini.app::missing-purges (first participant) (third participant)
                                               (rp-tombstones world) (rp-pending world))))
          (rp-there world)))

(defun rp-tell (world actions)
  "WORLD after Koseki was told ACTIONS: KAC-11 for an account, with a new operation that nobody has
acknowledged; KAC-12 where there is none."
  (let ((told (mapcar (lambda (action)
                        (if (rp-state world (car action))
                            (list (car action) :deletion-pending (concatenate 'string "n-" (car action)))
                            (list (car action) :deleted (cdr action))))
                      actions)))
    (cons (append told (remove-if (lambda (entry) (assoc (first entry) told :test #'string=)) (car world)))
          (cdr world))))

(defun rp-purge (world purges)
  "WORLD after each participant ran its PURGES: no data of the subject, and a receipt."
  (cons (car world)
        (mapcar (lambda (participant)
                  (destructuring-bind (name presence receipts data) participant
                    (let ((own (rest (assoc name purges :test #'string=))))
                      (list name presence (append own receipts)
                            (remove-if (lambda (subject) (assoc subject own :test #'string=)) data)))))
                (cdr world))))

(defun rp-pass (world)
  "WORLD after one pass."
  (let ((told (rp-tell world (rp-actions world))))
    (rp-purge told (rp-purges told))))

(defun rp-receipted? (world subject)
  (some (lambda (participant) (assoc subject (third participant) :test #'string=)) (rp-there world)))

(define-test one-pass-over-any-world-leaves-nothing-to-repair
  ;; ADR 0012: "a second pass changes nothing". One pass is enough in every case, since step 2 is planned from
  ;; Koseki's lists as step 1 left them.
  ;; WATCHED: the pending deletions left out of RECEIPT-ACTIONS
  (true (check-property "one pass is a fixed point" (rp-gen-world)
                        (lambda (draws)
                          (let ((after (rp-pass (rp-world draws))))
                            (and (null (rp-actions after))
                                 (every (lambda (entry) (null (rest entry))) (rp-purges after)))))
                        :cases 1000)))

(define-test after-a-pass-the-receipts-and-koseki-agree
  ;; the verification plan, "Reconciliation": "after a successful pass every tombstone has a receipt in every
  ;; participant database that exists; no subject of a receipt is active or disabled in Koseki;
  ;; reconciliation writes a tombstone only for a subject that has a receipt". The last clause here is REC-04.
  ;; WATCHED: PENDING left out of MISSING-PURGES; the tombstones left out of it
  (true (check-property
         "the receipts and Koseki agree" (rp-gen-world)
         (lambda (draws)
           (let* ((before (rp-world draws))
                  (after (rp-pass before)))
             (flet ((receipt? (participant subject) (assoc subject (third participant) :test #'string=)))
               (and (every (lambda (tombstone)
                             (every (lambda (participant) (receipt? participant (car tombstone)))
                                    (rp-there after)))
                           (rp-tombstones after))
                    (every (lambda (participant)
                             (notany (lambda (receipt)
                                       (member (rp-state after (car receipt)) '(nil :active :disabled)))
                                     (third participant)))
                           (rp-there after))
                    (every (lambda (tombstone)
                             (or (eq :deleted (rp-state before (car tombstone)))
                                 (rp-receipted? before (car tombstone))))
                           (rp-tombstones after))
                    (every (lambda (deletion)
                             (every (lambda (participant)
                                      (or (not (member (first participant) (cddr deletion) :test #'string=))
                                          (receipt? participant (first deletion))))
                                    (rp-there after)))
                           (rp-pending after))))))
         :cases 1000)))

(define-test no-repair-names-a-person-whom-nothing-says-was-deleted
  ;; The dangerous direction. Every subject of a repair has a receipt at a participant that is read, a
  ;; tombstone or a pending deletion; so an account that is active or disabled and has no such receipt keeps
  ;; its state and its data, and data that Koseki never knew stays (ADR 0012: "a missing account alone does not
  ;; prove a deletion"). A participant that is absent or not in the build is as it was.
  ;; WATCHED: a purge for each pending deletion
  (true (check-property
         "nobody else is touched" (rp-gen-world)
         (lambda (draws)
           (let* ((before (rp-world draws))
                  (told (rp-tell before (rp-actions before)))
                  (after (rp-pass before)))
             (and (every (lambda (action) (and (rp-receipted? before (car action))
                                               (member (rp-state before (car action))
                                                       '(nil :active :disabled))))
                         (rp-actions before))
                  (every (lambda (subject)
                           (or (rp-receipted? before subject)
                               (member (rp-state before subject) '(:deletion-pending :deleted))
                               (and (eq (rp-state before subject) (rp-state after subject))
                                    (every (lambda (old new)
                                             (eq (and (member subject (fourth old) :test #'string=) t)
                                                 (and (member subject (fourth new) :test #'string=) t)))
                                           (cdr before) (cdr after)))))
                         '("s1" "s2" "s3" "s4" "s5"))
                  ;; a deletion that the participant has not confirmed is the worker's
                  (every (lambda (entry)
                           (every (lambda (purge)
                                    (or (eq :deleted (rp-state told (car purge)))
                                        (member (first entry) (cdr (assoc (car purge) (rp-pending told)
                                                                          :test #'string=))
                                                :test #'string=)))
                                  (rest entry)))
                         (rp-purges told))
                  (every (lambda (old new) (or (eq :there (second old)) (equal old new)))
                         (cdr before) (cdr after)))))
         :cases 1000)))

(define-test a-repair-is-two-identifiers-in-one-order-and-once-for-a-subject
  ;; WATCHED: the participants taken in the order of the profile; the purges not sorted
  (true (check-property
         "the shape and the order of a plan" (rp-gen-world)
         (lambda (draws)
           (let* ((world (rp-world draws))
                  (actions (rp-actions world))
                  (reversed (cons (reverse (car world)) (reverse (cdr world))))
                  (purges (rp-purges (rp-tell world actions))))
             (flet ((pairs? (pairs)
                      (every (lambda (pair) (and (stringp (car pair)) (stringp (cdr pair))
                                                 (char= #\s (char (car pair) 0))
                                                 (find (char (cdr pair) 0) "oxn")))
                             pairs))
                    (once? (pairs) (= (length pairs)
                                      (length (remove-duplicates pairs :key #'car :test #'string=)))))
               (and (pairs? actions) (once? actions)
                    (equal actions (rp-actions reversed))
                    (every (lambda (entry)
                             (and (pairs? (rest entry)) (once? (rest entry))
                                  (equal (rest entry) (sort (copy-list (rest entry)) #'string< :key #'car))))
                           purges)))))
         :cases 1000)))

(define-test the-lists-of-a-plan-are-left-as-they-were
  ;; what a participant and Koseki answered is not this function's to change. WATCHED: SORT without the copy
  (let* ((receipts (list (list "reader" (cons "s3" "o3") (cons "s1" "o1")) (list "archives" (cons "s2" "o2"))))
         (tombstones (list (cons "s9" "o9") (cons "s8" "o8")))
         (pending (list (list "s7" "o7" "archives")))
         (before (prin1-to-string (list receipts tombstones pending))))
    (is equal '(("s2" . "o2") ("s1" . "o1") ("s3" . "o3"))
        (konbini.app::receipt-actions receipts tombstones pending))
    (is equal '(("s7" . "o7") ("s8" . "o8") ("s9" . "o9"))
        (konbini.app::missing-purges "archives" '() tombstones pending))
    (is equal before (prin1-to-string (list receipts tombstones pending)))))
