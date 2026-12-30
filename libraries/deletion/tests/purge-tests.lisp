(in-package #:konbini.lib.deletion.tests)

;;;; The purge and the fence on a real database file (ADR 0012, "Participant purge,
;;;; receipt, and fence").

(defun purge-fill! (connection)
  "Two subjects with a note and a record each; s-1 has a second note."
  (is eq :created (write-note! connection "s-1" "one"))
  (is eq :created (write-note! connection "s-2" "two"))
  (execute! connection "INSERT INTO notes (subject, label) VALUES ('s-1', 'more')"))

(define-test a-second-purge-under-another-operation-leaves-the-first-receipt
  (with-connections (connection)
    (purge-fill! connection)
    (is equal '(:purged ("s-1" . "op-1")) (purge! connection "s-1" "op-1"))
    (is equal '(:already-purged ("s-1" . "op-1")) (purge! connection "s-1" "op-2"))
    (is equal '(("s-1" "op-1")) (receipt-rows connection))
    ;; a replay of the first is the same answer
    (is equal '(:already-purged ("s-1" . "op-1")) (purge! connection "s-1" "op-1"))
    (is equal '(("s-1" "op-1")) (receipt-rows connection))))

(define-test a-purge-removes-every-row-of-the-subject-and-no-other
  (with-connections (connection)
    (purge-fill! connection)
    (is equal '("s-1" "s-2") (record-subjects connection))
    (purge! connection "s-1" "op-1")
    (is equal '((("s-2" "two")) ("s-2") (("s-1" "op-1"))) (contents connection))))

(define-test a-subject-without-a-row-is-purged-and-gets-a-receipt
  ;; reconciliation purges a tombstoned subject wherever it finds no receipt
  (with-connections (connection)
    (is equal '(:purged ("s-9" . "op-9")) (purge! connection "s-9" "op-9"))
    (is equal '(("s-9" "op-9")) (receipt-rows connection))
    ;; one operation may purge any number of subjects as far as this table knows
    (is equal '(:purged ("s-8" . "op-9")) (purge! connection "s-8" "op-9"))))

(define-test the-delete-function-gets-the-subject-and-is-not-called-when-a-receipt-exists
  (with-connections (connection)
    (let ((calls '()))
      (flet ((delete! (given subject)
               (push (list (eq given connection) subject) calls)
               ;; its answer is not the purge's
               :ignored))
        (purge! connection "s-1" "op-1" #'delete!)
        (is equal '((t "s-1")) calls)
        ;; nothing is deleted again, not even a row that should not be there
        (execute! connection "INSERT INTO notes (subject, label) VALUES ('s-1', 'late')")
        (is equal '(:already-purged ("s-1" . "op-1")) (purge! connection "s-1" "op-2" #'delete!))
        (is = 1 (length calls))
        (is equal '(("s-1" "late")) (note-rows connection))))))

(define-test an-identifier-is-compared-exactly
  (with-connections (connection)
    (let ((others '("S-1" "s-10" "s" "s-_" "s-%" "s-*" " s-1")))
      (purge! connection "s-1" "op-1")
      (is eq t (subject-fenced? connection "s-1"))
      (dolist (other others)
        (is eq nil (subject-fenced? connection other) "~S" other)
        (is equal (list :purged (cons other "op-2")) (purge! connection other "op-2"))
        (is eq t (subject-fenced? connection other) "~S" other))
      (is equal '(:already-purged ("s-1" . "op-1")) (purge! connection "s-1" "op-2")))))

(define-test a-stored-identifier-is-no-pattern
  (with-connections (connection)
    (let ((patterns '("s-*" "s-%" "s-_" "s-?" "[s]-1")))
      (dolist (pattern patterns)
        (is eq :purged (first (purge! connection pattern "op-1"))))
      (is eq nil (subject-fenced? connection "s-1"))
      (is equal '(:purged ("s-1" . "op-2")) (purge! connection "s-1" "op-2")))))

;;; One transaction

(define-test another-connection-sees-the-delete-and-the-receipt-together
  (with-connections (one two)
    (purge-fill! one)
    (let ((before (contents one)) (seen nil))
      (with-write-transaction (one)
        (purge-subject! one (lambda (connection subject)
                              (delete-rows! connection subject)
                              (setf seen (contents two)))
                        :subject "s-1" :operation "op-1")
        ;; between the delete and the receipt, and after both, nothing is committed
        (is equal before seen)
        (is equal before (contents two)))
      (is equal '((("s-2" "two")) ("s-2") (("s-1" "op-1"))) (contents two)))))

(defun purge-failure-check (connection failure purge)
  "PURGE, a function that purges s-1 inside a transaction, signals FAILURE and leaves
nothing: not when the failure ends the transaction, and not when the caller handles it
inside its transaction, writes something else and commits."
  (let ((before (contents connection)))
    (is eq failure (signalled (lambda () (with-write-transaction (connection) (funcall purge)))))
    (is equal before (contents connection))
    (with-write-transaction (connection)
      (is eq failure (signalled purge))
      (execute! connection "INSERT INTO notes (subject, label) VALUES ('s-3', 'after')"))
    (is equal (append (first before) '(("s-3" "after"))) (note-rows connection))
    (is equal (rest before) (rest (contents connection)))
    (is eq nil (subject-fenced? connection "s-1"))))

(define-test a-failure-between-the-delete-and-the-receipt-leaves-neither
  (with-connections (connection)
    (purge-fill! connection)
    (purge-failure-check connection 'fixture-failure
                         (lambda ()
                           (purge-subject! connection
                                           (lambda (connection subject)
                                             (delete-rows! connection subject)
                                             (error 'fixture-failure))
                                           :subject "s-1" :operation "op-1")))))

(define-test a-failure-in-the-write-of-the-receipt-leaves-neither
  (with-connections (connection)
    (purge-fill! connection)
    (execute! connection "CREATE TRIGGER refuse BEFORE INSERT ON deletion_receipts BEGIN SELECT RAISE(ABORT, 'refused'); END")
    (purge-failure-check connection 'database-constraint-violation
                         (lambda ()
                           (purge-subject! connection #'delete-rows!
                                           :subject "s-1" :operation "op-1")))))

(define-test a-receipt-written-inside-the-delete-is-not-overwritten
  ;; the write of the receipt refuses a second one, whoever wrote the first
  (dolist (inside (list (lambda (connection subject)
                          (delete-rows! connection subject)
                          (execute! connection "INSERT INTO deletion_receipts VALUES (?, 'op-0')"
                                    subject))
                        (lambda (connection subject)
                          (is equal '(:purged ("s-1" . "op-0"))
                              (purge! connection subject "op-0")))))
    (with-connections (connection)
      (purge-fill! connection)
      (purge! connection "s-2" "op-2")
      (purge-failure-check connection 'database-constraint-violation
                           (lambda ()
                             (purge-subject! connection inside
                                             :subject "s-1" :operation "op-1")))
      (is equal '(("s-2" "op-2")) (receipt-rows connection)))))

(define-test a-failure-after-the-receipt-leaves-neither
  (with-connections (connection)
    (purge-fill! connection)
    (let ((before (contents connection)))
      (is eq 'fixture-failure
          (signalled (lambda ()
                       (with-write-transaction (connection)
                         (is eq :purged
                             (values (purge-subject! connection #'delete-rows!
                                                     :subject "s-1" :operation "op-1")))
                         (is equal '(("s-1" "op-1")) (receipt-rows connection))
                         (error 'fixture-failure)))))
      (is equal before (contents connection)))
    ;; and the next purge is a first one
    (is equal '(:purged ("s-1" . "op-2")) (purge! connection "s-1" "op-2"))))

(define-test a-delete-function-that-leaves-by-a-throw-leaves-neither
  (with-connections (connection)
    (purge-fill! connection)
    (let ((before (contents connection)))
      (with-write-transaction (connection)
        (catch 'out
          (purge-subject! connection
                          (lambda (connection subject)
                            (delete-rows! connection subject)
                            (throw 'out nil))
                          :subject "s-1" :operation "op-1")))
      (is equal before (contents connection)))))

(define-test a-purge-needs-a-write-transaction
  (with-connections (connection)
    (purge-fill! connection)
    (flet ((purge (subject)
             (lambda ()
               (purge-subject! connection #'delete-rows! :subject subject :operation "op-1"))))
      (purge! connection "s-2" "op-2")
      (let ((before (contents connection)))
        ;; a subject with a receipt too: the refusal does not depend on what is stored
        (dolist (subject '("s-1" "s-2"))
          (is eq 'purge-transaction-required (signalled (purge subject)))
          (is eq 'purge-transaction-required
              (signalled (lambda () (with-read-transaction (connection)
                                      (funcall (purge subject)))))))
        (is equal before (contents connection)))
      (is eq nil (signalled (lambda () (with-write-transaction (connection)
                                         (funcall (purge "s-1")))))))))

;;; The fence

(define-test after-the-receipt-no-write-of-the-subject-writes
  (with-connections (connection)
    (is eq nil (subject-fenced? connection "s-1"))
    (purge-fill! connection)
    (is eq nil (subject-fenced? connection "s-1"))
    (purge! connection "s-1" "op-1")
    (is eq :subject-deleted (write-note! connection "s-1" "late"))
    (is eq :replayed (write-note! connection "s-2" "again"))
    (is eq :created (write-note! connection "s-3" "three"))
    (is equal '(("s-2" "two") ("s-3" "three")) (note-rows connection))))

(define-test the-fence-is-asked-in-a-transaction-of-either-kind-and-in-none
  (with-connections (connection)
    (purge! connection "s-1" "op-1")
    (flet ((asked () (list (subject-fenced? connection "s-1") (subject-fenced? connection "s-2"))))
      (is equal '(t nil) (asked))
      (is equal '(t nil) (with-read-transaction (connection) (asked)))
      (is equal '(t nil) (with-write-transaction (connection) (asked))))))

(define-test a-purge-after-the-entry-check-stops-the-write
  ;; ADR 0012: "a purge that commits after the first check still stops the write"
  (with-connections (one two)
    (purge-fill! one)
    (is eq nil (subject-fenced? one "s-1"))
    (is eq :purged (first (purge! two "s-1" "op-1")))
    (is eq :subject-deleted (write-note! one "s-1" "late"))
    (is equal '(("s-2" "two")) (note-rows one))))

(define-test a-purge-waits-for-an-open-write-and-removes-what-it-wrote
  ;; one thread and no clock: the refusal itself shows that the purge tried
  (with-connections (one (two :probe))
    (set-connection-busy-timeout! two 1)
    (with-write-transaction (one)
      (is eq nil (subject-fenced? one "s-1"))
      (execute! one "INSERT INTO notes (subject, label) VALUES ('s-1', 'open')")
      (is eq 'database-busy (signalled (lambda () (purge! two "s-1" "op-1")))))
    (is equal '(("s-1" "open")) (note-rows two))
    (is eq :purged (first (purge! two "s-1" "op-1")))
    (is equal '() (note-rows one))))

(define-test of-two-purges-at-once-one-writes-the-receipt-and-the-other-finds-it
  (with-connections (one (two :probe))
    (set-connection-busy-timeout! two 1)
    (purge-fill! one)
    (with-write-transaction (one)
      (is eq :purged (values (purge-subject! one #'delete-rows! :subject "s-1" :operation "op-1")))
      (is eq 'database-busy (signalled (lambda () (purge! two "s-1" "op-2")))))
    (is equal '(:already-purged ("s-1" . "op-1")) (purge! two "s-1" "op-2"))
    (is equal '(("s-1" "op-1")) (receipt-rows two))))

;;; The arguments

(define-test a-wrong-argument-is-named-and-never-printed
  (with-connections (connection)
    (with-write-transaction (connection)
      (flet ((purge (&rest arguments)
               (lambda () (apply #'purge-subject! connection arguments))))
        (dolist (bad (list nil "" '("SECRET") :secret (format nil "SECRET~C" (code-char 0))
                           (format nil "SECRET~C" (code-char #xD800))))
          (is eq :subject (invalid-member (purge #'delete-rows! :subject bad :operation "op-1")))
          (is eq :operation (invalid-member (purge #'delete-rows! :subject "s-1" :operation bad)))
          (is eq :subject (invalid-member (lambda () (subject-fenced? connection bad)))))
        (is eq :subject (invalid-member (purge #'delete-rows! :operation "op-1")))
        (is eq :operation (invalid-member (purge #'delete-rows! :subject "s-1")))
        (is eq :delete-function
            (invalid-member (purge "SECRET" :subject "s-1" :operation "op-1")))
        (is eq :list-function (invalid-member (lambda () (data-subjects connection "SECRET"))))))
    (is equal '(() () ()) (contents connection))
    ;; an identifier in the place of the connection, as exchanged arguments put it
    (dolist (call (list (lambda () (subject-fenced? "SECRET" connection))
                        (lambda () (purge-subject! "SECRET" connection :subject #'delete-rows!
                                                                       :operation "op-1"))
                        (lambda () (deletion-receipts "SECRET"))
                        (lambda () (data-subjects "SECRET" connection))))
      (is eq :connection (invalid-member call)))
    (is eq :connection (invalid-member (lambda () (deletion-receipts nil))))))
