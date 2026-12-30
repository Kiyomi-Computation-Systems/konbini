(in-package #:konbini.lib.deletion.tests)

;;;; The two listings (ADR 0002, "Runtime registration"; ADR 0012).

(define-test every-receipt-is-listed-as-a-pair-in-order
  (with-connections (connection)
    (is equal '() (deletion-receipts connection))
    (dolist (row '(("s-2" "op-1") ("s-10" "op-3") ("S-3" "op-2") ("é" "op-4")))
      (purge! connection (first row) (second row)))
    (let ((all '(("S-3" . "op-2") ("s-10" . "op-3") ("s-2" . "op-1") ("é" . "op-4"))))
      (is equal all (deletion-receipts connection))
      (is equal all (with-read-transaction (connection) (deletion-receipts connection)))
      (is equal all (with-write-transaction (connection) (deletion-receipts connection))))))

(define-test a-long-list-of-receipts-is-whole
  (with-connections (connection)
    (execute! connection "WITH RECURSIVE n (i) AS (SELECT 1500 UNION ALL SELECT i - 1 FROM n WHERE i > 1) INSERT INTO deletion_receipts SELECT printf('s-%04d', i), printf('op-%d', i) FROM n")
    (is equal (mapcar (lambda (i) (cons (format nil "s-~4,'0D" i) (format nil "op-~D" i)))
                      (alexandria:iota 1500 :start 1))
        (deletion-receipts connection))))

(define-test every-subject-that-holds-a-row-is-listed-once-in-order
  (with-connections (connection)
    (flet ((listed () (data-subjects connection #'list-subjects)))
      (is equal '() (listed))
      (write-note! connection "s-2" "a")
      (write-note! connection "s-1" "a")
      ;; a row in the service's table alone, twice
      (execute! connection "INSERT INTO notes (subject, label) VALUES ('s-10', 'a')")
      (execute! connection "INSERT INTO notes (subject, label) VALUES ('s-10', 'b')")
      ;; an idempotency record alone (ADR 0012: any row other than a receipt)
      (with-write-transaction (connection)
        (store-response! connection (keyed-of "s-0") 0 (make-stored-response 204 '())))
      (is equal '("s-0" "s-1" "s-10" "s-2") (listed))
      (is equal '("s-0" "s-1" "s-10" "s-2") (with-read-transaction (connection) (listed)))
      ;; a purged subject holds a receipt and no row
      (purge! connection "s-1" "op-1")
      (purge! connection "s-9" "op-1")
      (is equal '("s-0" "s-10" "s-2") (listed))
      ;; a row beside a receipt is a defect, and it shows
      (execute! connection "INSERT INTO notes (subject, label) VALUES ('s-9', 'orphan')")
      (is equal '("s-0" "s-10" "s-2" "s-9") (listed)))))

(define-test the-list-of-the-service-is-checked-and-left-as-it-was
  (with-connections (connection)
    (flet ((listed (answer) (data-subjects connection (constantly answer))))
      (let ((answer (list "b" "a" "b" "é" "Z")))
        (is equal '("Z" "a" "b" "é") (listed answer))
        (is equal '("b" "a" "b" "é" "Z") answer))
      ;; two texts that differ in letter case are two subjects
      (is equal '("A" "a") (listed '("a" "A" "a")))
      (dolist (bad (list "SECRET" :secret '("a" nil) '("a" ("SECRET")) '("a" "") '("a" . "SECRET")))
        (is eq :data-subjects (invalid-member (lambda () (listed bad))))))))

(define-test a-failure-of-a-listing-reaches-the-caller
  ;; ADR 0012: each read can fail with a retryable failure
  (with-connections (connection)
    (is eq 'fixture-failure
        (signalled (lambda () (data-subjects connection (lambda (connection)
                                                          (declare (ignore connection))
                                                          (error 'fixture-failure))))))
    (execute! connection "DROP TABLE deletion_receipts")
    (fail (deletion-receipts connection) database-error)
    ;; a fence that cannot be read is not an open one
    (fail (subject-fenced? connection "s-1") database-error)))
