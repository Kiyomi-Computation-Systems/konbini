(in-package #:konbini.service.koseki.tests)

;;;; The fakes keep the contracts of what they stand for.

(define-test a-fake-clock-moves-only-when-told
  (let* ((clock (make-fake-clock 1790000000000))
         (now (clock-function clock)))
    (is = 1790000000000 (funcall now))
    (is = 1790000000000 (funcall now))
    (advance-clock! clock 1)
    (is = 1790000000001 (funcall now))
    (fail (advance-clock! clock -1) 'type-error)
    ;; two clocks share nothing
    (is = 5 (funcall (clock-function (make-fake-clock 5))))
    (is = 1790000000001 (funcall now))))

(define-test a-fake-entropy-repeats-for-a-seed-and-keeps-the-contract
  (flet ((draws (seed) (mapcar (make-fake-entropy seed) '(16 32 32 1))))
    (is equalp (draws 1) (draws 1))
    (false (equalp (draws 1) (draws 2)))
    (is equal '(16 32 32 1) (mapcar #'length (draws 1)))
    (false (equalp (second (draws 1)) (third (draws 1))))
    (dolist (octets (draws 1))
      (true (typep octets '(simple-array (unsigned-byte 8) (*)))))
    ;; konbini.lib.random refuses these counts
    (fail (draws-of-count 0) 'type-error)
    (fail (draws-of-count 4097) 'type-error)
    (is = 4096 (length (draws-of-count 4096)))))

(defun draws-of-count (count) (funcall (make-fake-entropy 1) count))

(define-test an-identifier-comes-from-the-clock-and-the-entropy
  (flet ((identifiers ()
           (let ((now (clock-function (make-fake-clock 1790000000000)))
                 (entropy (make-fake-entropy 7)))
             (list (make-uuidv7 (funcall now) (funcall entropy 10))
                   (make-uuidv7 (funcall now) (funcall entropy 10))))))
    (is equal (identifiers) (identifiers))
    (true (every #'uuidv7? (identifiers)))
    (false (string= (first (identifiers)) (second (identifiers))))))

(define-test a-log-recorder-keeps-each-event-in-order
  (let* ((recorder (make-log-recorder))
         (log-event (recorder-function recorder)))
    (is equal '() (recorded-events recorder))
    (is equal '() (multiple-value-list (funcall log-event (make-event 1 :info "first"))))
    (funcall log-event (make-event 2 :warn "second"))
    (is equal '("first" "second") (mapcar #'event-code (recorded-events recorder)))
    (fail (funcall log-event "a line") 'content-unsearchable)))

(define-test a-fake-library-remembers-a-password-that-is-wiped-afterwards
  ;; the octets of a PASSWORD are zeros once its sign-in has ended. WATCHED: the octets kept uncopied
  (let ((fake (make-fake-argon2))
        (password (make-password "canary-canary-canary")))
    (with-hash-slot (slot (hashing-hasher fake))
      (let ((phc (hash-password slot password)))
        (wipe-password! password)
        (true (verify-password slot phc (make-password "canary-canary-canary")))
        (false (verify-password slot phc (make-password "canary-canary-canarz")))))))

(define-test the-harness-leaves-no-descriptor-open
  (flet ((run! ()
           (with-database (path)
             (verify-invariants path)
             (search-database (make-canary-search (koseki-canaries)) path))))
    (run!)
    (let ((before (open-descriptors)))
      (true (plusp before))
      (dotimes (count 5) (run!))
      (is = before (open-descriptors)))))
