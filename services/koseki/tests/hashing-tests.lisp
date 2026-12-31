(in-package #:konbini.service.koseki.tests)

;;;; The hash slots, on the fake library.

(defun hashing-hasher (fake &key (slots 1) (wait-ms 100) (random-octets (make-fake-entropy 1)))
  (make-password-hasher (fake-argon2-value fake) :random-octets random-octets
                                                 :slots slots :wait-ms wait-ms))

;;; The slots

(defun hashing-slot-free? (hasher)
  "True when a slot of HASHER is free."
  (handler-case (with-hash-slot (slot hasher) (and slot t))
    (hash-capacity-unavailable () nil)))

(defun hashing-one-slot-left? (hasher)
  "True when HASHER has one free slot and no second: nothing was lost and nothing returned twice."
  (handler-case (with-hash-slot (slot hasher)
                  (and slot (not (hashing-slot-free? hasher))))
    (hash-capacity-unavailable () nil)))

(define-test a-caller-that-finds-no-free-slot-is-told-so-and-hashes-nothing
  (let* ((fake (make-fake-argon2))
         (hasher (hashing-hasher fake)))
    (with-hash-slot (slot hasher)
      (true slot)
      (fail (with-hash-slot (second hasher) (hash-password second (make-password "x")))
            'hash-capacity-unavailable))
    (is equal '() (fake-argon2-calls fake))
    ;; and the slot is free again
    (is eq :had (with-hash-slot (slot hasher) (progn slot :had)))
    ;; the refused caller returned no slot it never had
    (true (hashing-one-slot-left? hasher))))

(define-test hashing-the-values-of-the-body-come-back
  (is equal '(1 nil 3)
      (multiple-value-list (with-hash-slot (slot (hashing-hasher (make-fake-argon2)))
                             (values (if slot 1 0) nil 3)))))

(define-test hashing-as-many-callers-as-slots-are-in-and-the-next-is-refused
  (let* ((hasher (hashing-hasher (make-fake-argon2) :slots 3))
         (entered (sb-thread:make-semaphore))
         (release (sb-thread:make-semaphore))
         (threads (mapcar (lambda (number)
                            (fake-argon2-spawn
                             (lambda ()
                               (with-hash-slot (slot hasher)
                                 (sb-thread:signal-semaphore entered)
                                 (fake-argon2-reached? release)
                                 (and slot number)))))
                          '(1 2 3))))
    (dolist (thread threads)
      (true (fake-argon2-reached? entered) "~A is in" thread))
    ;; all three are held now, whatever the machine's speed
    (fail (with-hash-slot (slot hasher) slot) 'hash-capacity-unavailable)
    (sb-thread:signal-semaphore release 3)
    (is equal '((1) (2) (3)) (mapcar #'fake-argon2-finish threads))
    (true (hashing-slot-free? hasher))))

(define-test hashing-many-callers-never-hash-more-at-once-than-there-are-slots
  (let* ((inside (list 0))
         (most (list 0))
         (fake (make-fake-argon2
                :before (lambda (kind)
                          (declare (ignore kind))
                          (let ((now (1+ (sb-ext:atomic-incf (car inside)))))
                            (sb-ext:atomic-update (car most) #'max now))
                          (sb-thread:thread-yield)
                          (sb-ext:atomic-decf (car inside)))))
         (hasher (hashing-hasher fake :slots 2 :wait-ms 10000
                                      :random-octets (lambda (count)
                                                       (make-array count
                                                                   :element-type '(unsigned-byte 8)
                                                                   :initial-element 7))))
         (threads (mapcar (lambda (number)
                            (fake-argon2-spawn
                             (lambda ()
                               (dotimes (turn 50 number)
                                 (with-hash-slot (slot hasher)
                                   (hash-password slot (make-password "a password")))))))
                          '(1 2 3 4 5 6 7 8))))
    (is equal '((1) (2) (3) (4) (5) (6) (7) (8)) (mapcar #'fake-argon2-finish threads))
    (is = 400 (length (fake-argon2-calls fake)))
    (true (<= 1 (car most) 2))))

(define-test hashing-a-caller-that-waits-gets-the-slot-when-it-is-given-back
  (let* ((hasher (hashing-hasher (make-fake-argon2) :wait-ms 10000))
         (started (sb-thread:make-semaphore))
         (thread (with-hash-slot (slot hasher)
                   (true slot)
                   (prog1 (fake-argon2-spawn (lambda ()
                                               (sb-thread:signal-semaphore started)
                                               (with-hash-slot (second hasher)
                                                 (and second :had))))
                     (true (fake-argon2-reached? started))))))
    (is equal '(:had) (fake-argon2-finish thread))))

(define-test hashing-a-refused-caller-has-waited-its-milliseconds-and-no-seconds
  (let* ((hasher (hashing-hasher (make-fake-argon2) :wait-ms 150))
         (start (get-internal-real-time))
         (outcome (with-hash-slot (slot hasher)
                    (true slot)
                    ;; in a thread, since a wait of 150 s must fail this test and not hang it
                    (fake-argon2-finish
                     (fake-argon2-spawn (lambda () (with-hash-slot (second hasher) second))))))
         (waited-ms (/ (* 1000 (- (get-internal-real-time) start))
                       internal-time-units-per-second)))
    (is equal '(:signalled hash-capacity-unavailable) outcome)
    (true (<= 150 waited-ms) "waited ~A ms" waited-ms)))

(define-test hashing-a-body-that-leaves-early-gives-its-slot-back-once
  (let ((hasher (hashing-hasher (make-fake-argon2 :code -22))))
    (fail (with-hash-slot (slot hasher) (hash-password slot (make-password "a password")))
          'argon2-failed)
    (true (hashing-one-slot-left? hasher))
    (is eq :left (catch 'hashing-left
                   (with-hash-slot (slot hasher) (throw 'hashing-left (and slot :left)))))
    (true (hashing-one-slot-left? hasher))))

(define-test hashing-a-terminated-thread-gives-its-slot-back
  (let* ((hasher (hashing-hasher (make-fake-argon2)))
         (entered (sb-thread:make-semaphore))
         (never (sb-thread:make-semaphore))
         (thread (fake-argon2-spawn (lambda ()
                                      (with-hash-slot (slot hasher)
                                        (sb-thread:signal-semaphore entered)
                                        (sb-thread:wait-on-semaphore never)
                                        slot)))))
    (true (fake-argon2-reached? entered))
    (sb-thread:terminate-thread thread)
    (is equal '(:terminated) (fake-argon2-finish thread))
    (true (hashing-one-slot-left? hasher))))

(define-test hashing-a-thread-terminated-inside-a-hash-ends-after-it-and-gives-its-slot-back
  (let* ((entered (sb-thread:make-semaphore))
         (release (sb-thread:make-semaphore))
         (ended (list '()))
         (hasher (hashing-hasher
                  (make-fake-argon2 :before (lambda (kind)
                                              (sb-thread:signal-semaphore entered)
                                              (fake-argon2-reached? release)
                                              (sb-ext:atomic-push kind (car ended))))))
         (thread (fake-argon2-spawn (lambda ()
                                      (with-hash-slot (slot hasher)
                                        (hash-password slot (make-password "a password")))))))
    (true (fake-argon2-reached? entered))
    (sb-thread:terminate-thread thread)
    (sb-thread:signal-semaphore release)
    (is equal '(:terminated) (fake-argon2-finish thread))
    (is equal '(:hash) (car ended))
    (true (hashing-one-slot-left? hasher))))

(defun hashing-interrupt-at (name when hasher)
  "Take a slot of HASHER while this thread is made to leave, by an interrupt, at its first call of
NAME: :AFTER the call, or just :BEFORE it. Returns :INTERRUPTED when it did."
  (let ((this-thread sb-thread:*current-thread*)
        (armed? t))
    (flet ((leave! ()
             (sb-thread:interrupt-thread this-thread
                                         (lambda () (throw 'hashing-left :interrupted)))))
      (sb-int:encapsulate name 'hashing-interrupt
                          (lambda (function &rest arguments)
                            (cond ((not (and armed? (eq this-thread sb-thread:*current-thread*)))
                                   (apply function arguments))
                                  ((eq when :before)
                                   (setf armed? nil)
                                   (leave!)
                                   (apply function arguments))
                                  (t
                                   (setf armed? nil)
                                   (multiple-value-prog1 (apply function arguments)
                                     (leave!))))))
      (unwind-protect (catch 'hashing-left (with-hash-slot (slot hasher) (and slot :had)))
        (sb-int:unencapsulate name 'hashing-interrupt)))))

(define-test hashing-an-interrupt-between-the-wait-and-the-body-loses-no-slot
  (let ((hasher (hashing-hasher (make-fake-argon2))))
    (is eq :interrupted (hashing-interrupt-at 'sb-thread:wait-on-semaphore :after hasher))
    (true (hashing-one-slot-left? hasher))))

(define-test hashing-an-interrupt-as-the-slot-is-given-back-loses-no-slot
  (let ((hasher (hashing-hasher (make-fake-argon2))))
    (is eq :interrupted (hashing-interrupt-at 'sb-thread:signal-semaphore :before hasher))
    (true (hashing-one-slot-left? hasher))))

(define-test hashing-a-slot-is-worth-nothing-after-its-extent
  (let* ((fake (make-fake-argon2))
         (slot (with-hash-slot (slot (hashing-hasher fake)) slot))
         (password (make-password "a password")))
    (fail (hash-password slot password) 'type-error)
    (fail (verify-password slot *argon2-vector* password) 'type-error)
    (fail (make-dummy-phc slot) 'type-error)
    (is equal '() (fake-argon2-calls fake))))

(define-test hashing-the-slots-and-the-wait-have-the-ranges-of-the-record
  (let ((fake (make-fake-argon2)))
    (dolist (good '((1 100) (16 10000)))
      (true (hashing-hasher fake :slots (first good) :wait-ms (second good))))
    (dolist (bad '((0 100) (17 100) (1 99) (1 10001) (1.0 100) (nil 100) (1 nil)))
      (fail (hashing-hasher fake :slots (first bad) :wait-ms (second bad)) 'type-error))
    (is equal '() (fake-argon2-calls fake))))

;;; Hashing and verifying

(defun hashing-recorded-entropy (cell)
  "An entropy whose counts, the latest first, are pushed onto the car of CELL."
  (let ((entropy (make-fake-entropy 5)))
    (lambda (count)
      (push count (car cell))
      (funcall entropy count))))

(define-test hashing-each-hash-has-a-fresh-salt-of-16-octets-from-the-random-source
  (let* ((counts (list '()))
         (hasher (hashing-hasher (make-fake-argon2)
                                 :random-octets (hashing-recorded-entropy counts)))
         (password (make-password "a password"))
         (phcs (with-hash-slot (slot hasher)
                 (list (hash-password slot password) (hash-password slot password)))))
    (is equal '(16 16) (car counts))
    (false (equal (first phcs) (second phcs)))))

(define-test hashing-a-password-verifies-against-its-own-hash-with-one-call
  (let* ((fake (make-fake-argon2))
         (hasher (hashing-hasher fake)))
    (with-hash-slot (slot hasher)
      (let ((phc (hash-password slot (make-password "a password"))))
        (is eq t (verify-password slot phc (make-password "a password")))
        (is equal '(:verify :hash) (fake-argon2-calls fake))
        (is eq nil (verify-password slot phc (make-password "b password")))
        (is equal '(:verify :verify :hash) (fake-argon2-calls fake))))))

(define-test hashing-a-password-too-long-to-be-normalized-never-matches-and-costs-one-verification
  (let* ((fake (make-fake-argon2))
         (hasher (hashing-hasher fake))
         ;; MAKE-PASSWORD takes the octets of the first 1024 characters of a longer text
         (longest (make-string 1024 :initial-element #\a)))
    (with-hash-slot (slot hasher)
      (let ((phc (hash-password slot (make-password longest))))
        (is eq t (verify-password slot phc (make-password longest)))
        ;; its octets are those of the right password, and the answer is still no
        (is eq nil (verify-password slot phc (make-password (format nil "~Ax" longest))))
        (is equal '(:verify :verify :hash) (fake-argon2-calls fake))))))

(defparameter *hashing-costly-phc*
  (format nil "$argon2id$v=19$m=65536,t=4,p=4$~A$~A" (make-string 22 :initial-element #\A)
          (make-string 43 :initial-element #\A))
  "A well-formed string that costs more than the current profile.")

(define-test hashing-a-stored-hash-of-no-accepted-profile-is-an-error-and-is-not-verified
  (let ((fake (make-fake-argon2)))
    (with-hash-slot (slot (hashing-hasher fake))
      (fail (verify-password slot *hashing-costly-phc* (make-password "password"))
            'password-hash-unacceptable)
      (is equal '() (fake-argon2-calls fake)))))

(define-test hashing-verifies-a-current-and-an-obsolete-profile-and-refuses-another
  (flet ((judged (hasher phc)
           ;; what a sign-in asks: does it match, and is the profile obsolete
           (with-hash-slot (slot hasher)
             (list (verify-password slot phc (make-password "password")) (phc-standing phc)))))
    (let* ((fake (make-fake-argon2))
           (hasher (hashing-hasher fake)))
      (is equal '(t :current)
          (judged hasher (with-hash-slot (slot hasher)
                           (hash-password slot (make-password "password")))))
      (is equal '(:verify :hash) (fake-argon2-calls fake))
      (is eq :unacceptable (phc-standing *hashing-costly-phc*))
      (fail (judged hasher *hashing-costly-phc*) 'password-hash-unacceptable)
      (is equal '(:verify :hash) (fake-argon2-calls fake)))
    ;; the published vector, on the real library: it is of 256 KiB
    (is equal '(t :obsolete)
        (judged (make-password-hasher (open-argon2!) :random-octets (make-fake-entropy 1)
                                                     :slots 1 :wait-ms 100)
                *argon2-vector*))))

(define-test hashing-a-failure-of-the-library-is-never-a-wrong-password
  (with-hash-slot (slot (hashing-hasher (make-fake-argon2 :code -22)))
    (is eql -22 (argon2-outcome (lambda ()
                                  (verify-password slot *argon2-vector*
                                                   (make-password "password")))))
    ;; also for the password whose answer is always no
    (is eql -22 (argon2-outcome (lambda ()
                                  (verify-password slot *argon2-vector*
                                                   (make-password (make-string 1025 :initial-element
                                                                               #\a))))))))

(define-test hashing-a-wrong-argument-is-refused-without-being-printed
  (let ((fake (make-fake-argon2)))
    (with-hash-slot (slot (hashing-hasher fake))
      (flet ((refused (thunk) (is eq :redacted (argon2-refusal thunk))))
        (refused (lambda () (hash-password slot "a password")))
        (refused (lambda () (hash-password "a password" slot)))
        (refused (lambda () (verify-password slot *argon2-vector* "a password")))
        (refused (lambda () (verify-password "a password" *argon2-vector* slot)))))
    (is equal '() (fake-argon2-calls fake))))

(define-test hashing-the-dummy-is-the-hash-of-32-random-octets
  (let* ((counts (list '()))
         (given '())
         (hasher (make-password-hasher
                  (make-argon2 :hash-function (lambda (password salt &rest profile)
                                                (declare (ignore profile))
                                                (push (list (length password) (length salt)) given)
                                                (values 0 "the dummy"))
                               :verify-function (constantly -35))
                  :random-octets (hashing-recorded-entropy counts) :slots 1 :wait-ms 100)))
    (is equal "the dummy" (with-hash-slot (slot hasher) (make-dummy-phc slot)))
    (is equal '((32 16)) given)
    ;; both from the random source: the password and the salt
    (is equal '(16 32) (sort (copy-list (car counts)) #'<))))
