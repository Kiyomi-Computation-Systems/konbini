(in-package #:konbini.service.koseki.tests)

;;;; The binding of libargon2. What concerns the codes and the threads runs on the fake; the
;;;; published vector, the current profile and the foreign memory on the real library. The vector
;;;; is one of src/test.c in P-H-C/phc-winner-argon2, release 20190702; at 256 KiB it costs
;;;; nothing. One hash and two verifications here are of the product's 64 MiB.

(defparameter *argon2-vector*
  "$argon2id$v=19$m=256,t=2,p=2$c29tZXNhbHQ$bQk8UB/VmZZF4Oo79iDXuL5/0ttZwg2f/5U52iv1cDc"
  "test.c, the Argon2id test of version 19 with t=2, m=2^8, p=2: \"password\", \"somesalt\".")

(defparameter *argon2-salt*
  (coerce '(0 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15) 'octets)
  "Sixteen octets, the fewest the product takes.")

(define-test a-published-vector-verifies-and-one-changed-octet-is-a-mismatch
  (let ((argon2 (open-argon2!)))
    (is eq t (argon2-verify argon2 *argon2-vector* (utf-8 "password")))
    ;; the last octet of the password, then the first of the tag
    (is eq nil (argon2-verify argon2 *argon2-vector* (utf-8 "passwore")))
    (is eq nil (argon2-verify argon2 (substitute #\c #\b *argon2-vector* :from-end t :count 1
                                                 :end (+ 2 (position #\$ *argon2-vector*
                                                                     :from-end t)))
                              (utf-8 "password")))
    ;; no password at all is a mismatch, not a failure
    (is eq nil (argon2-verify argon2 *argon2-vector* (utf-8 "")))))

(define-test argon2-the-hash-function-gives-the-published-string
  ;; ARGON2-HASH knows one profile only, so this asks the function under it.
  (let ((hash (konbini.service.koseki::argon2-hash-function (open-argon2!))))
    (is equal (list 0 *argon2-vector*)
        (multiple-value-list (funcall hash (utf-8 "password") (utf-8 "somesalt") 2 256 2 32)))
    ;; a salt of 4 octets: ARGON2_SALT_TOO_SHORT, and no string
    (is equal '(-6 nil)
        (multiple-value-list (funcall hash (utf-8 "password") (utf-8 "some") 2 256 2 32)))))

(define-test argon2-a-hash-is-of-the-current-profile-and-verifies
  (let* ((argon2 (open-argon2!))
         (phc (argon2-hash argon2 (utf-8 "a fine password") *argon2-salt*))
         (start "$argon2id$v=19$m=65536,t=3,p=4$AAECAwQFBgcICQoLDA0ODw$"))
    (is eql (length start) (mismatch start phc))
    ;; a tag of 32 octets is 43 digits
    (is = (+ (length start) 43) (length phc))
    (is eq t (argon2-verify argon2 phc (utf-8 "a fine password")))
    (is eq nil (argon2-verify argon2 phc (utf-8 "a fine passwore")))))

;;; The codes

(defun argon2-outcome (thunk)
  "The value of THUNK in a list, or the code of the ARGON2-FAILED it signals."
  (handler-case (list (funcall thunk))
    (argon2-failed (condition) (argon2-failed-code condition))))

(define-test argon2-only-the-mismatch-code-says-no-and-every-other-is-a-failure
  (flet ((verified (code)
           (argon2-outcome (lambda ()
                             (argon2-verify (fake-argon2-value (make-fake-argon2 :code code))
                                            *argon2-vector* (utf-8 "password"))))))
    (is equal '(t) (verified 0))
    (is equal '(nil) (verified -35))
    ;; -22 is a failed allocation: no result exists, so it is never a failed sign-in
    (dolist (code '(-22 -32 -33 -34 -36 -1 1 35))
      (is eql code (verified code)))))

(define-test argon2-a-hash-with-any-code-but-0-is-a-failure
  (dolist (code '(-22 -35 -6 1))
    (is eql code (argon2-outcome
                  (lambda () (argon2-hash (fake-argon2-value (make-fake-argon2 :code code))
                                          (utf-8 "password") *argon2-salt*))))))

(define-test argon2-the-real-library-fails-on-a-string-it-cannot-read
  (let ((argon2 (open-argon2!)))
    (dolist (phc (list "$argon2id$v=19$m=256,t=2,p=2$c29tZXNhbHQ" "$argon2id$" "x" ""))
      (is eql -32 (argon2-outcome (lambda () (argon2-verify argon2 phc (utf-8 "password"))))))))

(define-test argon2-a-failure-says-its-code-and-nothing-else
  (let ((condition (handler-case
                       (argon2-verify (fake-argon2-value (make-fake-argon2 :code -22))
                                      *argon2-vector* (utf-8 "password"))
                     (argon2-failed (condition) condition))))
    (is equal "libargon2 failed with its code -22." (princ-to-string condition))))

;;; Arguments

(defun argon2-refusal (thunk)
  "The datum of the TYPE-ERROR that THUNK signals, or :NONE."
  (handler-case (progn (funcall thunk) :none)
    (type-error (condition) (type-error-datum condition))))

(define-test argon2-a-wrong-argument-is-refused-without-being-printed-or-hashed
  (let* ((fake (make-fake-argon2))
         (argon2 (fake-argon2-value fake))
         (octets (utf-8 "password")))
    (flet ((refused (thunk) (is eq :redacted (argon2-refusal thunk))))
      (refused (lambda () (argon2-verify argon2 *argon2-vector* "password")))
      (refused (lambda () (argon2-verify argon2 *argon2-vector* (coerce octets 'list))))
      (refused (lambda () (argon2-verify argon2 nil octets)))
      (refused (lambda () (argon2-verify argon2 octets *argon2-vector*)))
      (refused (lambda () (argon2-verify *argon2-vector* argon2 octets)))
      (refused (lambda () (argon2-hash argon2 "password" *argon2-salt*)))
      (refused (lambda () (argon2-hash argon2 octets "sixteen letters.")))
      (refused (lambda () (argon2-hash octets argon2 *argon2-salt*)))
      ;; C would end the string at the NUL and read what stands before it
      (refused (lambda ()
                 (argon2-verify argon2 (format nil "~A~Cx" *argon2-vector* (code-char 0)) octets)))
      (refused (lambda () (argon2-verify argon2 (format nil "~A~C" *argon2-vector* (code-char 233))
                                         octets))))
    (is equal '() (fake-argon2-calls fake))))

(define-test argon2-a-salt-of-fewer-than-16-octets-is-refused-before-the-library
  (let* ((fake (make-fake-argon2))
         (argon2 (fake-argon2-value fake)))
    (is eq :redacted (argon2-refusal (lambda ()
                                       (argon2-hash argon2 (utf-8 "password")
                                                    (subseq *argon2-salt* 1)))))
    (is equal '() (fake-argon2-calls fake))
    (is eq :none (argon2-refusal (lambda ()
                                   (argon2-hash argon2 (utf-8 "password") *argon2-salt*))))))

(define-test argon2-the-hash-function-is-given-the-current-profile
  (let* ((given '())
         (argon2 (make-argon2 :hash-function (lambda (&rest arguments)
                                               (setf given arguments)
                                               (values 0 "the string"))
                              :verify-function (constantly 0))))
    (is equal "the string" (argon2-hash argon2 (utf-8 "password") *argon2-salt*))
    ;; the password, the salt, t, m in KiB, p, the octets of the tag (ADR 0004)
    (is equalp (list (utf-8 "password") *argon2-salt* 3 65536 4 32) given)))

;;; A thread inside a call is not interrupted

(defun argon2-interrupted-call (call)
  "What happened, in order, when a thread that was inside CALL, a function of an ARGON2, was
interrupted there: the interrupt is sent before the call may end, so without protection it runs
before the call ends."
  (let* ((entered (sb-thread:make-semaphore))
         (release (sb-thread:make-semaphore))
         (trace (list '()))
         (argon2 (fake-argon2-value
                  (make-fake-argon2 :before (lambda (kind)
                                              (declare (ignore kind))
                                              (sb-thread:signal-semaphore entered)
                                              (fake-argon2-reached? release)
                                              (sb-ext:atomic-push :call-ended (car trace))))))
         (thread (fake-argon2-spawn (lambda () (funcall call argon2) :returned))))
    (true (fake-argon2-reached? entered))
    (sb-thread:interrupt-thread thread (lambda () (sb-ext:atomic-push :interrupt (car trace))))
    (sb-thread:signal-semaphore release)
    (is equal '(:returned) (fake-argon2-finish thread))
    (reverse (car trace))))

(define-test argon2-an-interrupt-waits-until-the-call-has-returned
  (is equal '(:call-ended :interrupt)
      (argon2-interrupted-call
       (lambda (argon2) (argon2-verify argon2 *argon2-vector* (utf-8 "password")))))
  (is equal '(:call-ended :interrupt)
      (argon2-interrupted-call
       (lambda (argon2) (argon2-hash argon2 (utf-8 "password") *argon2-salt*)))))

;;; Foreign memory

(defun argon2-released-rooms (thunk)
  "Call THUNK and return the foreign rooms it gave back, each as the list of its octets at the
moment it was freed, in order. A room that is released and not freed is missing."
  (let ((sizes (make-hash-table))
        (rooms '()))
    (sb-int:encapsulate 'konbini.service.koseki::%release-room! 'argon2-spy
                        (lambda (function pointer size)
                          (setf (gethash (cffi:pointer-address pointer) sizes) size)
                          (funcall function pointer size)))
    (sb-int:encapsulate 'cffi:foreign-free 'argon2-spy
                        (lambda (function pointer)
                          (let ((size (gethash (cffi:pointer-address pointer) sizes)))
                            (when size
                              (push (coerce (let ((octets (make-array size)))
                                              (dotimes (index size octets)
                                                (setf (aref octets index)
                                                      (cffi:mem-aref pointer :unsigned-char
                                                                     index))))
                                            'list)
                                    rooms)))
                          (funcall function pointer)))
    (unwind-protect (funcall thunk)
      (sb-int:unencapsulate 'cffi:foreign-free 'argon2-spy)
      (sb-int:unencapsulate 'konbini.service.koseki::%release-room! 'argon2-spy))
    (nreverse rooms)))

(define-test argon2-foreign-memory-is-zeroed-and-freed-on-every-path
  (let* ((argon2 (open-argon2!))
         (hash (konbini.service.koseki::argon2-hash-function argon2))
         (password (utf-8 "password")))
    (flet ((released (count thunk)
             (let ((rooms (argon2-released-rooms thunk)))
               (is = count (length rooms))
               (true (every (lambda (room) (every #'zerop room)) rooms))
               (true (some (lambda (room) (= (length password) (length room))) rooms)))))
      ;; a match, a mismatch and a failure: the string and the password
      (released 2 (lambda () (argon2-verify argon2 *argon2-vector* password)))
      (released 2 (lambda () (argon2-verify argon2 *argon2-vector* (utf-8 "passwore"))))
      (released 2 (lambda () (argon2-outcome (lambda () (argon2-verify argon2 "x" password)))))
      ;; a hash, and one that fails: the password, the salt and the output
      (released 3 (lambda () (funcall hash password (utf-8 "somesalt") 2 256 2 32)))
      (released 3 (lambda () (funcall hash password (utf-8 "some") 2 256 2 32)))
      ;; a body that leaves by another way
      (released 1 (lambda ()
                    (catch 'argon2-left
                      (konbini.service.koseki::%call-with-foreign-octets
                       (lambda (pointer) (declare (ignore pointer)) (throw 'argon2-left nil))
                       password)))))))

;;; Opening the library

(defun argon2-opening-reason (name replacement)
  "The reason of the ARGON2-UNAVAILABLE that OPEN-ARGON2! signals, or :OPENED, while this thread's
calls of NAME go to REPLACEMENT, a function of the wrapped function and its arguments."
  (let ((this-thread sb-thread:*current-thread*))
    (sb-int:encapsulate name 'argon2-opening
                        (lambda (function &rest arguments)
                          (apply (if (eq this-thread sb-thread:*current-thread*)
                                     replacement
                                     #'funcall)
                                 function arguments)))
    (unwind-protect (handler-case (progn (open-argon2!) :opened)
                      (argon2-unavailable (condition) (argon2-unavailable-reason condition)))
      (sb-int:unencapsulate name 'argon2-opening))))

(define-test argon2-a-library-that-is-missing-or-lacks-a-function-is-unavailable
  (is eq :no-library
      (argon2-opening-reason 'cffi:load-foreign-library
                             (lambda (function &rest arguments)
                               (declare (ignore arguments))
                               ;; the real search, for a library nobody has
                               (funcall function "libargon2-of-no-release.so.99"))))
  (dolist (missing '("argon2id_hash_encoded" "argon2id_verify" "argon2_encodedlen"))
    (is eq :no-function
        (argon2-opening-reason 'cffi:foreign-symbol-pointer
                               (lambda (function name &rest arguments)
                                 (if (equal name missing)
                                     nil
                                     (apply function name arguments))))))
  (is eq :opened (argon2-opening-reason 'cffi:foreign-symbol-pointer #'funcall)))
