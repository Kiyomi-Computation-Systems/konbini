(in-package #:konbini.app.tests)

;;; The process generation

(defun octet-vector (&rest octets)
  "A simple vector of OCTETS: not a specialised array, as a source may return."
  (coerce octets 'simple-vector))

(defun counting-source (result)
  "Two values: a random-octets function that records its arguments and returns
RESULT, and a function that gives the recorded arguments."
  (let ((calls '()))
    (values (lambda (count) (push count calls) result)
            (lambda () (reverse calls)))))

(define-test generation-calls-the-source-once-with-16
  (multiple-value-bind (source calls) (counting-source (make-array 16 :initial-element 7))
    (make-process-generation source)
    (is equal '(16) (funcall calls))))

(define-test generation-is-lowercase-hex-of-the-octets
  (is string= "000102030405060708090a0b0c0d0e0f"
      (make-process-generation (constantly (coerce (alexandria:iota 16) 'simple-vector))))
  (is string= "ffffffffffffffffffffffffffffffff"
      (make-process-generation (constantly (make-array 16 :initial-element 255))))
  (is string= "ab10cdef00ff5a0123456789fedcba98"
      (make-process-generation
       (constantly (coerce '(#xab #x10 #xcd #xef #x00 #xff #x5a #x01 #x23 #x45 #x67 #x89
                             #xfe #xdc #xba #x98)
                           '(simple-array (unsigned-byte 8) (16)))))))

(define-test generation-refuses-an-answer-that-is-not-16-octets
  (fail (make-process-generation (constantly (make-array 15 :initial-element 1))) type-error)
  (fail (make-process-generation (constantly (make-array 17 :initial-element 1))) type-error)
  (fail (make-process-generation (constantly '())) type-error)
  (fail (make-process-generation (constantly (make-list 16 :initial-element 1))) type-error)
  (fail (make-process-generation (constantly nil)) type-error)
  (fail (make-process-generation (constantly "0123456789abcdef")) type-error)
  (fail (make-process-generation (constantly (make-array 16 :initial-element 256))) type-error)
  (fail (make-process-generation (constantly (make-array 16 :initial-element -1))) type-error)
  (fail (make-process-generation (constantly (make-array 16 :initial-element 1.0))) type-error)
  (fail (make-process-generation 'not-a-function) type-error))

(define-condition source-broke (error) ()
  (:documentation "A failure of a fake random source."))

(define-test generation-lets-a-source-failure-propagate-unchanged
  (fail (make-process-generation (lambda (count)
                                   (declare (ignore count))
                                   (error 'source-broke)))
        source-broke))

(define-test two-generations-from-the-system-source-differ
  (let ((first (make-process-generation #'konbini.lib.random:random-octets))
        (second (make-process-generation #'konbini.lib.random:random-octets)))
    (is = 32 (length first))
    (is string/= first second)
    (true (every (lambda (character) (digit-char-p character 16)) first))
    (true (notany (function upper-case-p) first))))

;;; The log level

(defun level-configuration (&rest pairs)
  "The configuration of one service with the variables PAIRS set."
  (st-assemble-profile-configuration (profile-of (spec :spine-echo))
                                  :reader (lambda () pairs)))

(define-test configured-log-level-is-info-by-default
  (is eq :info (configured-log-level (level-configuration))))

(define-test configured-log-level-gives-a-level-for-each-choice
  (mapc (lambda (name)
          (let ((level (configured-log-level
                        (level-configuration (cons "KONBINI_APPLICATION_LOG_LEVEL" name)))))
            (true (konbini.lib.logging:level? level))
            (is string= name (konbini.lib.logging:level-name level))))
        '("debug" "info" "warn" "error")))

(define-test the-declared-log-levels-are-the-logging-library-levels
  (let ((declaration (find "application.log.level" (application-declarations '())
                           :key #'declaration-key :test #'string=)))
    (is equal (mapcar #'konbini.lib.logging:level-name konbini.lib.logging:+levels+)
        (rest (konbini.lib.config:declaration-type declaration)))))

(define-test configured-log-level-checks-its-argument
  (fail (configured-log-level nil) type-error))
