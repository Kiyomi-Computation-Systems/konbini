(in-package #:konbini.lib.random)

(defparameter +random-source-path+ "/dev/urandom"
  "The device RANDOM-OCTETS reads when it is given no other path.")

(define-condition random-source-unavailable (error)
  ((path :initarg :path :reader random-source-unavailable-path
         :documentation "The path that could not be opened or read."))
  (:report (lambda (condition stream)
             (format stream "The random source ~A cannot be read."
                     (random-source-unavailable-path condition))))
  (:documentation "The random source could not be opened, or ended before it
gave the octets asked for. There is no fallback: the caller fails."))

(defun random-octets (count &key (path +random-source-path+))
  "A fresh (SIMPLE-ARRAY (UNSIGNED-BYTE 8) (COUNT)) of octets read from the
operating system's random source at PATH.

- COUNT is an integer from 1 to 4096; anything else is a TYPE-ERROR, as is a
  PATH that is not a string. Nothing is opened before the arguments are
  checked.
- The device is opened, read and closed inside the call, on every call, also
  when the read fails. Nothing is kept between calls.
- A device that cannot be opened, or that ends before COUNT octets were read
  (a short read is retried until the count is reached or end of file), is
  RANDOM-SOURCE-UNAVAILABLE with the path. No other source is tried and no
  partial result is returned.
- The stream's element type is (UNSIGNED-BYTE 8): no external format is
  involved."
  (check-type count (integer 1 4096))
  (check-type path string)
  (let* ((octets (make-array count :element-type '(unsigned-byte 8)))
         (complete?
          (handler-case
              (with-open-file (stream (sb-ext:parse-native-namestring path)
                                      :element-type '(unsigned-byte 8))
                (= count (read-sequence octets stream)))
            (file-error () nil)
            (stream-error () nil))))
    (if complete?
        octets
        (error 'random-source-unavailable :path path))))
