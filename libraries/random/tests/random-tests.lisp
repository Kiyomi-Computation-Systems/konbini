(in-package #:konbini.lib.random.tests)

(defun open-descriptor-count ()
  "The number of open file descriptors of this process: those below 4096 that
FSTAT accepts."
  (let ((open-count 0))
    (dotimes (descriptor 4096 open-count)
      (when (sb-unix:unix-fstat descriptor) (incf open-count)))))

(defun make-scratch-directory ()
  (let ((directory (merge-pathnames
                    (format nil "konbini-random-test-~36R/" (random (expt 36 8)
                                                                    (make-random-state t)))
                    (uiop:temporary-directory))))
    (ensure-directories-exist directory)
    directory))

(defun call-with-file-of (octets function)
  "Call FUNCTION with the native name of a fresh regular file holding OCTETS,
in a fresh temporary directory that is removed afterwards."
  (let* ((directory (make-scratch-directory))
         (file (merge-pathnames "source.bin" directory)))
    (unwind-protect
         (progn
           (with-open-file (out file :direction :output :element-type '(unsigned-byte 8)
                                     :if-exists :error)
             (write-sequence octets out))
           (funcall function (sb-ext:native-namestring file)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-file-of ((path-var octets) &body body)
  `(call-with-file-of ,octets (lambda (,path-var) ,@body)))

(defun octet-vector (&rest octets)
  (make-array (length octets) :element-type '(unsigned-byte 8) :initial-contents octets))

(defparameter *missing-path* "/nonexistent-konbini-directory/random-source")

(define-test sixteen-octets-are-returned
  (let ((octets (random-octets 16)))
    (is = 16 (length octets))
    (true (typep octets '(simple-array (unsigned-byte 8) (16))))))

(define-test the-type-and-length-hold-for-several-counts
  (dolist (count '(1 16 4096))
    (let ((octets (random-octets count)))
      (true (typep octets `(simple-array (unsigned-byte 8) (,count)))
            "count ~D gave ~S" count (type-of octets)))))

(define-test a-bad-count-is-a-type-error-and-opens-nothing
  (let ((before (open-descriptor-count)))
    (dolist (count (list 0 4097 -1 1.0 "16" nil))
      (fail (random-octets count) type-error)
      ;; The path is missing: were it opened, the error would be another type.
      (fail (random-octets count :path *missing-path*) type-error))
    (is = before (open-descriptor-count))))

(define-test a-bad-path-is-a-type-error
  (dolist (path (list 42 nil :keyword #p"/dev/urandom" '(1)))
    (fail (random-octets 16 :path path) type-error)))

(define-test a-missing-path-is-unavailable-and-carries-the-path
  (handler-case (progn (random-octets 16 :path *missing-path*)
                       (true nil "no condition was signalled"))
    (random-source-unavailable (condition)
      (is string= *missing-path* (random-source-unavailable-path condition)))))

(define-test a-directory-is-unavailable
  (fail (random-octets 16 :path "/") random-source-unavailable))

(define-test a-short-file-is-unavailable-with-no-partial-result
  (with-file-of (path (octet-vector 1 2 3))
    (let ((result :untouched))
      (handler-case (setf result (random-octets 4 :path path))
        (random-source-unavailable (condition)
          (is string= path (random-source-unavailable-path condition))))
      (is eq :untouched result))
    (is equalp (octet-vector 1 2 3) (random-octets 3 :path path))))

(define-test an-empty-file-is-unavailable
  (with-file-of (path (octet-vector))
    (fail (random-octets 1 :path path) random-source-unavailable)))

(define-test a-file-of-exactly-the-count-returns-its-octets-in-order
  (let ((data (make-array 300 :element-type '(unsigned-byte 8))))
    (dotimes (index 300) (setf (aref data index) (mod (* 7 index) 256)))
    (with-file-of (path data)
      (is equalp data (random-octets 300 :path path))
      (is equalp (subseq data 0 10) (random-octets 10 :path path)))))

(define-test the-result-is-fresh-on-every-call
  (with-file-of (path (octet-vector 9 9))
    (let ((first (random-octets 2 :path path))
          (second (random-octets 2 :path path)))
      (false (eq first second))
      (setf (aref first 0) 0)
      (is = 9 (aref second 0)))))

(define-test two-reads-of-the-device-differ
  (false (equalp (random-octets 16) (random-octets 16))))

(define-test no-descriptor-is-left-open
  (let ((before (open-descriptor-count)))
    (dotimes (index 200) (random-octets 16))
    (is = before (open-descriptor-count)))
  (with-file-of (path (octet-vector 1 2 3))
    (let ((before (open-descriptor-count)))
      (dotimes (index 200)
        (fail (random-octets 4 :path path) random-source-unavailable))
      (is = before (open-descriptor-count)))))

(define-test the-package-holds-no-stream
  (let ((holders '()))
    (do-symbols (symbol (find-package "KONBINI.LIB.RANDOM"))
      (when (and (eq (symbol-package symbol) (find-package "KONBINI.LIB.RANDOM"))
                 (boundp symbol)
                 (streamp (symbol-value symbol)))
        (push symbol holders)))
    (is equal '() holders)))
