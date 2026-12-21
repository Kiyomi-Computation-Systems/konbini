(in-package #:konbini.lib.logging.tests)

;;;; The stream writer. A Gray stream, PROBE-STREAM, stands in for a stream
;;;; that fails; a file under .guix-env/tmp/ stands in for the container's
;;;; pipe.

(define-condition probe-failure (error) ()
  (:documentation "An error that is not a STREAM-ERROR."))

(defclass probe-stream (sb-gray:fundamental-character-output-stream)
  ((text :initform (make-string-output-stream) :reader probe-text-stream)
   (writes :initform 0 :accessor probe-writes)
   (finishes :initform 0 :accessor probe-finishes)
   (fail-writes :initform '() :initarg :fail-writes :accessor probe-fail-writes
                :documentation "The numbers of the writes that fail, counted from 1.")
   (fail-finish? :initform nil :initarg :fail-finish? :accessor probe-fail-finish?)
   (kind :initform :stream-error :initarg :kind :accessor probe-kind))
  (:documentation "A character output stream that counts its writes and
finishes and fails on request: with a STREAM-ERROR, or with a PROBE-FAILURE
when KIND is :OTHER. What it holds is read with PROBE-TEXT."))

(defun probe-fail! (probe)
  "Signal the failure PROBE is set to."
  (ecase (probe-kind probe)
    (:stream-error (error 'sb-int:simple-stream-error
                          :stream probe :format-control "probe" :format-arguments '()))
    (:other (error 'probe-failure))))

(defmethod sb-gray:stream-write-char ((probe probe-stream) character)
  (incf (probe-writes probe))
  (when (member (probe-writes probe) (probe-fail-writes probe)) (probe-fail! probe))
  (write-char character (probe-text-stream probe))
  character)

(defmethod sb-gray:stream-write-string ((probe probe-stream) string &optional (start 0) end)
  (incf (probe-writes probe))
  (when (member (probe-writes probe) (probe-fail-writes probe)) (probe-fail! probe))
  (write-string string (probe-text-stream probe) :start start :end end)
  string)

(defmethod sb-gray:stream-line-column ((probe probe-stream))
  nil)

(defmethod sb-gray:stream-finish-output ((probe probe-stream))
  (incf (probe-finishes probe))
  (when (probe-fail-finish? probe) (probe-fail! probe))
  nil)

(defun probe-text (probe)
  "Everything PROBE has been given so far."
  (let ((text (get-output-stream-string (probe-text-stream probe))))
    (write-string text (probe-text-stream probe))
    text))

(defun written-by-writer (&rest lines)
  "Make a writer for a string stream, hand it LINES, and return what the
stream holds."
  (let* ((stream (make-string-output-stream))
         (writer (make-stream-writer stream)))
    (dolist (line lines)
      (write-line! writer line))
    (get-output-stream-string stream)))

(defun call-with-scratch-file (function)
  "Call FUNCTION with a character output stream on a file under
.guix-env/tmp/ and its pathname. The stream is closed and the file deleted
afterwards."
  (let* ((path (merge-pathnames
                (format nil ".guix-env/tmp/logging-writer-~D.log"
                        (random 1000000000 (make-random-state t)))
                (uiop:getcwd)))
         (stream (progn (ensure-directories-exist path)
                        (open path :direction :output :if-exists :supersede
                                   :external-format :utf-8))))
    (unwind-protect (funcall function stream path)
      (close stream)
      (uiop:delete-file-if-exists path))))

(defun read-scratch-file (path)
  "The text of the file at PATH, read as UTF-8."
  (uiop:read-file-string path :external-format :utf-8))

(define-test the-line-arrives-exactly-with-one-newline
  (is string= (format nil "hello world~%") (written-by-writer "hello world"))
  (is string= (format nil "~%") (written-by-writer ""))
  (is string= (format nil "a~%b~%") (written-by-writer "a" "b")))

(define-test a-tilde-is-not-a-format-directive
  (is string= (format nil "~~A ~~% 100%~%") (written-by-writer "~A ~% 100%"))
  (is string= (format nil "~~~%") (written-by-writer "~"))
  (is string= (format nil "~~D~~S~~@{~~}~%") (written-by-writer "~D~S~@{~}")))

(define-test non-ascii-passes-through
  (let ((line (format nil "{\"k\":\"é~C日~C\"}" (code-char #x1F4D3) (code-char #x2028))))
    (is string= (format nil "~A~%" line) (written-by-writer line))))

(define-test write-line!-returns-no-value
  (let ((writer (make-stream-writer (make-string-output-stream))))
    (is equal '() (multiple-value-list (write-line! writer "x")))))

(define-test two-writers-on-two-streams-stay-separate
  (let* ((first (make-string-output-stream))
         (second (make-string-output-stream))
         (one (make-stream-writer first))
         (two (make-stream-writer second)))
    (write-line! one "one-a")
    (write-line! two "two-a")
    (write-line! one "one-b")
    (is string= (format nil "one-a~%one-b~%") (get-output-stream-string first))
    (is string= (format nil "two-a~%") (get-output-stream-string second))))

(define-test the-line-is-flushed-at-once
  (let* ((probe (make-instance 'probe-stream))
         (writer (make-stream-writer probe)))
    (is = 0 (probe-finishes probe))
    (write-line! writer "x")
    (is = 1 (probe-finishes probe))
    (write-line! writer "y")
    (is = 2 (probe-finishes probe)))
  (call-with-scratch-file
   (lambda (stream path)
     (let ((writer (make-stream-writer stream)))
       (write-line! writer "flushed-line")
       (is string= (format nil "flushed-line~%") (read-scratch-file path))
       (write-line! writer "second")
       (is string= (format nil "flushed-line~%second~%") (read-scratch-file path))))))

(define-test the-line-and-its-newline-are-one-write
  (let* ((probe (make-instance 'probe-stream))
         (writer (make-stream-writer probe)))
    (write-line! writer "abc")
    (is = 1 (probe-writes probe))
    (is string= (format nil "abc~%") (probe-text probe)))
  ;; the second write fails: no line is ever left without its newline
  (let* ((probe (make-instance 'probe-stream :fail-writes '(2)))
         (writer (make-stream-writer probe)))
    (write-line! writer "abc")
    (write-line! writer "def")
    (is string= (format nil "abc~%") (probe-text probe))
    (is = 1 (stream-writer-dropped-lines writer))))

(define-test a-stream-error-in-write-drops-one-line-and-writing-goes-on
  (let* ((probe (make-instance 'probe-stream :fail-writes '(1)))
         (writer (make-stream-writer probe)))
    (is = 0 (stream-writer-dropped-lines writer))
    (is equal '() (multiple-value-list (write-line! writer "lost")))
    (is = 1 (stream-writer-dropped-lines writer))
    (write-line! writer "next-one")
    (write-line! writer "next-two")
    (is = 1 (stream-writer-dropped-lines writer))
    (is string= (format nil "next-one~%next-two~%") (probe-text probe))))

(define-test a-stream-error-in-finish-output-drops-one-line-and-writing-goes-on
  (let* ((probe (make-instance 'probe-stream :fail-finish? t))
         (writer (make-stream-writer probe)))
    (is equal '() (multiple-value-list (write-line! writer "first")))
    (is = 1 (stream-writer-dropped-lines writer))
    (setf (probe-fail-finish? probe) nil)
    (write-line! writer "second")
    (is = 1 (stream-writer-dropped-lines writer))
    (is string= (format nil "first~%second~%") (probe-text probe))))

(define-test a-closed-stream-drops-every-line
  (call-with-scratch-file
   (lambda (stream path)
     (declare (ignore path))
     (let ((writer (make-stream-writer stream)))
       (close stream)
       (write-line! writer "a")
       (is = 1 (stream-writer-dropped-lines writer))
       (write-line! writer "b")
       (write-line! writer "c")
       (is = 3 (stream-writer-dropped-lines writer))))))

(define-test an-error-that-is-not-a-stream-error-propagates-and-frees-the-lock
  (let* ((probe (make-instance 'probe-stream :fail-writes '(1) :kind :other))
         (writer (make-stream-writer probe)))
    (fail (write-line! writer "boom") probe-failure)
    (is = 0 (stream-writer-dropped-lines writer))
    (setf (probe-fail-writes probe) '())
    (write-line! writer "after")
    (is string= (format nil "after~%") (probe-text probe))
    (let ((result (sb-thread:join-thread
                   (sb-thread:make-thread (lambda () (write-line! writer "other-thread") :done))
                   :timeout 10 :default :timeout)))
      (is eq :done result))
    (is string= (format nil "after~%other-thread~%") (probe-text probe)))
  (let* ((probe (make-instance 'probe-stream :fail-finish? t :kind :other))
         (writer (make-stream-writer probe)))
    (fail (write-line! writer "boom") probe-failure)
    (is = 0 (stream-writer-dropped-lines writer))))

(define-test make-stream-writer-refuses-what-is-not-an-open-character-output-stream
  (fail (make-stream-writer "stream") type-error)
  (fail (make-stream-writer nil) type-error)
  (fail (make-stream-writer (make-string-input-stream "x")) type-error)
  (let ((closed (make-string-output-stream)))
    (close closed)
    (fail (make-stream-writer closed) type-error))
  (let ((closed (make-instance 'probe-stream)))
    (close closed)
    (fail (make-stream-writer closed) type-error))
  (call-with-scratch-file
   (lambda (stream path)
     (declare (ignore path))
     (close stream)
     (fail (make-stream-writer stream) type-error)))
  (call-with-scratch-file
   (lambda (stream path)
     (declare (ignore stream))
     (with-open-file (binary path :direction :output :if-exists :supersede
                                  :element-type '(unsigned-byte 8))
       (fail (make-stream-writer binary) type-error)))))

(define-test write-line!-refuses-a-non-string-and-writes-nothing
  (let* ((probe (make-instance 'probe-stream))
         (writer (make-stream-writer probe)))
    (dolist (bad (list nil 5 :line #\a '("x")))
      (fail (write-line! writer bad) type-error))
    (is string= "" (probe-text probe))
    (is = 0 (probe-writes probe))
    (is = 0 (stream-writer-dropped-lines writer)))
  (fail (write-line! "not a writer" "x") type-error))

(defun thread-line (thread-number index filler)
  "The line that thread THREAD-NUMBER writes as its INDEX-th."
  (format nil "t~D-~D-~A" thread-number index filler))

(define-test four-threads-write-whole-lines-through-one-writer
  (call-with-scratch-file
   (lambda (stream path)
     (let* ((writer (make-stream-writer stream))
            (filler (make-string 280 :initial-element #\x))
            (threads (mapcar (lambda (thread-number)
                               (sb-thread:make-thread
                                (lambda ()
                                  (dotimes (index 2000)
                                    (write-line! writer (thread-line thread-number index filler))))))
                             '(0 1 2 3))))
       (mapc #'sb-thread:join-thread threads)
       (let* ((text (read-scratch-file path))
              (lines (uiop:split-string text :separator '(#\Newline)))
              (expected (sort (mapcan (lambda (thread-number)
                                        (mapcar (lambda (index)
                                                  (thread-line thread-number index filler))
                                                (alexandria:iota 2000)))
                                      '(0 1 2 3))
                              #'string<)))
         ;; the text ends in a newline, so the split ends in one empty string
         (is = 8001 (length lines))
         (is string= "" (car (last lines)))
         (is = 0 (stream-writer-dropped-lines writer))
         (is equal expected (sort (butlast lines) #'string<)))))))

(define-test a-sink-over-the-writer-writes-one-line-per-event
  (let* ((stream (make-string-output-stream))
         (sink (make-sink :info (constantly 0)
                          (stream-writer-line-function (make-stream-writer stream)))))
    (log-event! sink :debug "dropped_x")
    (log-event! sink :info "kept_x" "note" "100% ~A")
    (log-event! sink :warn "kept_y")
    (is string=
        (format nil "{\"time\":\"1970-01-01T00:00:00.000Z\",\"level\":\"info\",\"event\":\"kept_x\",\"note\":\"100% ~~A\"}~%{\"time\":\"1970-01-01T00:00:00.000Z\",\"level\":\"warn\",\"event\":\"kept_y\"}~%")
        (get-output-stream-string stream))))

(define-test the-printed-writer-shows-the-count-and-nothing-of-the-stream
  (let* ((probe (make-instance 'probe-stream :fail-writes '(1)))
         (writer (make-stream-writer probe)))
    (is string= "#<STREAM-WRITER dropped 0>" (prin1-to-string writer))
    (write-line! writer "lost")
    (is string= "#<STREAM-WRITER dropped 1>" (prin1-to-string writer))
    (is string= "#<STREAM-WRITER dropped 1>" (princ-to-string writer))
    (false (contains? "PROBE" (prin1-to-string writer)))))
