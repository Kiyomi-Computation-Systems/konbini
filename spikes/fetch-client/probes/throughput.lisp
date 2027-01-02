;;;; What a hop costs when nothing goes wrong: the processor time and the seconds of a
;;;; body of 64 MiB, plain and over TLS, and of 200 small requests one after another.
;;;; Over TLS each way for a body to end is measured, because an adapter in Lisp reads
;;;; cl+ssl otherwise when it does not know how much is to come.
;;;; It was written for the comparison and runs for all three clients. No verdicts: no
;;;; criterion speaks of speed.

(in-package #:fetch-client)

(defparameter *octets* (* 64 1024 1024))
(defparameter *small-requests* 200)

(defun cost (function)
  "The seconds and the processor seconds of this process, and the octets consed."
  (sb-ext:gc :full t)
  (let ((run (get-internal-run-time))
        (consed (sb-ext:get-bytes-consed)))
    (multiple-value-bind (value seconds) (timed (funcall function))
      (list :seconds (/ (round (* 1000 seconds)) 1000.0)
            :processor (/ (round (* 1000 (- (get-internal-run-time) run))
                                 internal-time-units-per-second)
                          1000.0)
            :consed-mib (round (- (sb-ext:get-bytes-consed) consed) 1048576)
            :result value))))

(defun whole-body (url server ca-file)
  (let ((outcome (fetch-one-hop url (server-address server) (server-port server)
                                :limit *octets* :deadline 60 :ca-file ca-file
                                ;; The gzip is a little larger than what is in it.
                                :early-size-check? nil)))
    (if (answer-p outcome)
        (list (answer-status outcome) (answer-octets outcome))
        (list (failure-kind outcome) (failure-message outcome)))))

(section "a body of 64 MiB with a Content-Length, three times")
(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK"
                                           (format nil "Content-Length: ~D" *octets*)))
                        (:fill ,*octets* 65))))
  (dotimes (turn 3)
    (observe "plain" (cost (lambda () (whole-body "http://site.test/" server nil))))))

(defparameter *piece* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 65))

(defun write-pieces! (name head before after end)
  "A response of HEAD, 64 MiB in pieces of 64 KiB, each between the texts BEFORE and
AFTER, and END."
  (with-open-file (stream (scratch-file name) :direction :output
                                              :element-type '(unsigned-byte 8))
    (flet ((text! (text) (write-sequence (text-to-octets text) stream)))
      (text! head)
      (dotimes (turn (/ *octets* (length *piece*)))
        (text! before)
        (write-sequence *piece* stream)
        (text! after))
      (text! end))))

(defun write-gzip! ()
  "Two responses in gzip, of 64 MiB that do not compress: \"gzip\" is ended by the close
and \"gzip-length\" has a Content-Length."
  (flet ((path (name) (uiop:escape-sh-token (namestring (scratch-file name)))))
    (uiop:run-program (format nil "head -c ~D /dev/urandom | gzip -1 -n > ~A" *octets* (path "gz")))
    (flet ((response! (name &rest fields)
             (apply #'write-octets-file! (format nil "~A-head" name)
                    (list (apply #'http-head "HTTP/1.1 200 OK" "Content-Encoding: gzip" fields)))
             (uiop:run-program (format nil "cat ~A ~A > ~A" (path (format nil "~A-head" name))
                                       (path "gz") (path name)))))
      (response! "gzip")
      (response! "gzip-length"
                 (format nil "Content-Length: ~D"
                         (with-open-file (stream (scratch-file "gz")) (file-length stream)))))))

(let* ((line-end (format nil "~C~C" #\Return #\Newline))
       (authority (make-authority!))
       (certificate (issue-certificate! authority "site.test"))
       (ca-file (certificate-file authority)))
  (write-pieces! "length" (http-head "HTTP/1.1 200 OK" (format nil "Content-Length: ~D" *octets*))
                 "" "" "")
  (write-pieces! "chunks" (http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                 (format nil "10000~A" line-end) line-end
                 (format nil "0~A~A" line-end line-end))
  (write-pieces! "close" (http-head "HTTP/1.1 200 OK") "" "" "")
  (write-gzip!)
  (with-server (server (start-tls-server! certificate :mode :files
                                          :directory (scratch-directory)))
    (flet ((measure (label name &optional (turns 3))
             (dotimes (turn turns)
               (observe label (cost (lambda ()
                                      (whole-body (format nil "https://site.test/~A" name)
                                                  server ca-file)))))))
      (measure "TLS" "length")
      (section "the same over TLS, ended otherwise")
      (measure "TLS, chunks of 64 KiB" "chunks")
      (measure "TLS, ended by the close" "close")
      (section "the same in gzip, which the octets make no smaller")
      (measure "TLS, gzip, a Content-Length" "gzip-length" 2) ; a probe gets 180 s
      (measure "TLS, gzip, ended by the close" "gzip" 2))))

(section "small requests, one connection each")
(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 5") "hello"))))
  (observe (format nil "~D of them, plain" *small-requests*)
           (cost (lambda ()
                   (count-if (lambda (turn)
                               (declare (ignore turn))
                               (answer-p (fetch-one-hop "http://site.test/" (server-address server)
                                                        (server-port server))))
                             (alexandria:iota *small-requests*))))))
