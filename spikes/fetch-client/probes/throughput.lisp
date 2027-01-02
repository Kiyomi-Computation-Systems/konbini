;;;; What a hop costs when nothing goes wrong: the processor time and the seconds of a
;;;; body of 64 MiB, plain and over TLS, and of 200 small requests one after another.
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
                                :limit *octets* :deadline 60 :ca-file ca-file)))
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

(let* ((authority (make-authority!))
       (certificate (issue-certificate! authority "site.test"))
       (ca-file (certificate-file authority))
       (file (write-octets-file! "large.http"
                                 (concatenate 'string
                                              (http-head "HTTP/1.1 200 OK"
                                                         (format nil "Content-Length: ~D" *octets*))
                                              (make-string *octets* :initial-element #\A)))))
  (with-server (server (start-tls-server! certificate :mode :files
                                          :directory (uiop:pathname-directory-pathname file)))
    (dotimes (turn 3)
      (observe "TLS" (cost (lambda ()
                             (whole-body "https://site.test/large.http" server ca-file)))))))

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
