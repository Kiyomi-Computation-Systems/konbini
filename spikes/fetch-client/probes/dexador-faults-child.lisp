;;;; The four faults, for the version of Dexador that SPIKE_DEXADOR names. Started by
;;;; dexador-faults.lisp; not a probe (the runner skips -child files).

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *patience* 12 "Seconds to wait for a call whose own limits are 2.")
(defparameter *name* "answers-b.test")
(defparameter *asked* '())

(sb-int:encapsulate 'sb-bsd-sockets:get-host-by-name 'record
                    (lambda (function name &rest arguments)
                      (push name *asked*)
                      (apply function (if (equalp name *name*) "127.0.0.1" name) arguments)))

(defun as-the-predecessor (url &key ca-path)
  "Dexador, called with the arguments the predecessor gave it."
  (handler-case
      (multiple-value-bind (body status)
          (apply #'dexador:get url :headers '(("user-agent" . "konbini-spike"))
                 :max-redirects 0 :force-binary nil :connect-timeout 2 :read-timeout 2
                 (and ca-path (list :ca-path ca-path)))
        (list :answer status (type-of body)))
    (error (condition) (list :error (type-of condition)))))

(defun in-time (function)
  "What FUNCTION returned, or :NOT-BACK, the seconds and the growth of the peak."
  (sb-ext:gc :full t)
  (let ((peak (reset-peak-memory!))
        (thread (sb-thread:make-thread function)))
    (multiple-value-bind (value seconds)
        (timed (sb-thread:join-thread thread :timeout *patience* :default :not-back))
      (when (sb-thread:thread-alive-p thread)
        (sb-thread:terminate-thread thread)
        (sb-thread:join-thread thread :default nil :timeout 2))
      (list value :seconds (/ (round (* 100 seconds)) 100.0)
                  :peak-grew-kib (- (peak-memory) peak)))))

(defun ending (outcome)
  (if (answer-p outcome)
      (list :answer (answer-status outcome) :octets (answer-octets outcome))
      (list (failure-kind outcome) (failure-message outcome))))

(defun both (label server alone-url hop-url &key ca-file)
  (observe (format nil "~A, Dexador alone" label)
           (in-time (lambda () (as-the-predecessor alone-url :ca-path ca-file))))
  (observe (format nil "~A, the adapter" label)
           (in-time (lambda ()
                      (ending (fetch-one-hop hop-url (server-address server) (server-port server)
                                             :deadline 2 :ca-file ca-file))))))

(observe "systems" (mapcar (lambda (directory) (car (last (pathname-directory directory))))
                           *client-directories*))

(let ((page `((:await-request)
              (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 2") "ok"))))
  (with-server (a (start-scripted-server! page :address "127.0.0.2"))
    (with-server (b (start-scripted-server! page :address "127.0.0.1" :port (server-port a)))
      (let ((url (format nil "http://~A:~D/" *name* (server-port a))))
        (format t "~&~% 1. the address checked (127.0.0.2, server A) is not the one connected to~%")
        (setf *asked* '())
        (observe "Dexador alone" (as-the-predecessor url))
        (observe "it asked the resolver for" *asked*)
        (sleep 0.3)
        (observe "connections at A, at B" (list (server-connections a) (server-connections b)))
        (setf *asked* '())
        (observe "the adapter" (ending (fetch-one-hop url "127.0.0.2" (server-port a) :deadline 2)))
        (observe "it asked the resolver for" *asked*)
        (sleep 0.3)
        (observe "connections at A, at B, in all"
                 (list (server-connections a) (server-connections b)))))))

(format t "~&~% 2. a read timeout of 2 s, and a TLS peer that is silent after the handshake~%")
(let* ((authority (make-authority!))
       (certificate (issue-certificate! authority "localhost"))
       (ca-file (certificate-file authority)))
  (with-server (server (start-tls-server! certificate :mode :silent))
    (let ((url (format nil "https://localhost:~D/" (server-port server))))
      (both "silent over TLS" server url url :ca-file ca-file))))
(with-server (server (start-scripted-server! '((:await-request) (:hold))))
  (let ((url (format nil "http://127.0.0.1:~D/" (server-port server))))
    (both "the same over plain HTTP" server url url)))

(format t "~&~% 3. a body ended by the close of the connection, 5,000 octets~%")
(with-server (server (start-scripted-server!
                      `((:await-request) (:send ,(http-head "HTTP/1.1 200 OK" "Content-Type: text/plain"))
                        (:fill 5000 65))))
  (let ((url (format nil "http://127.0.0.1:~D/" (server-port server))))
    (observe "octets of the body, Dexador alone"
             (handler-case (length (dexador:get url :max-redirects 0))
               (error (condition) (type-of condition))))
    (both "ended by close" server url url)))
(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "Content-Type: text/plain")
                               ,(format nil "~{~A~%~}" '("one" "two" "three"))))))
  (let ((url (format nil "http://127.0.0.1:~D/" (server-port server))))
    (observe "a body of three short lines, Dexador alone"
             (handler-case (dexador:get url :max-redirects 0)
               (error (condition) (type-of condition))))
    (sleep 0.3)
    (observe "connections that took" (server-connections server))))

(format t "~&~% 4. the size: 256 MiB of text, in gzip, for a caller that wants 1 MiB~%")
(let ((bomb (namestring (gzip-zeros-file! "bomb.gz" (* 256 1024 1024)))))
  (with-server (server (start-scripted-server!
                        `((:await-request)
                          (:send ,(http-head "HTTP/1.1 200 OK" "Content-Type: text/plain"
                                             "Content-Encoding: gzip"
                                             (format nil "Content-Length: ~D"
                                                     (with-open-file (stream bomb) (file-length stream)))))
                          (:send-file ,bomb))))
    (let ((url (format nil "http://127.0.0.1:~D/" (server-port server))))
      (both "a bomb" server url url))))
