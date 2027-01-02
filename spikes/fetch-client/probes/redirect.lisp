;;;; Case 8: redirect. The transport returns the 3xx and its Location and makes
;;;; no second request.
;;;;
;;;; The hop sends every connection to the one address it was given, whatever a
;;;; Location names, so a followed redirect would arrive at the FIRST server.
;;;; The verdict therefore counts the first server's requests as well as the
;;;; second server's connections.
;;;;
;;;; SPIKE_BREAK breaks the probe on purpose:
;;;;   follow       turn CURLOPT_FOLLOWLOCATION on after the hop's own options
;;;;   follow-away  the same, with CONNECT_TO taken off and the first URL naming
;;;;                its server, so that the second server is reached; for a client in
;;;;                Lisp, that client alone with following on

(in-package #:fetch-client)

(defparameter *break* (or (uiop:getenv "SPIKE_BREAK") ""))

(defun tweaked-hop (url address port tweak &key (deadline 5))
  "PERFORM-HOP of hop.lisp, with TWEAK called on the handle after the hop's own
options are set."
  (let ((hop (make-hop :limit 1048576))
        (connect-to (slist-of-one (connect-to-entry address port))))
    (unwind-protect
         (let ((handle (easy-init!))
               (*hop* hop))
           (cffi:with-foreign-object (error-buffer :char 256)
             (setf (cffi:mem-aref error-buffer :char 0) 0)
             (unwind-protect
                  (progn
                    (set-transport-options! handle url connect-to error-buffer
                                            :limit 1048576 :deadline deadline
                                            :accept-encoding "gzip, deflate")
                    (funcall tweak handle)
                    (outcome hop handle (perform! handle) error-buffer))
               (easy-cleanup! handle))))
      (slist-free-all! connect-to))))

(defun do-hop (server)
  (let ((url "http://site.test/start")
        (address (server-address server))
        (port (server-port server)))
    (cond ((and (not (curl?)) (string= *break* "follow"))
           (let ((*spoiled* '(:follow)))
             (fetch-one-hop url address port :deadline 5)))
          ((and (not (curl?)) (string= *break* "follow-away"))
           (let ((*spoiled* '(:follow)))
             (funcall 'client-alone (format nil "http://~A:~D/start" address port)
                      :limit 1048576 :deadline 5)))
          ((string= *break* "follow")
           (tweaked-hop url address port
                        (lambda (handle) (set-option! handle :follow-location 1))))
          ((string= *break* "follow-away")
           (tweaked-hop (format nil "http://~A:~D/start" address port) address port
                        (lambda (handle)
                          (set-option! handle :follow-location 1)
                          (set-option! handle :connect-to (cffi:null-pointer)))))
          (t (fetch-one-hop url address port :deadline 5)))))

(defun redirect-steps (status-line &rest headers)
  `((:await-request)
    (:send ,(apply #'http-head status-line "Content-Length: 0" "Connection: close"
                   headers))))

(defun try-redirect (other status-line headers)
  "One hop against a server that answers STATUS-LINE with HEADERS. Returns the
outcome, the first server's request lines and the second server's new
connections."
  (with-server (first-server (start-scripted-server!
                              (apply #'redirect-steps status-line headers)
                              :address "127.0.0.2"))
    (let* ((before (server-connections other))
           (outcome (do-hop first-server)))
      (sleep 0.5)                       ; let the servers log what reached them
      (values outcome
              (server-lines first-server "REQUEST")
              (- (server-connections other) before)))))

(section "the redirect statuses")

(observe "SPIKE_BREAK" *break*)

(with-server (other (start-scripted-server!
                     `((:await-request)
                       (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))
                     :address "127.0.0.3"))
  (let* ((target (format nil "http://127.0.0.3:~D/next" (server-port other)))
         (failed
           (remove nil
                   (mapcar
                    (lambda (status)
                      (section (format nil "status ~D" status))
                      (multiple-value-bind (outcome requests second)
                          (try-redirect other (format nil "HTTP/1.1 ~D Moved" status)
                                        (list (format nil "Location: ~A" target)))
                        (observe-outcome outcome)
                        (observe "first server's requests" (length requests))
                        (observe "first server's first and last request"
                                 (list (first requests) (first (last requests))))
                        (observe "second server's new connections" second)
                        (if (and (answer-p outcome)
                                 (= status (answer-status outcome))
                                 (equal target (answer-header outcome "location"))
                                 (= 1 (length requests))
                                 (zerop second))
                            nil
                            status)))
                    '(301 302 303 307 308)))))
    (section "observations: relative Location, and Refresh")
    (mapc (lambda (case)
            (destructuring-bind (status-line header name) case
              (multiple-value-bind (outcome requests second)
                  (try-redirect other status-line (list header))
                (observe (format nil "~A / ~A" status-line header)
                         (list :status (and (answer-p outcome) (answer-status outcome))
                               :failure (and (failure-p outcome) (failure-kind outcome))
                               name (and (answer-p outcome) (answer-header outcome name))
                               :first-server-requests (length requests)
                               :second-server-connections second)))))
          (list (list "HTTP/1.1 302 Found" "Location: /next" "location")
                (list "HTTP/1.1 302 Found" "Location: next?a=1" "location")
                (list "HTTP/1.1 302 Found"
                      (format nil "Location: //127.0.0.3:~D/next" (server-port other))
                      "location")
                (list "HTTP/1.1 200 OK" (format nil "Refresh: 0; url=~A" target)
                      "refresh")))
    (section "control: the second server does record a connection")
    (let ((before (server-connections other)))
      (fetch-one-hop target "127.0.0.3" (server-port other) :deadline 5)
      (sleep 0.5)
      (let ((recorded (observe "connections recorded for one direct fetch"
                               (- (server-connections other) before))))
        (verdict 8
                 (if (and (null failed) (= 1 recorded)) :pass :fail)
                 (if failed
                     (format nil "not as required for status ~{~D~^, ~}" failed)
                     (format nil "301, 302, 303, 307 and 308 returned with their Location; one request, none to the second server (control recorded ~D)"
                             recorded)))))))
