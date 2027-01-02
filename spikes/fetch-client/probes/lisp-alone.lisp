;;;; A client written in Lisp, alone: what it does with its own mechanisms, asked as its
;;;; manual says, with none of the adapter (CLIENT-ALONE). No verdicts: COMPARISON.org
;;;; takes from here which rules a client keeps by itself.
;;;;
;;;; A call that is not back in time is left in its thread, and the line says so.

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *patience* 12 "Seconds to wait for a call, whose own limit is 2.")

(defun alone (url server &rest options)
  (let ((thread (sb-thread:make-thread
                 (lambda ()
                   (apply 'client-alone url :address (server-address server)
                          :port (server-port server)
                          (append options (list :limit 1048576 :deadline 2
                                                :accept-encoding "gzip, deflate")))))))
    (multiple-value-bind (outcome seconds)
        (timed (sb-thread:join-thread thread :timeout *patience* :default :not-back))
      (when (sb-thread:thread-alive-p thread)
        (sb-thread:terminate-thread thread)
        (sb-thread:join-thread thread :default nil :timeout 2))
      (values outcome seconds))))

(defun short (text) (subseq text 0 (min 150 (length text))))

(defun try-alone (label url server &rest options)
  (sb-ext:gc :full t)
  (let ((before (reset-peak-memory!)))
    (multiple-value-bind (outcome seconds) (apply #'alone url server options)
      (observe label
               (append
                (etypecase outcome
                  (answer (list :answer (answer-status outcome) :octets (answer-octets outcome)))
                  (failure (list (failure-kind outcome) (and (failure-message outcome)
                                                             (short (failure-message outcome)))
                                 :octets (failure-octets outcome)))
                  (symbol (list outcome)))
                (list :seconds (/ (round (* 100 seconds)) 100.0)
                      :peak-grew-kib (- (peak-memory) before))))
      outcome)))

(defun local-url (server &optional (scheme "http"))
  "Dexador can only go where the URL says; Drakma is given the address too."
  (format nil "~A://~A:~D/" scheme (server-address server) (server-port server)))

(defun named-url (server scheme)
  "A name that resolves here, for a certificate: localhost."
  (format nil "~A://localhost:~D/" scheme (server-port server)))

(defmacro try-steps (label &rest steps)
  `(with-server (server (start-scripted-server! (list ,@steps)))
     (try-alone ,label (local-url server) server)))

(section "what it is")
(observe "client" *client*)
(observe "from" (mapcar (lambda (directory) (car (last (pathname-directory directory))))
                        *client-directories*))

(section "case 1: the address")
(with-server (server (start-scripted-server!
                      `((:await-request) (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))
                      :address "127.0.0.2"))
  (try-alone "a name no resolver knows, the address given apart, limit 2 s"
             (format nil "http://site.test:~D/" (server-port server)) server)
  (observe "connections at the address" (server-connections server)))

(let* ((authority (make-authority!))
       (good (issue-certificate! authority "localhost"))
       (other (issue-certificate! authority "other.test"))
       (ca-file (certificate-file authority)))
  (section "case 2: the certificate")
  (flet ((try-certificate (label certificate)
           (with-server (server (start-tls-server! certificate :mode :www))
             (try-alone label (named-url server "https") server :ca-file ca-file))))
    (try-certificate "a certificate for the name" good)
    (try-certificate "a certificate for another name" other))
  (section "case 3: silent after the handshake, its own limit 2 s")
  (with-server (server (start-tls-server! good :mode :silent))
    (try-alone "silent TLS peer" (named-url server "https") server :ca-file ca-file))
  ;; Last: it replaces the file of the good certificate, which has the same name.
  (section "case 2 again: a certificate that nobody trusted signed")
  (with-server (server (start-tls-server! (issue-certificate! (make-authority! "stranger")
                                                              "localhost")
                                          :mode :www))
    (try-alone "the right name, another authority" (named-url server "https") server
               :ca-file ca-file)))

(section "case 4: silent or dripping, its own limit 2 s")
(try-steps "silent after accept" '(:hold))
(try-steps "a head that drips, one octet in 0.5 s" '(:await-request)
           `(:send "HTTP/1.1 200 OK") '(:repeat 60 (:send "x") (:pause 0.5)))
(try-steps "a body that drips, one octet in 0.5 s" '(:await-request)
           `(:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 60"))
           '(:repeat 60 (:send "x") (:pause 0.5)))

(section "case 5: a body ended by close")
(try-steps "200,000 octets" '(:await-request) `(:send ,(http-head "HTTP/1.1 200 OK")) '(:fill 200000 65))

(section "case 6: a bomb of 1 GiB in gzip, read in pieces of 16 KiB to 1 MiB")
(let ((bomb (namestring (gzip-zeros-file! "bomb.gz" (* 1024 1024 1024)))))
  (try-steps "Content-Encoding: gzip" '(:await-request)
             `(:send ,(http-head "HTTP/1.1 200 OK" "Content-Encoding: gzip")) `(:send-file ,bomb))
  (try-steps "a coding not asked for" '(:await-request)
             `(:send ,(http-head "HTTP/1.1 200 OK" "Content-Encoding: br" "Content-Length: 2")) '(:send "xx")))

(section "case 7: past the limit, read in the same pieces")
(try-steps "64 MiB with a Content-Length" '(:await-request)
           `(:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 67108864")) '(:fill 67108864 65))
(try-steps "Content-Length 10, connection kept open" '(:await-request)
           `(:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 10") "0123456789") '(:hold))
(try-steps "Content-Length 1000, ten sent" '(:await-request)
           `(:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 1000") "0123456789"))
(try-steps "a chunk that says 400 MB" '(:await-request)
           `(:send ,(http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
                   ,(format nil "17D78400~C~C" #\Return #\Newline)))
(try-steps "a head without end, 64 MB" '(:await-request)
           `(:send ,(format nil "HTTP/1.1 200 OK~C~CX: " #\Return #\Newline)) '(:fill 64000000 97))

(section "case 8: a redirect")
(try-steps "302 to a name" '(:await-request)
           `(:send ,(http-head "HTTP/1.1 302 Found" "Location: http://other.test/" "Content-Length: 0")))

(section "case 9: schemes")
(with-server (server (start-scripted-server! '((:send "220 hello"))))
  (dolist (scheme '("file" "ftp" "gopher" "dict"))
    (try-alone scheme (local-url server scheme) server))
  (observe "connections" (server-connections server)))

(section "userinfo")
(with-server (server (start-scripted-server!
                      `((:await-request) (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))))
  (try-alone "user:word@" (format nil "http://user:word@127.0.0.1:~D/" (server-port server)) server)
  (observe "what was sent" (remove-if-not (lambda (line) (or (search "Host" line) (search "Auth" line)))
                                          (server-log server))))

(section "interim responses")
(try-steps "103, then 200" '(:await-request)
           `(:send ,(http-head "HTTP/1.1 103 Early Hints" "Link: </a>"))
           `(:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 2") "ok"))

(section "header fields")
(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "X-Nobody-Knows: 1" "Set-Cookie: a=1"
                                           "Set-Cookie: b=2" "Content-Length: 0")))))
  (let ((outcome (alone (local-url server) server)))
    (observe "as the client gives them"
             (if (answer-p outcome) (answer-headers outcome) outcome))))
