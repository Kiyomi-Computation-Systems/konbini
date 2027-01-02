;;;; Case 1: the chosen address. The caller's resolver answers A (127.0.0.2) for
;;;; the check; the system resolver would answer B (127.0.0.1). Passes when the
;;;; connection goes to A, the transport reports A, and the system resolver is
;;;; never asked.
;;;;
;;;; "Never asked" is observed, not argued: the probe replaces libcurl's own
;;;; entry for getaddrinfo (slots-common-child.lisp) with a Lisp
;;;; function that records every name libcurl asks about. For the name in
;;;; +B-NAME+ that function also answers B, so there is a name, other than
;;;; `localhost' (which curl answers by itself), that the system resolver
;;;; answers differently. Controls without the forced address show that the
;;;; record and server B both see a lookup when one happens.
;;;;
;;;; The chosen address is an IPv4 one, for http and https, and the IPv6 one ::1,
;;;; written short and in full. A URL with a user name or a password is refused, and
;;;; nothing is sent. A hop whose connection is led astray inside the transport ends
;;;; as :WRONG-ADDRESS before its request is sent, whether it is the address that is
;;;; another or only the port.
;;;;
;;;; For a client in Lisp the same is asked of SB-BSD-SOCKETS:GET-HOST-BY-NAME, the one
;;;; way usocket has to the system resolver, and the transfer that is not forced is the
;;;; client alone, asked for the URL as its manual says.
;;;;
;;;; Breaks, each of which must turn the verdict to fail:
;;;;   SPIKE_BREAK=unforced       transfer without CURLOPT_CONNECT_TO
;;;;   SPIKE_BREAK=wrong-address  give the hop B in place of the checked A
;;;;   SPIKE_BREAK=no-compare     the hop does not compare the address connected to
;;;;                              with the chosen one
;;;;   SPIKE_BREAK=no-port        it compares the address and not the port
;;;;   SPIKE_BREAK=userinfo       curl may take a user name from the URL
;;;;
;;;; Set it inside the container:
;;;;   spikes/fetch-client/env sh -c 'SPIKE_BREAK=unforced PROBE=chosen-address make spike NAME=fetch-client'

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *a* "127.0.0.2")
(defparameter *b* "127.0.0.1")
(defparameter *b-name* "answers-b.test")
(defparameter *break* (or (uiop:getenv "SPIKE_BREAK") ""))

;;; The record of what libcurl asks the system resolver. The function runs on
;;; curl's resolver thread, so the list is global and locked.

(defparameter *asked-label*
  (if (curl?) "libcurl asked getaddrinfo for" "the system resolver was asked for"))
(defvar *asked* '())
(defvar *asked-lock* (sb-thread:make-mutex :name "asked"))
(defvar *real-getaddrinfo* (cffi:foreign-symbol-pointer "getaddrinfo"))

(defun call-getaddrinfo (node service hints result)
  (cffi:foreign-funcall-pointer *real-getaddrinfo* ()
                                :pointer node :pointer service
                                :pointer hints :pointer result :int))

(cffi:defcallback recording-getaddrinfo :int
    ((node :pointer) (service :pointer) (hints :pointer) (result :pointer))
  (let ((name (if (cffi:null-pointer-p node) "" (cffi:foreign-string-to-lisp node))))
    (sb-thread:with-mutex (*asked-lock*)
      (push name *asked*))
    (if (string= name *b-name*)
        (cffi:with-foreign-string (answer *b*)
          (call-getaddrinfo answer service hints result))
        (call-getaddrinfo node service hints result))))

(defun take-asked! ()
  "The names asked since the last call, oldest first."
  (sb-thread:with-mutex (*asked-lock*)
    (prog1 (reverse *asked*)
      (setf *asked* '()))))

(defun names-asked (asked)
  "The entries of ASKED that are names: a numeric address is no lookup."
  (remove-if #'numeric-address-family asked))

(defun record-lisp-resolver! ()
  "The same record for a client in Lisp."
  (sb-int:encapsulate 'sb-bsd-sockets:get-host-by-name 'record
                      (lambda (function name &rest arguments)
                        (sb-thread:with-mutex (*asked-lock*)
                          (push (princ-to-string name) *asked*))
                        (apply function (if (equalp name *b-name*) *b* name) arguments))))

(when (curl?)
  (load (merge-pathnames "probes/slots-common-child.lisp" *spike-directory*)))

;;; The two transfers

(when (string= *break* "no-compare")
  (sb-int:encapsulate 'check-connection! 'break (constantly nil)))
(when (string= *break* "no-port")
  (sb-int:encapsulate 'check-connection! 'break
                      (lambda (function hop address port)
                        (declare (ignore port))
                        (funcall function hop address (hop-port hop)))))
(when (string= *break* "userinfo")
  (setf *tweak* (lambda (handle) (set-option! handle :disallow-userinfo 0))
        *spoiled* '(:userinfo)))

(defun unforced-fetch (url)
  "The transfer with no address given: the client resolves the name."
  (if (curl?)
      (funcall 'unforced-curl-fetch url)
      (funcall 'client-alone url :limit 65536 :deadline 5)))

(defun unforced-curl-fetch (url)
  "The hop's own options, without CURLOPT_CONNECT_TO: curl resolves the name."
  (let ((handle (easy-init!))
        (*hop* (make-hop :limit 65536)))
    (cffi:with-foreign-object (error-buffer :char 256)
      (setf (cffi:mem-aref error-buffer :char 0) 0)
      (unwind-protect
           (progn
             (set-transport-options! handle url (cffi:null-pointer) error-buffer
                                     :limit 65536 :deadline 5)
             (outcome *hop* handle (perform! handle) error-buffer))
        (easy-cleanup! handle)))))

(defun resolve-and-fetch (resolver host url port &key (deadline 5) ca-file)
  "Ask RESOLVER for HOST's address, and fetch URL from what it answered."
  (let ((address (funcall resolver host)))
    (cond ((string= *break* "unforced") (unforced-fetch url))
          (t (fetch-one-hop url (if (string= *break* "wrong-address") *b* address)
                            port :deadline deadline :ca-file ca-file)))))

;;; Servers: A and B on one port number, so that a connection that goes astray
;;; with the right port lands on B.

(defun steps-of (who)
  `((:await-request)
    (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 6" "Connection: close"))
    (:send ,(format nil "from ~A" who))))

(defun connected-to (outcome)
  (etypecase outcome
    (answer (list (answer-address outcome) (answer-port outcome)))
    (failure (list (failure-address outcome) (failure-port outcome)))))

(defun who-answered (outcome)
  (etypecase outcome
    (answer (octets-to-text (answer-body outcome)))
    (failure (list (failure-kind outcome) (failure-message outcome)))))

(defun new-lines (server mark seen)
  (nthcdr seen (server-lines server mark)))

(defun try-shape! (label host url a b &key ca-file (chosen (server-address a)))
  "Fetch URL with a resolver that answers CHOSEN, the address of A, for HOST. True
when the connection went to A and nowhere else and no name was looked up. With a
CA-FILE A is a TLS server, which does not log its connections."
  (let* ((port (server-port a))
         (a-before (server-connections a))
         (b-before (server-connections b))
         (headers-before (length (server-lines a "HEADER")))
         (resolver-calls '()))
    (section label)
    (take-asked!)
    (observe "URL" url)
    (let* ((outcome (resolve-and-fetch (lambda (name) (push name resolver-calls) chosen)
                                       host url port :ca-file ca-file))
           (asked (take-asked!)))
      (unless ca-file
        (wait-until (lambda () (> (server-connections a) a-before)) :timeout 0.3))
      (observe "the chosen address" chosen)
      (observe "the caller's resolver was asked" resolver-calls)
      (observe "the transport reports" (connected-to outcome))
      (observe "answered by" (who-answered outcome))
      (observe "new connections at A, at B"
               (list (- (server-connections a) a-before)
                     (- (server-connections b) b-before)))
      (observe "Host header A saw"
               (find "Host:" (new-lines a "HEADER" headers-before) :test #'search))
      (observe *asked-label* asked)
      (and (answer-p outcome)
           (equal (connected-to outcome) (list (server-address a) port))
           (equal "from A" (who-answered outcome))
           (or ca-file (= 1 (- (server-connections a) a-before)))
           (= b-before (server-connections b))
           (null (names-asked asked))))))

(defun refused-userinfo? (label url a b)
  "True when URL ends as :REFUSED-USERINFO with no connection and no lookup."
  (section label)
  (take-asked!)
  (let* ((before (list (server-connections a) (server-connections b)))
         (outcome (resolve-and-fetch (constantly *a*) "site.test" url (server-port a)))
         (asked (take-asked!)))
    (sleep 0.3)
    (let ((after (list (server-connections a) (server-connections b))))
      (observe "URL" url)
      (observe "ending" (if (answer-p outcome) :answer (who-answered outcome)))
      (observe "new connections at A, at B" (mapcar #'- after before))
      (observe "what A was sent" (find "Authorization" (server-log a) :test #'search))
      (observe *asked-label* asked)
      (and (failure-p outcome)
           (eq :refused-userinfo (failure-kind outcome))
           (equal before after)
           (null asked)))))

(defun astray-noticed? (a b)
  "Choose A and have the transport connect to B, by another entry for CONNECT_TO
than the one the hop made; for a client in Lisp, by other octets for the socket. True
when the hop says so and B was sent no request."
  (section "the transport led astray: A is chosen, CONNECT_TO names B")
  (if (curl?)
      (sb-int:encapsulate 'connect-to-entry 'astray
                          (lambda (function address port)
                            (declare (ignore address))
                            (funcall function *b* port)))
      (sb-int:encapsulate 'address-octets 'astray
                          (lambda (function address)
                            (declare (ignore address))
                            (funcall function *b*))))
  (let* ((before (length (server-lines b "REQUEST")))
         (outcome (unwind-protect (fetch-one-hop "http://site.test/" *a* (server-port a)
                                                 :deadline 5)
                    (sb-int:unencapsulate (if (curl?) 'connect-to-entry 'address-octets) 'astray))))
    (sleep 0.3)
    (let ((requests (- (length (server-lines b "REQUEST")) before)))
      (observe "ending" (who-answered outcome))
      (observe "the transport reports" (connected-to outcome))
      (observe "requests B was sent" requests)
      (and (failure-p outcome)
           (eq :wrong-address (failure-kind outcome))
           (zerop requests)))))

(defun wrong-port-noticed? (a)
  "As ASTRAY-NOTICED?, to the chosen address and the port of another server there."
  (section "the transport led astray: the chosen address, another port")
  (with-server (other (start-scripted-server! (steps-of "another port of A") :address *a*))
    (let* ((name (if (curl?) 'connect-to-entry 'connect-socket!))
           (port (server-port other))
           (outcome
             (progn
               (sb-int:encapsulate name 'astray
                                   (lambda (function &rest arguments)
                                     (apply function (append (butlast arguments) (list port)))))
               (unwind-protect (fetch-one-hop "http://site.test/" *a* (server-port a) :deadline 5)
                 (sb-int:unencapsulate name 'astray)))))
      (sleep 0.3)
      (observe "ending" (who-answered outcome))
      (observe "the transport reports" (connected-to outcome))
      (observe "connections there" (server-connections other))
      (observe "requests it was sent" (length (server-lines other "REQUEST")))
      (and (failure-p outcome)
           (eq :wrong-address (failure-kind outcome))
           (= 1 (server-connections other))
           (null (server-lines other "REQUEST"))))))

(defun tls-shapes ()
  "An https URL, served on A by a TLS server, with a listener on B at the same port."
  (let* ((authority (make-authority!))
         (certificate (issue-certificate! authority "site.test")))
    (write-octets-file! "page" (http-head "HTTP/1.1 200 OK" "Content-Length: 6") "from A")
    (with-server (a (start-tls-server! certificate :mode :files :address *a*
                                                   :directory (scratch-directory)))
      (with-server (b (start-scripted-server! (steps-of "B") :address *b*
                                                             :port (server-port a)))
        (list (cons "https" (try-shape! "https" "site.test"
                                        (format nil "https://site.test:~D/page" (server-port a))
                                        a b :ca-file (certificate-file authority))))))))

(defun ipv6-shapes ()
  "A name whose chosen address is ::1, with B on the same port."
  (with-server (a (start-scripted-server! (steps-of "A") :address "::1"))
    (with-server (b (start-scripted-server! (steps-of "B") :address *b* :port (server-port a)))
      (let ((url (format nil "http://~A:~D/" *b-name* (server-port a))))
        (list (cons "the chosen address is ::1"
                    (try-shape! "the chosen address is ::1" *b-name* url a b))
              (cons "the same address written in full"
                    (try-shape! "the same address written in full, 0:0:0:0:0:0:0:1"
                                *b-name* url a b :chosen "0:0:0:0:0:0:0:1")))))))

(defun control! (host a b)
  "The same name with nothing forced. True when it reaches B."
  (section (format nil "control, nothing forced: ~A" host))
  (take-asked!)
  (let* ((b-before (server-connections b))
         (outcome (unforced-fetch (format nil "http://~A:~D/" host (server-port a))))
         (asked (take-asked!)))
    (observe "answered by" (who-answered outcome))
    (observe "the transport reports" (connected-to outcome))
    (observe *asked-label* asked)
    (observe "new connections at B" (- (server-connections b) b-before))
    (values (equal "from B" (who-answered outcome)) asked)))

(observe "SPIKE_BREAK" *break*)
(if (curl?)
    (observe "getaddrinfo slots of libcurl now recorded"
             (funcall 'hook-symbol! "libcurl" "getaddrinfo" (cffi:callback recording-getaddrinfo)))
    (record-lisp-resolver!))

(section "what this process's system resolver says")
(dolist (name (list "site.test" "localhost"))
  (observe name
           (handler-case (coerce (sb-bsd-sockets:host-ent-address
                                  (sb-bsd-sockets:get-host-by-name name))
                                 'list)
             (sb-bsd-sockets:name-service-error (condition)
               (princ-to-string condition)))))

(with-server (a (start-scripted-server! (steps-of "A") :address *a*))
  (with-server (b (start-scripted-server! (steps-of "B") :address *b* :port (server-port a)))
    (let* ((port (server-port a))
           (url (lambda (host &optional (url-port port))
                  (format nil "http://~A:~D/" host url-port)))
           (controls
             (multiple-value-bind (reached-b? asked) (control! *b-name* a b)
               (multiple-value-bind (localhost-reached-b?) (control! "localhost" a b)
                 (and reached-b? localhost-reached-b?
                      (member *b-name* asked :test #'string=)))))
           (shapes
             (list
              (list "a .test name nothing can answer" "site.test" (funcall url "site.test"))
              (list "a name the system resolver answers B" *b-name* (funcall url *b-name*))
              (list "localhost" "localhost" (funcall url "localhost"))
              (list "trailing dot" "site.test" (funcall url "site.test."))
              (list "trailing dot on localhost" "localhost" (funcall url "localhost."))
              (list "upper case" *b-name* (funcall url (string-upcase *b-name*)))
              (list "no port in the URL" *b-name* (format nil "http://~A/" *b-name*))
              (list "another port in the URL" *b-name* (funcall url *b-name* 1))
              (list "IPv6 literal" "::1" (funcall url "[::1]"))
              (list "numeric address B in the URL" *b* (funcall url *b*))
              (list "numeric address B as one number" *b* (funcall url "2130706433"))))
           (results (append (mapcar (lambda (shape)
                                      (destructuring-bind (label host address) shape
                                        (cons label (try-shape! label host address a b))))
                                    shapes)
                            (tls-shapes)
                            (ipv6-shapes)))
           (failed (mapcar #'car (remove-if #'cdr results)))
           (refused? (every #'identity
                            (list (refused-userinfo? "userinfo that looks like a host"
                                                     (format nil "http://site.test@localhost:~D/" port)
                                                     a b)
                                  (refused-userinfo? "a user name and a password"
                                                     (format nil "http://user:secret@site.test:~D/" port)
                                                     a b))))
           (noticed? (astray-noticed? a b))
           (port-noticed? (wrong-port-noticed? a)))
      (verdict 1
               (if (and controls refused? noticed? port-noticed? (null failed)) :pass :fail)
               (format nil "~D of ~D URL shapes, https and a chosen ::1 among them, reached only the chosen address with no name looked up~
                            ~@[; failed: ~{~A~^, ~}~]; URLs with userinfo ~:[NOT refused~;refused, nothing sent~]; ~
                            a connection led astray ~:[NOT noticed~;ended before the request~], ~
                            to another port ~:[NOT noticed~;too~]; controls without a forced address ~
                            ~:[DID NOT reach~;reached~] B"
                       (- (length results) (length failed)) (length results)
                       failed refused? noticed? port-noticed? controls)))))

;;; Not part of the verdict

(section "not part of the verdict: addresses the transport takes as it is given them")
(with-server (a (start-scripted-server! (steps-of "A") :address *b*))
  (mapc (lambda (address)
          (let ((outcome (fetch-one-hop "http://site.test/" address (server-port a) :deadline 5)))
            (observe (format nil "chosen ~A, a server on 127.0.0.1" address)
                     (list (who-answered outcome) :reported (connected-to outcome)))))
        '("::ffff:127.0.0.1" "0.0.0.0")))
(observe "what this shows" "two more ways to write this machine: which addresses are permitted is for the caller to decide, on the octets of the address")

(section "not part of the verdict: what is reported when no connection was made")
(let* ((authority (make-authority!))
       (certificate (issue-certificate! authority "other.test")))
  (with-server (server (start-tls-server! certificate :address *a*))
    (let ((outcome (fetch-one-hop "https://site.test/" *a* (server-port server)
                                  :deadline 5 :ca-file (certificate-file authority))))
      (observe "a certificate for another name"
               (list (failure-kind outcome) :reported (connected-to outcome)))))
  (let ((outcome (fetch-one-hop "http://site.test/" *a* 1 :deadline 5)))
    (observe "a port where nothing listens"
             (list (failure-kind outcome) :reported (connected-to outcome)))))

(section "not part of the verdict: a resolver that never returns")
(let* ((never (sb-thread:make-semaphore))
       (thread (sb-thread:make-thread
                (lambda ()
                  (resolve-and-fetch (lambda (name)
                                       (declare (ignore name))
                                       (sb-thread:wait-on-semaphore never)
                                       *a*)
                                     "site.test" "http://site.test/" 9 :deadline 1)))))
  (observe "hop deadline, seconds" 1)
  (observe "after 3 seconds the call has"
           (sb-thread:join-thread thread :timeout 3 :default :not-returned))
  (observe "its thread is alive" (sb-thread:thread-alive-p thread))
  (observe "what this shows" "the hop's deadline starts in the hop; nothing here bounds the resolver")
  (sb-thread:terminate-thread thread)
  (sb-thread:join-thread thread :default nil))
