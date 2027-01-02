;;;; Case 1 with Drakma, as a comparison with libcurl: can the caller choose the
;;;; address while the URL keeps its name? It prints no verdict line: cases are
;;;; decided by the libcurl probes.
;;;;
;;;; SPIKE_BREAK=no-real-host leaves :REAL-HOST out: the name is then looked up
;;;; and the last line must say fail.

(in-package #:fetch-client)
(load (merge-pathnames "probes/drakma-common-child.lisp" *spike-directory*))

(observe-versions)

(defparameter *chosen* "127.0.0.2")

(defun url-of (host server)
  (format nil "http://~A:~D/feed" host (server-port server)))

(defun peer-of-stream (stream)
  "Where the socket under a stream that Drakma returned is connected to, dug
out through the layers Drakma wrapped it in. No documented operation does it."
  (let* ((inner (chunga:chunked-stream-stream (flexi-streams:flexi-stream-stream stream)))
         (socket (make-instance 'sb-bsd-sockets:inet-socket
                                :type :stream :protocol :tcp
                                :descriptor (sb-sys:fd-stream-fd inner))))
    ;; The descriptor is the stream's, which closes it.
    (sb-ext:cancel-finalization socket)
    (multiple-value-bind (address port) (sb-bsd-sockets:socket-peername socket)
      (format nil "~A:~D" (dotted address) port))))

(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 5") "hello"))
                      :address *chosen*))
  (let ((forced (if (eq :no-real-host (break-switch)) nil *chosen*))
        (here (format nil "~A:~D" *chosen* (server-port server))))
    (flet ((try (label function &rest arguments)
             (let* ((before (server-connections server))
                    (outcome (observe label (apply function arguments))))
               (observe "  the resolver was asked" (reverse *resolver-asked*))
               (observe "  connections that reached the server"
                        (- (server-connections server) before))
               (list outcome (names-asked)))))
      (section "controls: no address is forced")
      (let ((name-control (try "site.test" #'get-real-host (url-of "site.test" server) nil))
            (local-control (try "localhost (served on 127.0.0.2 only)" #'get-real-host
                                (url-of "localhost" server) nil)))
        (section "way A: :real-host, the address as text")
        (let ((a-name (try "site.test" #'get-real-host (url-of "site.test" server) forced))
              (a-local (try "localhost" #'get-real-host (url-of "localhost" server) forced)))
          (observe "what http-request returns about the address (:uri is all)"
                   (getf (first a-name) :uri))
          (section "way A with :want-stream t, and the socket dug out of the stream")
          (setf *resolver-asked* '())
          (observe "connected to, by getpeername"
                   (outcome-of
                     (let ((stream (drakma:http-request (url-of "site.test" server)
                                                        :redirect nil :want-stream t
                                                        :user-agent *user-agent*
                                                        :real-host forced)))
                       (unwind-protect (peer-of-stream stream)
                         (close stream)))))
          (section "way B: :stream, a socket the caller connected")
          (let ((b-name (try "site.test" #'get-own-stream (url-of "site.test" server)
                             *chosen* (server-port server)))
                (b-local (try "localhost" #'get-own-stream (url-of "localhost" server)
                              *chosen* (server-port server))))
            (section "way A when *no-proxy-domains* holds the URL's host")
            (let* ((drakma:*no-proxy-domains* '("site.test"))
                   (dropped (try "site.test" #'get-real-host
                                 (url-of "site.test" server) *chosen*)))
              (observe ":real-host was silently ignored" (and (second dropped) t)))
            (section "the server's log")
            (observe "Host headers received" (server-lines server "HEADER"))
            (section "a refused connection, with :connection-timeout 3")
            ;; Nothing listens on this port of 127.0.0.1: the kernel refuses at once.
            (multiple-value-bind (outcome seconds)
                (timed (get-real-host (url-of "localhost" server) "127.0.0.1"
                                      :connection-timeout 3))
              (observe "outcome" outcome)
              (observe "seconds until Drakma said so" (format nil "~,3F" seconds)))
            (section "can the resolver be given?")
            (observe "special variables of usocket that name a resolver or a host"
                     (remove-if-not #'boundp
                                    (append (apropos-list "RESOLV" :usocket)
                                            (apropos-list "HOST" :usocket))))
            (section "conclusion")
            (conclude
             1
             (list
              (cons "the controls do not show a lookup of the name"
                    (and (second name-control) (second local-control)
                         (not (ok? (first name-control))) (not (ok? (first local-control)))))
              (cons "way A did not reach the chosen address"
                    (and (ok? (first a-name)) (ok? (first a-local))))
              (cons "way A asked the resolver for a name"
                    (not (or (second a-name) (second a-local))))
              (cons "way B did not reach the chosen address"
                    (and (ok? (first b-name)) (ok? (first b-local))))
              (cons "way B asked the resolver for a name"
                    (not (or (second b-name) (second b-local))))
              (cons "way B did not report the address"
                    (equal here (getf (first b-name) :connected-to))))
             "; but only way B reports the address, and there the caller connects, not Drakma")))))))
