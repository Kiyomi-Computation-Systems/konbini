;;;; Case 10: proxy variables. http_proxy, https_proxy, HTTP_PROXY,
;;;; HTTPS_PROXY, ALL_PROXY, all_proxy and NO_PROXY are set in this process's
;;;; environment, before curl is initialized and again before each hop. Passes
;;;; when every hop goes to the chosen address and the "proxy" sees nothing,
;;;; for http and for https.
;;;;
;;;; The binding initializes curl at the first hop, so the probe only has to set the
;;;; variables before it.
;;;;
;;;; A client in Lisp was loaded before this probe began. So its own default is set to
;;;; the proxy as well, which is what Dexador makes of the variables when it is loaded
;;;; after them. lisp-environment.lisp starts a process with them set.
;;;;
;;;; For those clients the verdict cannot tell whether :PROXY NIL does anything: the
;;;; adapter has made the connection, and the client does not connect. That probe shows
;;;; what each does alone.
;;;;
;;;; SPIKE_BREAK=no-proxy-options sets CURLOPT_PROXY and CURLOPT_NOPROXY back to
;;;; NULL after the hop's own options, which is the hop without them: curl then
;;;; reads the environment.

(in-package #:fetch-client)

(defparameter *break* (or (uiop:getenv "SPIKE_BREAK") ""))

(defun tweaked-hop (url address port tweak &key (deadline 5) ca-file)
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
                                            :accept-encoding "gzip, deflate"
                                            :ca-file ca-file)
                    (funcall tweak handle)
                    (outcome hop handle (perform! handle) error-buffer))
               (easy-cleanup! handle))))
      (slist-free-all! connect-to))))

(defun set-proxy-variables! (proxy)
  (mapc (lambda (name) (sb-posix:setenv name proxy 1))
        '("http_proxy" "https_proxy" "HTTP_PROXY" "HTTPS_PROXY" "ALL_PROXY" "all_proxy"))
  (mapc (lambda (name) (sb-posix:setenv name "unrelated.invalid" 1))
        '("NO_PROXY" "no_proxy")))

(defun do-hop (url address port proxy &key ca-file)
  (set-proxy-variables! proxy)
  (unless (curl?)
    (funcall 'use-proxy! proxy))
  (cond ((string/= *break* "no-proxy-options")
         (fetch-one-hop url address port :deadline 5 :ca-file ca-file :trace? t))
        ((curl?)
         (tweaked-hop url address port
                      (lambda (handle)
                        (set-option! handle :proxy nil)
                        (set-option! handle :no-proxy nil))
                      :ca-file ca-file))
        (t (let ((*spoiled* '(:proxy)))
             (funcall 'client-alone url :limit 1000 :deadline 5 :ca-file ca-file)))))

(defun try-hop (label url address port recorder proxy &key ca-file)
  "One hop with the variables set. True when it reached ADDRESS and PORT without
the recording proxy."
  (section label)
  (let* ((before (server-connections recorder))
         (outcome (do-hop url address port proxy :ca-file ca-file)))
    (sleep 0.5)                         ; let the recorder log what reached it
    (observe-outcome outcome)
    (let ((connections (observe "connections to the proxy"
                                (- (server-connections recorder) before))))
      (observe "the proxy's requests so far" (server-lines recorder "REQUEST"))
      (and (answer-p outcome)
           (= 200 (answer-status outcome))
           (equal address (answer-address outcome))
           (eql port (answer-port outcome))
           ;; :UNKNOWN from a curl older than 8.7.0: the proxy's own count
           ;; of connections, below, is then the evidence alone.
           (member (answer-used-proxy? outcome) (quote (nil :unknown)))
           (zerop connections)))))

(section "the environment")
(observe "SPIKE_BREAK" *break*)

(with-server (recorder (start-scripted-server!
                        `((:await-request)
                          (:send ,(http-head "HTTP/1.1 502 Bad Gateway"
                                             "Content-Length: 0"
                                             "Connection: close")))
                        :address "127.0.0.4"))
  (let ((proxy (format nil "http://127.0.0.4:~D" (server-port recorder))))
    (set-proxy-variables! proxy)
    (when (curl?)
      (observe "curl is initialized already" *global-ready?*))
    (observe "C getenv before the hops"
             (mapcar (lambda (name)
                       (list name (cffi:foreign-funcall "getenv" :string name :string)))
                     '("http_proxy" "https_proxy" "HTTP_PROXY" "HTTPS_PROXY"
                       "ALL_PROXY" "all_proxy" "NO_PROXY" "no_proxy")))
    (let ((http?
            (with-server (server (start-scripted-server!
                                  `((:await-request)
                                    (:send ,(http-head "HTTP/1.1 200 OK"
                                                       "Content-Length: 6"))
                                    (:send "direct"))
                                  :address "127.0.0.2"))
              (try-hop "http" "http://site.test/feed"
                       (server-address server) (server-port server) recorder proxy)))
          (https?
            (let* ((authority (make-authority!))
                   (certificate (issue-certificate! authority "site.test")))
              (with-server (server (start-tls-server! certificate :mode :www
                                                                  :address "127.0.0.2"))
                (try-hop "https" "https://site.test/feed"
                         (server-address server) (server-port server) recorder proxy
                         :ca-file (certificate-file authority))))))
      (section "control: the proxy does record a connection")
      (let ((before (server-connections recorder)))
        (fetch-one-hop "http://site.test/control"
                       (server-address recorder) (server-port recorder) :deadline 5)
        (sleep 0.5)
        (let ((recorded (observe "connections recorded for one direct fetch"
                                 (- (server-connections recorder) before))))
          (verdict 10
                   (if (and http? https? (= 1 recorded)) :pass :fail)
                   (format nil "http ~:[FAILED: used or reached the proxy, or no answer from the chosen address~;went to the chosen address, proxy untouched~]; https ~:[FAILED: the same~;went to the chosen address, proxy untouched~]"
                           http? https?)))))))
