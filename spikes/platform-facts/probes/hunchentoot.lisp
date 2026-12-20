;;;; Hunchentoot 1.3.1 through Clack, built with :hunchentoot-no-ssl: the
;;;; thread and accept limits, persistent connections off, and the read and
;;;; write timeouts (ADR 0015, "HTTP server").

(load (merge-pathnames "http.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(in-package #:platform-facts)

(section (format nil "Hunchentoot through Clack (~A)" (machine)))
(observe "hunchentoot version" (asdf:component-version (asdf:find-system "hunchentoot")))
(observe ":hunchentoot-no-ssl in *features*" (and (member :hunchentoot-no-ssl *features*) t))
(defparameter *ssl-loaded?*
  (or (find-package "CL+SSL")
      (find "cl+ssl" (asdf:already-loaded-systems) :test #'string=)))
(observe "cl+ssl package or system loaded" *ssl-loaded?*)
(observe "foreign libraries loaded"
         (mapcar #'sb-alien::shared-object-namestring sb-alien::*shared-objects*))
(verdict "hunchentoot: builds and serves without OpenSSL under :hunchentoot-no-ssl"
         (if *ssl-loaded?* :refuted :confirmed))

(section "Library defaults (ADR 0015 says 100 threads, 120 accepts, 20 seconds)")
(let ((taskmaster (make-instance 'hunchentoot:one-thread-per-connection-taskmaster)))
  (observe "default max-thread-count" (hunchentoot:taskmaster-max-thread-count taskmaster))
  (observe "default max-accept-count" (hunchentoot:taskmaster-max-accept-count taskmaster)))
(observe "*default-connection-timeout*" hunchentoot:*default-connection-timeout*)
(observe "Clack's default address"
         (second (member 'clack.handler.hunchentoot::address
                         (sb-introspect:function-lambda-list #'clack.handler.hunchentoot:run)
                         :key (lambda (item) (if (consp item) (first item) item)))))

(section "Thread limit 4, accept limit 6: ten requests of 2 seconds at once")
(reset-counters!)
(defparameter *port* (free-port))
(defparameter *server* (start-server *port* :max-thread-count 4 :max-accept-count 6
                                            :persistent-connections-p nil))
(defun hunchentoot-threads ()
  (count-if (lambda (thread) (search "hunchentoot-worker" (sb-thread:thread-name thread)))
            (sb-thread:list-all-threads)))
(defparameter *threads-seen* 0)
(defparameter *replies*
  (let ((threads (mapcar (lambda (index)
                           (sleep 0.05)   ; arrive in a known order
                           (spawn (format nil "client ~D" index)
                                  (lambda ()
                                    (multiple-value-bind (reply seconds)
                                        (exchange *port* (get-request "/slow/2"))
                                      (list index (status-line reply) (round seconds 0.1)
                                            reply)))))
                         '(1 2 3 4 5 6 7 8 9 10))))
    (sleep 0.5)
    (setf *threads-seen* (hunchentoot-threads))
    (mapcar #'sb-thread:join-thread threads)))
(observe "Hunchentoot worker threads alive half a second in" *threads-seen*)
(dolist (reply *replies*)
  (observe (format nil "request ~D (status, tenths of a second)" (first reply))
           (list (second reply) (third reply))))
(observe "most handlers running at once" *most-running*)
(observe "handlers completed" (first *completed*))
(defparameter *refused* (find-if (lambda (reply) (search "503" (second reply))) *replies*))
(observe "a refused request's full reply" (and *refused* (fourth *refused*)))
(defun statuses (code) (count-if (lambda (reply) (search code (second reply))) *replies*))
(verdict "hunchentoot: no more than max-thread-count handlers run at once"
         (if (= *most-running* 4) :confirmed :refuted))
(verdict "hunchentoot: a connection over the thread limit and under the accept limit waits and is served"
         (if (> (statuses "200") 4) :confirmed :refuted)
         (format nil "~D of 10 answered 200, the last after two handler times" (statuses "200")))
(verdict "hunchentoot: an accept limit of N lets N connections be open at once"
         (if (= (statuses "200") 6) :confirmed :refuted)
         (format nil "limit 6 admitted ~D: the test is accept-count >= limit after counting the new connection, so N-1 are admitted and N-1-threads wait" (statuses "200")))
(verdict "hunchentoot: a waiting connection holds no thread"
         (if (<= *threads-seen* 4) :confirmed :refuted)
         (format nil "~D worker threads for 4 running handlers: every accepted connection gets a thread before the limits are tested" *threads-seen*))
(verdict "hunchentoot: a connection beyond the accept limit gets a bare 503, not a Problem body"
         (if (and *refused* (not (search "application/problem" (fourth *refused*))))
             :confirmed :refuted)
         (format nil "~D of 10 answered 503, at once, with an HTML body" (statuses "503")))
(clack:stop *server*)

(section "Clack without both limits: which taskmaster limits apply?")
;;; Clack's handler builds its own taskmaster only when both are given.
(observe "the handler's condition for passing limits"
         "(when (and max-thread-count max-accept-count) ...) in clack/src/handler/hunchentoot.lisp")

(section "Persistent connections: two requests on one connection")
(defun two-requests-on-one-connection (persistent?)
  (let* ((port (free-port))
         (server (start-server port :max-thread-count 4 :max-accept-count 6
                                    :persistent-connections-p persistent?))
         (text (concatenate 'string
                            (get-request "/slow/0" "Connection: keep-alive")
                            (get-request "/slow/0" "Connection: close")))
         (reply (exchange port text)))
    (clack:stop server)
    (list :responses (count-occurrences "HTTP/1.1 200" reply)
          :connection-close-headers (count-occurrences "Connection: Close" reply)
          :first-reply-headers
          (subseq reply 0 (search (crlf "") reply)))))
(defparameter *persistent-on* (observe "persistent on (the default)" (two-requests-on-one-connection t)))
(defparameter *persistent-off* (observe "persistent off" (two-requests-on-one-connection nil)))
(verdict "hunchentoot: with :persistent-connections-p nil a second request on the connection is not served"
         (if (and (= 1 (getf *persistent-off* :responses)) (= 2 (getf *persistent-on* :responses)))
             :confirmed :refuted)
         "Clack passes the option through; with it on, both requests are served")

(section "Connection timeout")
;;; Clack's handler has no argument for the acceptor's timeouts. The
;;; acceptor takes them from *default-connection-timeout* when it is made.
(defun silent-connection-seconds (port)
  (nth-value 1 (exchange port "")))
(defparameter *port-default* (free-port))
(setf hunchentoot:*default-connection-timeout* 2)
(defparameter *server-2s* (start-server *port-default* :max-thread-count 4 :max-accept-count 6
                                                       :persistent-connections-p nil))
(defparameter *silent-seconds*
  (observe "a connection that sends nothing is closed after (seconds), timeout set to 2"
           (silent-connection-seconds *port-default*)))
(verdict "hunchentoot: a silent connection is closed at the connection timeout"
         (if (< 1.8 *silent-seconds* 3.0) :confirmed :refuted)
         "set through hunchentoot:*default-connection-timeout* before clackup; Clack has no argument")
(defparameter *drip*
  (multiple-value-list
   (let ((request (get-request "/slow/0")))
     (exchange *port-default* ""
               :before-read (lambda (stream)
                              ;; One piece every 1.5 seconds, four pieces: 4.5 s in all.
                              (dolist (piece (list (subseq request 0 5) (subseq request 5 10)
                                                   (subseq request 10 15) (subseq request 15)))
                                (sleep 1.5)
                                (write-string piece stream)
                                (finish-output stream)))))))
(observe "a request sent in four pieces 1.5 s apart (status, seconds)"
         (list (status-line (first *drip*)) (second *drip*)))
(verdict "hunchentoot: the timeout bounds one wait for bytes, not the whole request"
         (if (and (search "200" (status-line (first *drip*))) (> (second *drip*) 4))
             :confirmed :refuted))
(clack:stop *server-2s*)

(section "Unequal read and write timeouts")
;;; In a child process: see unequal-timeouts-child.lisp.
(defparameter *unequal-port* (free-port))
(defparameter *child*
  (uiop:launch-program
   (list (namestring (merge-pathnames "../../../scripts/sbcl-sealed.sh" (probe-directory)))
         "--non-interactive" "--load"
         (namestring (merge-pathnames "unequal-timeouts-child.lisp" (probe-directory))))
   :output :stream :error-output :output :input nil
   :environment (cons (format nil "PROBE_PORT=~D" *unequal-port*) (sb-ext:posix-environ))))
(observe "child listening" (wait-until (lambda () (listening? *unequal-port*)) :timeout 60))
;;; LISTENING? was itself the first connection.
(defparameter *unequal-reply* (multiple-value-list (exchange *unequal-port* (get-request "/"))))
(observe "a request to it (status, seconds)"
         (list (status-line (first *unequal-reply*)) (second *unequal-reply*)))
(defparameter *child-output*
  (let ((lines (uiop:slurp-stream-lines (uiop:process-info-output *child*))))
    (remove-if (lambda (line) (or (uiop:string-prefix-p ";" line) (string= line ""))) lines)))
(defparameter *child-status* (uiop:wait-process *child*))
(observe "child output, first 12 lines" (subseq *child-output* 0 (min 12 (length *child-output*))))
(observe "child exit status" *child-status*)
(defparameter *refused-unequal?*
  (find-if (lambda (line) (search "must be equal" line)) *child-output*))
(verdict "hunchentoot: unequal read and write timeouts are refused on SBCL"
         (if *refused-unequal?* :confirmed :refuted)
         "not when the acceptor starts: on the first connection, in the listener thread")
(verdict "hunchentoot: the refusal is a handled error"
         (if (and *refused-unequal?* (zerop *child-status*)) :confirmed :refuted)
         (format nil "the error is unhandled in the listener thread; with the debugger disabled the process exited ~D" *child-status*))

(finish)
