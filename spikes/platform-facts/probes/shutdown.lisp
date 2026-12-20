;;;; Shutdown: what Clack's stop does to a request in flight, what SBCL does
;;;; with SIGTERM, and whether ADR 0007's bounded drain can be built on them.

(load (merge-pathnames "http.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(in-package #:platform-facts)

(section (format nil "Shutdown (~A)" (machine)))

(defun ok? (status) (and (stringp status) (search "200" status) t))

(defun request-in-background (port path)
  (spawn "client" (lambda ()
                    (multiple-value-bind (reply seconds) (exchange port (get-request path))
                      (list (status-line reply) (/ (round seconds 0.1) 10.0))))))

(section "clack:stop with a 3-second request in flight, same process")
(reset-counters!)
(defparameter *port* (free-port))
(defparameter *server* (start-server *port* :max-thread-count 4 :max-accept-count 6
                                            :persistent-connections-p nil))
(defparameter *client* (request-in-background *port* "/slow/3"))
(sleep 0.5)
(defparameter *stop-seconds*
  (let ((start (now))) (clack:stop *server*) (seconds-since start)))
(observe "clack:stop returned after (seconds)" *stop-seconds*)
(observe "handlers still running when it returned" (first *running*))
(observe "a new connection after stop" (if (listening? *port*) :accepted :refused))
(defparameter *in-flight* (observe "the request in flight (status, seconds)"
                                   (sb-thread:join-thread *client*)))
(verdict "clack: stop does not wait for a request in flight"
         (if (and (< *stop-seconds* 2) (ok? (first *in-flight*))) :confirmed :refuted)
         "stop returned first; the handler thread ran on and its reply arrived, because the process lived")
(verdict "clack: after stop the listener refuses new connections"
         (if (listening? *port*) :refuted :confirmed))

;;; The rest needs a server in a process of its own.
(defun launch-server (mode &key (deadline 5))
  (let* ((port (free-port))
         (process
           (uiop:launch-program
            (list (namestring (merge-pathnames "../../../scripts/sbcl-sealed.sh" (probe-directory)))
                  "--non-interactive"
                  "--load" (namestring (merge-pathnames "common.lisp" (probe-directory)))
                  "--load" (namestring (merge-pathnames "shutdown-child.lisp" (probe-directory))))
            :output :stream :error-output :output :input nil
            :environment (list* (format nil "PROBE_PORT=~D" port)
                                (format nil "PROBE_MODE=~A" mode)
                                (format nil "PROBE_DEADLINE=~D" deadline)
                                (sb-ext:posix-environ)))))
    (unless (wait-until (lambda () (listening? port)) :timeout 120)
      (observe "child did not start" mode))
    (values process port)))

(defun child-lines (process)
  (remove-if-not (lambda (line) (or (uiop:string-prefix-p "child:" line)
                                    (search "nhandled" line)))
                 (uiop:slurp-stream-lines (uiop:process-info-output process))))

(defun signal-case (mode path &key (deadline 5) (during (constantly nil)))
  "Start a server, put one request in flight, send SIGTERM half a second in."
  (multiple-value-bind (process port) (launch-server mode :deadline deadline)
    (let ((client (request-in-background port path)))
      (sleep 0.5)
      (let ((start (now)))
        (sb-posix:kill (uiop:process-info-pid process) sb-posix:sigterm)
        (let* ((during (funcall during port))
               (status (uiop:wait-process process))
               (exit-seconds (seconds-since start)))
          (list :in-flight (sb-thread:join-thread client)
                :exit-status status
                :seconds-from-signal-to-exit (/ (round exit-seconds 0.1) 10.0)
                :during during
                :child (child-lines process)))))))

(section "SIGTERM with SBCL's own handling, 3-second request in flight")
(defparameter *default* (signal-case "default" "/slow/3"))
(dolist (key '(:in-flight :exit-status :seconds-from-signal-to-exit :child))
  (observe key (getf *default* key)))
(verdict "sbcl: without a handler of our own, SIGTERM lets a request in flight finish"
         (if (ok? (first (getf *default* :in-flight))) :confirmed :refuted)
         (format nil "the connection was closed without a reply; exit status ~D after ~,1F s"
                 (getf *default* :exit-status) (getf *default* :seconds-from-signal-to-exit)))

(section "SIGTERM with a drain: 3-second request in flight, 5-second deadline")
(defparameter *drain*
  (signal-case "drain" "/slow/3"
               :during (lambda (port)
                         (sleep 0.5)
                         ;; A request that arrives during the drain.
                         (status-line (exchange port (get-request "/slow/0"))))))
(dolist (key '(:in-flight :exit-status :seconds-from-signal-to-exit :during :child))
  (observe key (getf *drain* key)))
(verdict "drain: a request in flight completes after SIGTERM and the process exits 0"
         (if (and (ok? (first (getf *drain* :in-flight)))
                  (eql 0 (getf *drain* :exit-status)))
             :confirmed :refuted)
         "a handler that only records the signal, a main thread that waits for the count of handlers in flight, then clack:stop")
(verdict "drain: the library refuses new requests while draining"
         (if (ok? (getf *drain* :during)) :refuted :confirmed)
         "the listener is up until clack:stop, so the application's own admission gate must refuse them (ADR 0007)")

(section "SIGTERM with a drain: 10-second request in flight, 2-second deadline")
(defparameter *late* (signal-case "drain" "/slow/10" :deadline 2))
(dolist (key '(:in-flight :exit-status :seconds-from-signal-to-exit :child))
  (observe key (getf *late* key)))
(verdict "drain: a handler still running at the deadline does not delay the exit"
         (if (and (eql 3 (getf *late* :exit-status))
                  (< (getf *late* :seconds-from-signal-to-exit) 4))
             :confirmed :refuted)
         "exit with :abort t; the client's connection is closed without a reply")
(verdict "adr 0007: the bounded drain can be built on SBCL, Clack and Hunchentoot"
         (if (and (eql 0 (getf *drain* :exit-status)) (eql 3 (getf *late* :exit-status)))
             :confirmed :not-determined)
         "the bound comes from the application's count and deadline, as ADR 0015 says; the libraries contribute nothing to it")

(finish)
