;;;; Case 3 with Drakma, as a comparison with libcurl: a TLS peer that completes
;;;; the handshake, reads the request and says nothing. Which limit ends the
;;;; hop? It prints no verdict line: cases are decided by the libcurl probes.
;;;;
;;;; Two lanes have a peer that drips instead: it answers, and then sends an octet of
;;;; the body every half second, each well inside a read timeout.
;;;;
;;;; Drakma runs on OpenSSL through cl+ssl. The TLS library under curl here is GnuTLS.
;;;;
;;;; Every lane has a server of its own and the lanes run side by side. Each
;;;; attempt is a thread, and after 30 seconds it is recorded as still blocked.
;;;; Its server is stopped afterwards, which is what ends the blocked read.
;;;;
;;;; SPIKE_BREAK=no-deadline leaves the deadline out of the two deadline lanes:
;;;; they must then block and the last line must say fail.

(in-package #:fetch-client)
(load (merge-pathnames "probes/drakma-common-child.lisp" *spike-directory*))

(observe-versions)

(defparameter *cap* 30)
(defparameter *authority* (make-authority!))
(defparameter *certificate* (issue-certificate! *authority* "site.test"))

(defun hop (server &rest arguments)
  (apply #'get-real-host (format nil "https://site.test:~D/" (server-port server))
         (server-address server)
         :verify :required :ca-file (namestring (certificate-file *authority*))
         arguments))

(defmacro with-limit ((kind seconds) &body body)
  "BODY under the SBCL limit KIND, or under none with SPIKE_BREAK=no-deadline."
  `(flet ((run () ,@body))
     (if (eq :no-deadline (break-switch))
         (run)
         (ecase ,kind
           (:deadline (sb-sys:with-deadline (:seconds ,seconds) (run)))
           (:timeout (sb-ext:with-timeout ,seconds (run)))))))

;;; A lane: a title, how often, the limit that is meant to hold, and the hop

(defstruct lane
  (title nil :read-only t) (times 1 :read-only t) (limit nil :read-only t)
  (thunk nil :read-only t) (server nil :read-only t)
  (results '()) (stuck nil) (runner nil))

(defun watched! (lane)
  "One attempt: (seconds . outcome), or NIL when it was still blocked at the cap."
  (let* ((thread (sb-thread:make-thread
                  (lambda ()
                    (multiple-value-bind (outcome seconds)
                        (timed (funcall (lane-thunk lane) (lane-server lane)))
                      (cons seconds outcome)))
                  :name (lane-title lane)))
         (result (sb-thread:join-thread thread :timeout *cap* :default nil)))
    (unless result
      (setf (lane-stuck lane) thread))
    result))

(defun run-lane! (lane)
  (serapeum:nlet next ((left (lane-times lane)))
    (when (plusp left)
      (let ((result (watched! lane)))
        (push result (lane-results lane))
        (when result
          (next (1- left)))))))

(defun lane (title times limit thunk)
  (make-lane :title title :times times :limit limit :thunk thunk
             :server (start-tls-server! *certificate* :mode :silent :address "127.0.0.2")))

(defun drip-for-ever! (lane)
  "Once the server of LANE has read a request, answer it with a head and then an octet
every half second, until the server is gone or the probe's time is."
  (let ((server (lane-server lane)))
    (wait-until (lambda () (find "GET / HTTP/1.1" (server-log server) :test #'search))
                :timeout 10)
    (tls-server-send! server (http-head "HTTP/1.1 200 OK" "Content-Length: 1000"))
    (serapeum:nlet next ((left 100))
      (sleep 0.5)
      (when (and (plusp left) (sb-ext:process-alive-p (server-process server)))
        (tls-server-send! server "x")
        (next (1- left))))))

(defun bounded? (lane)
  "Did every attempt end, and within a second after its limit?"
  (and (= (lane-times lane) (length (lane-results lane)))
       (every (lambda (result)
                (and result (<= (lane-limit lane) (car result) (1+ (lane-limit lane)))))
              (lane-results lane))))

(defun report-lane (lane)
  (section (lane-title lane))
  (observe "the peer read the request, so the handshake was complete"
           (and (find-if (lambda (line) (search "GET / HTTP/1.1" line))
                         (server-log (lane-server lane)))
                t))
  (observe "seconds of each attempt"
           (mapcar (lambda (result)
                     (if result
                         (format nil "~,3F" (car result))
                         (format nil "still blocked after ~D s" *cap*)))
                   (reverse (lane-results lane))))
  (observe "how the first one ended" (cdr (car (last (lane-results lane)))))
  (observe "ended within a second of the limit every time" (bounded? lane)))

(defun deadline-lane (kind seconds)
  (lane (format nil "~:[sb-ext:with-timeout~;sb-sys:with-deadline~] of ~D s around the call"
                (eq :deadline kind) seconds)
        5 seconds
        (lambda (server) (with-limit (kind seconds) (hop server :connection-timeout 20)))))

;;; The first call compiles and initializes; no attempt should pay for that.
(with-server (server (start-tls-server! *certificate* :mode :www :address "127.0.0.2"))
  (section "an answering peer, as a control")
  (observe "outcome" (hop server)))

(let* ((own (list (lane "Drakma's only limit: :connection-timeout 2" 1 2
                        (lambda (server) (hop server :connection-timeout 2)))
                  (lane "Drakma's only limit: :connection-timeout 5" 1 5
                        (lambda (server) (hop server :connection-timeout 5)))
                  (lane "a read timeout of 2 s on a socket the caller made (way B)" 1 2
                        (lambda (server)
                          (get-own-stream (format nil "https://site.test:~D/"
                                                  (server-port server))
                                          (server-address server) (server-port server)
                                          :tls-host "site.test" :read-timeout 2
                                          :ca-file (certificate-file *authority*))))))
       (lisp-bio (list (lane ":connection-timeout 2 with cl+ssl:*default-unwrap-stream-p* NIL" 5 2
                             (lambda (server)
                               (let ((cl+ssl:*default-unwrap-stream-p* nil))
                                 (hop server :connection-timeout 2))))))
       (deadlines (list (deadline-lane :deadline 2) (deadline-lane :deadline 5)))
       (timeouts (list (deadline-lane :timeout 2) (deadline-lane :timeout 5)))
       (dripping (list (lane ":connection-timeout 2 with *default-unwrap-stream-p* NIL, a dripping peer"
                             1 2
                             (lambda (server)
                               (let ((cl+ssl:*default-unwrap-stream-p* nil))
                                 (hop server :connection-timeout 2))))
                       (lane "sb-sys:with-deadline of 5 s around the call, a dripping peer" 1 5
                             (lambda (server)
                               (with-limit (:deadline 5)
                                 (hop server :connection-timeout 20))))))
       (lanes (append own lisp-bio deadlines timeouts dripping))
       (descriptors (open-descriptors)))
  (dolist (lane lanes)
    (setf (lane-runner lane)
          (sb-thread:make-thread #'run-lane! :arguments (list lane))))
  (dolist (lane dripping)
    (sb-thread:make-thread #'drip-for-ever! :arguments (list lane)))
  (dolist (lane lanes)
    (sb-thread:join-thread (lane-runner lane)))
  (mapc #'report-lane lanes)

  (section "the threads and the descriptors")
  (let ((stuck (remove nil (mapcar #'lane-stuck lanes))))
    (observe "threads still blocked" (mapcar #'sb-thread:thread-name stuck))
    (observe "descriptors before, and now with the blocked ones open"
             (list descriptors (open-descriptors)))
    (dolist (lane lanes)
      (when (lane-stuck lane)
        (stop-server! (lane-server lane))))
    (observe "blocked threads that ended once their peer was killed"
             (count-if (lambda (thread)
                         (sb-thread:join-thread thread :timeout 5 :default nil))
                       stuck)))

  (section "conclusion")
  (conclude 3
            (list (cons "sb-sys:with-deadline did not end the hop in time"
                        (every #'bounded? deadlines)))
            (format nil "; the caller's with-deadline ends it; Drakma's own :connection-timeout as it comes: ~:[does not~;does~]; the lane \"~A\": ~:[does not~;does, ~:*~D times of ~:*~D~], but it bounds each read and not the hop: with a dripping peer that lane ~:[was still blocked after ~D s~;ended~*~], with-deadline ~:[did not end it~;ended it in time~]; Drakma ran on OpenSSL, curl on GnuTLS"
                    (some #'bounded? own)
                    (lane-title (first lisp-bio))
                    (and (every #'bounded? lisp-bio) (lane-times (first lisp-bio)))
                    (first (lane-results (first dripping))) *cap*
                    (bounded? (second dripping)))))
