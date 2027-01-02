;;;; Case 4: a peer silent before the TLS handshake, a plain http peer silent
;;;; after the request, and peers that drip one octet every 5 seconds (in the
;;;; head, and in the body). Passes when each ends at the deadline, within one
;;;; second, with :DEADLINE, leaving the process's descriptors and threads as
;;;; they were. The dripping runs go five at a time, each on its own thread, so
;;;; that the probe fits its time limit. A peer that never accepts is observed
;;;; only; it is not part of the verdict.
;;;;
;;;; SPIKE_BREAK makes the verdict fail, to show that it can:
;;;;   late    the hop gets a deadline 2 s longer than the one judged
;;;;   leak    a descriptor is left open after each hop
;;;;   thread  a sleeping thread is left behind after each hop

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(defparameter *runs* 5)
(defparameter *drip-deadline* 12 "Long enough for octets at 0, 5 and 10 s.")

(defvar *leaked* '())

(defun break? (name)
  (equal *break* name))

(defun resources ()
  "The process's open descriptors and OS threads."
  (list (open-descriptors) (status-field "Threads")))

(defun settled-resources (before)
  (or (wait-until (lambda () (equal before (resources))) :timeout 1)
      (observe "resources did not settle" (resources)))
  (resources))

(defun spoil! ()
  (when (break? "leak")
    (push (open "/proc/self/status") *leaked*))
  (when (break? "thread")
    (sb-thread:make-thread (lambda () (sleep 600)))))

(defun hop (scheme address port deadline)
  "A list: the outcome and the seconds it took."
  (multiple-value-bind (outcome seconds)
      (timed (fetch-one-hop (format nil "~A://site.test/feed" scheme) address port
                            :deadline (if (break? "late") (+ deadline 2) deadline)
                            :trace? t))
    (spoil!)
    (list outcome seconds)))

(defun judge (label deadline result)
  "Print RESULT and return its seconds and whether it ended as it should."
  (destructuring-bind (outcome seconds) result
    (let ((kind (and (failure-p outcome) (failure-kind outcome))))
      (observe label (list :seconds seconds :outcome kind
                           :code (and kind (failure-code outcome))
                           :octets (and kind (failure-octets outcome))))
      (list seconds (and (eq :deadline kind) (<= (abs (- seconds deadline)) 1))))))

(defun summary (label judged resources-kept?)
  "The entry of one variant: its name, whether it passed, and its worst time."
  (observe (format nil "~A, all five times" label) (mapcar #'first judged))
  (list label
        (and resources-kept? (every #'second judged))
        (reduce #'max (mapcar #'first judged))))

(defun failure-trace* (outcome)
  (and (failure-p outcome) (failure-trace outcome)))

(defun sequential-runs! (label scheme server deadline)
  "Five hops on this thread, one after another."
  (let* ((label (format nil "~A, deadline ~D s" label deadline))
         ;; One list for each run: what JUDGE returns, and whether it kept its resources.
         (runs
           (mapcar (lambda (number)
                     (let* ((before (resources))
                            (result (hop scheme (server-address server) (server-port server)
                                         deadline))
                            (after (settled-resources before)))
                       (when (= 1 number)
                         (observe-outcome (first result))
                         (observe "curl's trace" (failure-trace* (first result))))
                       (observe "descriptors and threads, before and after" (list before after))
                       (list (judge (format nil "~A, run ~D" label number) deadline result)
                             (equal before after))))
                   (alexandria:iota *runs* :start 1))))
    (summary label (mapcar #'first runs) (every #'second runs))))

(defun concurrent-runs! (variants)
  "Each variant, a (label server), five times, all at once."
  (let* ((before (resources))
         (threads
           (mapcar (lambda (variant)
                     (destructuring-bind (label server) variant
                       (declare (ignore label))
                       (mapcar (lambda (number)
                                 (declare (ignore number))
                                 (sb-thread:make-thread
                                  (lambda ()
                                    (hop "http" (server-address server) (server-port server)
                                         *drip-deadline*))))
                               (alexandria:iota *runs*))))
                   variants))
         (results (mapcar (lambda (own) (mapcar #'sb-thread:join-thread own)) threads))
         (after (settled-resources before)))
    (observe "descriptors and threads, before and after the dripping runs" (list before after))
    (mapcar (lambda (variant own)
              (let ((label (format nil "~A, deadline ~D s" (first variant) *drip-deadline*)))
                (observe-outcome (first (first own)))
                (summary label
                         (mapcar (lambda (result)
                                   (judge label *drip-deadline* result))
                                 own)
                         (equal before after))))
            variants results)))

(defun server-report! (server)
  "Wait until the server has seen every connection end, and print what it sent."
  (wait-until (lambda () (>= (length (server-lines server "DONE")) *runs*)) :timeout 15)
  (observe "connections the server accepted" (server-connections server))
  (observe "the server's account" (server-lines server "DONE")))

;;; A listener that never accepts, its backlog full

(defun connect-without-waiting! (port)
  (let ((socket (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (setf (sb-bsd-sockets:non-blocking-mode socket) t)
    (handler-case (sb-bsd-sockets:socket-connect
                   socket (sb-bsd-sockets:make-inet-address "127.0.0.3") port)
      (sb-bsd-sockets:operation-in-progress () nil))
    socket))

(defun start-deaf-listener! ()
  "Two values: the port, and the sockets to keep open."
  (let ((listener (make-instance 'sb-bsd-sockets:inet-socket :type :stream :protocol :tcp)))
    (sb-bsd-sockets:socket-bind listener (sb-bsd-sockets:make-inet-address "127.0.0.3") 0)
    (sb-bsd-sockets:socket-listen listener 0)
    (let* ((port (nth-value 1 (sb-bsd-sockets:socket-name listener)))
           (fillers (mapcar (lambda (number)
                              (declare (ignore number))
                              (prog1 (connect-without-waiting! port) (sleep 0.1)))
                            (alexandria:iota 3))))
      (values port (cons listener fillers)))))

(defun observe-deaf-listener! ()
  (multiple-value-bind (port sockets) (start-deaf-listener!)
    (dolist (scheme '("http" "https"))
      (destructuring-bind (outcome seconds) (hop scheme "127.0.0.3" port 3)
        (observe "never accepted, scheme and seconds at a 3 s deadline" (list scheme seconds))
        (observe-outcome outcome)
        (observe "curl's trace" (failure-trace* outcome))))
    (mapc #'sb-bsd-sockets:socket-close sockets)))

;;; The run

(defun drip-steps (head)
  "Send HEAD one octet every 5 seconds."
  (alexandria:mappend (lambda (character)
                        (list (list :send (string character)) '(:pause 5)))
                      (coerce head 'list)))

(section "silent and dripping peers")
(observe "SPIKE_BREAK" *break*)

(with-server (silent (start-scripted-server! '((:hold))))
  (with-server (mute (start-scripted-server! '((:await-request) (:hold))))
    (with-server (head-drip (start-scripted-server!
                             (cons '(:await-request)
                                   (drip-steps (http-head "HTTP/1.1 200 OK"
                                                          "Content-Length: 5")))))
      (with-server (body-drip (start-scripted-server!
                               `((:await-request)
                                 (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 1000"))
                                 (:repeat 1000 (:send "x") (:pause 5)))))
        ;; Whatever the libraries open once is opened before anything is counted.
        (fetch-one-hop "https://site.test/" (server-address silent) (server-port silent)
                       :deadline 0.5)
        (let ((entries
                (append
                 (list (sequential-runs! "silent before the handshake" "https" silent 2)
                       (sequential-runs! "silent before the handshake" "https" silent 5)
                       (sequential-runs! "silent after the request" "http" mute 2)
                       (sequential-runs! "silent after the request" "http" mute 5))
                 (concurrent-runs! (list (list "head dripping" head-drip)
                                         (list "body dripping" body-drip))))))
          (server-report! head-drip)
          (server-report! body-drip)
          (section "a peer that never accepts (an observation)")
          (observe-deaf-listener!)
          (let* ((accepted (observe "connections the silent server accepted (warm-up and runs)"
                                    (server-connections silent)))
                 (requests (observe "requests the silent-after-request server read"
                                    (length (server-lines mute "REQUEST"))))
                 ;; Each hop really reached its peer.
                 (reached? (and (= accepted (1+ (* 2 *runs*))) (= requests (* 2 *runs*)))))
            (verdict 4
                   (if (and reached? (every #'second entries)) :pass :fail)
                   (format nil "~:[FAILED: not every hop reached its peer; ~;~]~
                                worst of ~D each: ~{~A~^; ~}" reached? *runs*
                           (mapcar (lambda (entry)
                                     (destructuring-bind (label passed? worst) entry
                                       (format nil "~A: ~,3F s~:[ FAILED~;~]"
                                               label worst passed?)))
                                   entries)))))))))
