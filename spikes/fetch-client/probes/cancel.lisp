;;;; Case 11: the flag is set from another thread while a slow body is in
;;;; flight, and while a hop is in any other phase. Passes when every call returns
;;;; as :CANCELLED within one second and frees its resources: as many descriptors and
;;;; threads after as before, and the easy and multi handles it made are those it
;;;; cleaned up.
;;;;
;;;; The verdict is on every phase, performed the hop's own way, turn by turn through
;;;; a multi handle: a body that drips an octet every 100 ms, TCP unanswered, the TLS
;;;; handshake unanswered, no answer to the request, a stalled body, and a body at
;;;; full speed. The worst time of each is in the verdict's reason. The dripping body
;;;; alone proves little: curl's progress callback reads the flag there too. What the
;;;; same costs is measured with
;;;; curl_easy_perform (:WAY :EASY), which reads the flag only when curl runs the
;;;; progress callback: about once a second in a stalled body (also measured with
;;;; CANCEL! set just after that tick, its worst case), never before a connection
;;;; is made. A table of both ways ends the probe.
;;;;
;;;; Time is taken from just before CANCEL! to the return of FETCH-ONE-HOP. The
;;;; delay before CANCEL! is spread over one second, to sample every phase of a
;;;; turn and of curl's tick.
;;;;
;;;; A client in Lisp has one way only. What is counted for it in place of handles are
;;;; the sockets and the TLS contexts that its adapter makes.
;;;;
;;;; SPIKE_BREAK makes the verdict fail, to show that it can (the first three touch
;;;; the dripping body only):
;;;;   no-cancel   the flag that is set is not the hop's
;;;;   late        1.2 s pass between the start of the clock and CANCEL!
;;;;   leak        a descriptor is left open after each hop
;;;;   no-cleanup  curl_easy_cleanup is not called (every situation)
;;;;   no-turn     the loop of turns does not read the flag, only curl's progress
;;;;               callback does (every situation)

(require "sb-bsd-sockets")
(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(defparameter *runs* 20)

(defun runs-of (count)
  "COUNT, or 2 when a break is on: a broken run only needs the verdict."
  (if *break* 2 count))

(defvar *leaked* '())
(defvar *looks* '() "When the flag was read, in internal time.")
(defvar *made* '() "The easy and multi handles curl gave, as addresses.")
(defvar *cleaned* '() "The easy and multi handles given back to it.")

(defun break? (name)
  (equal *break* name))

;;; Watch the handle, without touching the core

(defvar *serials* (make-hash-table :test 'eq :weakness :key) "A number for a socket.")

(defun serial-of (thing)
  (if (integerp thing)
      thing
      (alexandria:ensure-gethash thing *serials* (1+ (hash-table-count *serials*)))))

(defun serial-key (thing)
  "A number that no other socket or context alive has."
  (if (cffi:pointerp thing) (cffi:pointer-address thing) (serial-of thing)))

(defun watch-maker! (name)
  (sb-int:encapsulate name 'watch
                      (lambda (function &rest arguments)
                        (let ((made (apply function arguments)))
                          (push (serial-key made) *made*)
                          made))))

(defun watch-closer! (name)
  (sb-int:encapsulate name 'watch
                      (lambda (function thing)
                        (unless (break? "no-cleanup")
                          (push (serial-key thing) *cleaned*)
                          (funcall function thing)))))

(unless (curl?)
  (mapc #'watch-maker! '(make-socket! make-tls-context!))
  (mapc #'watch-closer! '(close-socket! free-tls-context!))
  (when (break? "no-turn")
    (setf *spoiled* '(:no-turn))))

(defparameter *ways* (if (curl?) '(:multi :easy) '(:multi)))

(sb-int:encapsulate 'easy-init! 'watch
                    (lambda (function)
                      (let ((handle (funcall function)))
                        (push (cffi:pointer-address handle) *made*)
                        handle)))

(sb-int:encapsulate 'easy-cleanup! 'watch
                    (lambda (function handle)
                      (unless (break? "no-cleanup")
                        (push (cffi:pointer-address handle) *cleaned*)
                        (funcall function handle))))

(sb-int:encapsulate 'multi-init! 'watch
                    (lambda (function)
                      (let ((multi (funcall function)))
                        (push (cffi:pointer-address multi) *made*)
                        multi)))

(sb-int:encapsulate 'multi-cleanup! 'watch
                    (lambda (function multi)
                      (push (cffi:pointer-address multi) *cleaned*)
                      (funcall function multi)))

(sb-int:encapsulate 'cancelled? 'watch
                    (lambda (function flag)
                      (push (get-internal-real-time) *looks*)
                      (funcall function flag)))

(defvar *in-callback?* nil "True while curl's progress callback runs, for a break.")

(when (break? "no-turn")
  (sb-int:encapsulate 'multi-perform! 'break
                      (lambda (function multi)
                        (let ((*in-callback?* t)) (funcall function multi))))
  (sb-int:encapsulate 'perform! 'break
                      (lambda (function handle)
                        (let ((*in-callback?* t)) (funcall function handle))))
  (sb-int:encapsulate 'hop-cancelled? 'break
                      (lambda (function hop)
                        (and *in-callback?* (funcall function hop)))))

(defun resources ()
  "The process's open descriptors and OS threads."
  (list (open-descriptors) (status-field "Threads")))

(defun settled-resources (before)
  (or (wait-until (lambda () (equal before (resources))) :timeout 1)
      (observe "resources did not settle" (resources)))
  (resources))

;;; One cancelled hop

(defstruct run
  (seconds 0d0 :read-only t) (kind nil :read-only t) (octets 0 :read-only t)
  (address nil :read-only t) (freed? nil :read-only t)
  (before nil :read-only t) (after nil :read-only t) (handle? nil :read-only t))

(defun new-handles (list earlier)
  "What was pushed on LIST since it was EARLIER, sorted: handles are freed in
another order than they are made."
  (sort (ldiff list earlier) #'<))

(defun cancelled-run (url address port &key await-body? offset deadline dripping?
                                            (way :multi) (limit 1048576))
  "Fetch on this thread; another sets the flag OFFSET seconds after the first
body octets (AWAIT-BODY?) or after the start. DRIPPING? lets the breaks apply."
  (let* ((flag (make-cancel-flag))
         (arrived (sb-thread:make-semaphore))
         (before (resources))
         (made *made*)
         (cleaned *cleaned*)
         (canceller
           (sb-thread:make-thread
            (lambda ()
              (when await-body?
                (sb-thread:wait-on-semaphore arrived :timeout 20))
              (sleep offset)
              (let ((start (get-internal-real-time)))
                (when (and dripping? (break? "late"))
                  (sleep 1.2))
                (cancel! (if (and dripping? (break? "no-cancel")) (make-cancel-flag) flag))
                start))))
         (outcome (fetch-one-hop url address port
                                 :flag flag :way way
                                 ;; Without a turn a client in Lisp never sees the flag.
                                 :limit (if (and (break? "no-turn") (not (curl?)))
                                            (min limit 100000000)
                                            limit)
                                 :deadline (if (and (break? "no-turn") (not (curl?)))
                                               (min deadline 3)
                                               deadline)
                                 :on-chunk (lambda (octets)
                                             (declare (ignore octets))
                                             (sb-thread:signal-semaphore arrived))))
         (returned (get-internal-real-time))
         (start (sb-thread:join-thread canceller)))
    (when (and dripping? (break? "leak"))
      (push (open "/proc/self/status") *leaked*))
    (let ((after (settled-resources before))
          (new-made (new-handles *made* made))
          (new-cleaned (new-handles *cleaned* cleaned)))
      (make-run :seconds (/ (- returned start) (float internal-time-units-per-second 1d0))
                :kind (if (failure-p outcome) (failure-kind outcome) :answer)
                :octets (if (failure-p outcome) (failure-octets outcome) 0)
                :address (and (failure-p outcome) (failure-address outcome))
                :freed? (equal before after)
                :before before :after after
                :handle? (and (if (curl?)
                                  (= (ecase way (:multi 2) (:easy 1)) (length new-made))
                                  (plusp (length new-made)))
                              (equal new-made new-cleaned))))))

;;; A situation: many runs, and their distribution

(defun median (sorted)
  (let ((size (length sorted)))
    (/ (+ (aref sorted (floor (1- size) 2)) (aref sorted (floor size 2))) 2)))

(defun milliseconds (seconds)
  (/ (round (* seconds 10000)) 10d0))

(defvar *latencies* '() "Lists of a phase, a way and the worst time, newest first.")

(defun situation! (label url server-address port offsets &rest options
                   &key (way :multi) &allow-other-keys)
  "One cancelled hop for each of OFFSETS. Returns true when every one was cancelled within a
second and freed what it held, and the worst time."
  (section (format nil "~A, the ~(~A~) way" label way))
  (let* ((runs (mapcar (lambda (offset)
                         (apply #'cancelled-run url server-address port
                                :offset offset options))
                       offsets))
         (count (length runs))
         (times (sort (map 'vector #'run-seconds runs) #'<))
         (worst (aref times (1- count)))
         (first-run (first runs)))
    (push (list label way worst) *latencies*)
    (observe "runs" count)
    (observe "milliseconds from CANCEL! to return, in run order"
             (mapcar (lambda (run) (milliseconds (run-seconds run))) runs))
    (observe "milliseconds: min, median, max"
             (list (milliseconds (aref times 0)) (milliseconds (median times))
                   (milliseconds worst)))
    (observe "runs over one second" (count-if (lambda (seconds) (> seconds 1)) times))
    (observe "outcomes" (remove-duplicates (mapcar #'run-kind runs)))
    (observe "body octets delivered, each run" (mapcar #'run-octets runs))
    (observe "address curl reports, first run" (run-address first-run))
    (observe "descriptors and threads, first run, before and after"
             (list (run-before first-run) (run-after first-run)))
    (observe "runs whose descriptors and threads came back" (count-if #'run-freed? runs))
    (observe "runs that cleaned up the handles they made" (count-if #'run-handle? runs))
    (values (every (lambda (run)
                     (and (eq :cancelled (run-kind run))
                          (<= (run-seconds run) 1)
                          (run-freed? run)
                          (run-handle? run)))
                   runs)
            worst
            (count-if (lambda (run) (and (run-freed? run) (run-handle? run))) runs))))

(defun spread (count)
  "COUNT delays spread over a little more than one second, curl's tick. Modulo 50
ms, a turn of the hop's loop, they are spread too: with a step that divides a
turn, every CANCEL! would come at the same point of one."
  (mapcar (lambda (number) (+ 0.1 (* 1.05 (/ number (float count))))) (alexandria:iota count)))

(defun looks! (label url address port &key deadline way)
  "One hop cancelled after half a second: when was the flag read?"
  (setf *looks* '())
  (let* ((start (get-internal-real-time))
         (run (cancelled-run url address port :offset 0.5 :deadline deadline :way way))
         (looks (mapcar (lambda (time)
                          (milliseconds (/ (- time start) internal-time-units-per-second)))
                        (reverse *looks*))))
    (observe (format nil "~A, the ~(~A~) way, CANCEL! at 0.5 s, deadline ~D s" label way deadline)
             (list :outcome (run-kind run) :seconds-after-cancel (run-seconds run)
                   :times-the-flag-was-read (length looks)
                   :the-first-ms (subseq looks 0 (min 8 (length looks)))
                   :longest-gap-ms (reduce #'max (mapcar #'- (rest looks) looks)
                                           :initial-value 0)))))

(defun idle-cost! (url address port way)
  "The processor time of a hop that waits two seconds for a stalled body."
  (let ((start (get-internal-run-time)))
    (fetch-one-hop url address port :deadline 2 :way way)
    (observe (format nil "processor time of 2 s of waiting, the ~(~A~) way, ms" way)
             (milliseconds (/ (- (get-internal-run-time) start)
                              internal-time-units-per-second)))))

(defun worst-of (label way)
  "The worst time of LABEL by WAY, in milliseconds, or NIL when it was not run."
  (let ((entry (find-if (lambda (entry)
                          (and (equal label (first entry)) (eq way (second entry))))
                        *latencies*)))
    (and entry (milliseconds (third entry)))))

(defun print-latencies! (labels)
  (section "the worst time from CANCEL! to return, milliseconds")
  (format t "~&   | phase | multi | easy |~%")
  (dolist (label labels)
    (format t "~&   | ~A | ~A | ~A |~%" label
            (worst-of label :multi) (or (worst-of label :easy) "not run"))))

(defun server-report! (server)
  "Print how many of its connections SERVER saw end."
  (wait-until (lambda () (>= (length (server-lines server "DONE"))
                             (server-connections server)))
              :timeout 5)
  (observe "connections the server accepted, and saw end"
           (list (server-connections server) (length (server-lines server "DONE")))))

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

;;; The run

(observe "SPIKE_BREAK" *break*)

(defparameter *drip-head* (http-head "HTTP/1.1 200 OK" "Content-Length: 100000"))

(defparameter *phases*
  (list "a dripping body" "TCP unanswered" "TLS handshake unanswered"
        "no answer to the request" "a stalled body" "a stalled body, just after curl's tick"
        "a body at full speed"))

(defvar *failed* '() "The phases the hop's own way did not pass, newest first.")

(defun both-ways! (label url address port multi-offsets easy-offsets &rest options)
  "Judge LABEL by the :MULTI way, and only measure the :EASY one."
  (unless (apply #'situation! label url address port multi-offsets :way :multi options)
    (push label *failed*))
  (when (curl?)
    (apply #'situation! label url address port easy-offsets :way :easy options)))

(with-server (drip (start-scripted-server!
                    `((:await-request)
                      (:send ,*drip-head*)
                      (:repeat 100000 (:send "x") (:pause 0.1)))))
  (with-server (stall (start-scripted-server!
                       `((:await-request) (:send ,*drip-head* "abc") (:hold))))
    (with-server (silent (start-scripted-server! '((:hold))))
      ;; Whatever the libraries and threads open once is opened before anything
      ;; is counted.
      (dolist (way *ways*)
        (cancelled-run "http://site.test/" (server-address stall) (server-port stall)
                       :await-body? t :offset 0.1 :deadline 30 :way way)
        (cancelled-run "https://site.test/" (server-address silent) (server-port silent)
                       :offset 0.1 :deadline 1 :way way))
      (multiple-value-bind (passed? worst freed)
          (situation! "a dripping body"
                      "http://site.test/" (server-address drip) (server-port drip)
                      (spread *runs*)
                      :await-body? t :dripping? t
                      :deadline (if (break? "no-cancel") 2 30))
        (unless passed?
          (push "a dripping body" *failed*))
        (when (curl?)
          (situation! "a dripping body"
                      "http://site.test/" (server-address drip) (server-port drip)
                      (spread (runs-of 5)) :await-body? t :deadline 30 :way :easy))
        (server-report! drip)
        (both-ways! "a stalled body"
                    "http://site.test/" (server-address stall) (server-port stall)
                    (spread (runs-of *runs*)) (spread (runs-of 10))
                    :await-body? t :deadline 30)
        (flet ((after-tick (count)
                 (mapcar (lambda (number) (+ 1.001 (/ number 500.0))) (alexandria:iota count))))
          (both-ways! "a stalled body, just after curl's tick"
                      "http://site.test/" (server-address stall) (server-port stall)
                      (after-tick (runs-of 5)) (after-tick (runs-of 5))
                      :await-body? t :deadline 30))
        (server-report! stall)
        (multiple-value-bind (port sockets) (start-deaf-listener!)
          (both-ways! "TCP unanswered" "http://site.test/" "127.0.0.3" port
                      (spread (runs-of 10)) (spread (runs-of 4)) :deadline 3)
          (looks! "TCP unanswered" "http://site.test/" "127.0.0.3" port :deadline 3 :way :multi)
          (when (curl?)
            (looks! "TCP unanswered" "http://site.test/" "127.0.0.3" port :deadline 3 :way :easy))
          (mapc #'sb-bsd-sockets:socket-close sockets))
        (both-ways! "TLS handshake unanswered"
                    "https://site.test/" (server-address silent) (server-port silent)
                    (spread (runs-of 10)) (spread (runs-of 4)) :deadline 3)
        ;; The silent server reads nothing and says nothing, over plain HTTP too.
        (both-ways! "no answer to the request"
                    "http://site.test/" (server-address silent) (server-port silent)
                    (spread (runs-of 10)) (spread (runs-of 4)) :deadline 3)
        (with-server (flood (start-scripted-server!
                             `((:await-request)
                               (:send ,(http-head "HTTP/1.1 200 OK"))
                               (:fill 4000000000 65))))
          (flet ((early (count)
                   (mapcar (lambda (number) (* 0.005 (1+ number))) (alexandria:iota count))))
            (both-ways! "a body at full speed"
                        "http://site.test/" (server-address flood) (server-port flood)
                        (early (runs-of 10)) (early (runs-of 5))
                        :await-body? t :deadline 30 :limit 4000000000)))
        (dolist (way *ways*)
          (looks! "TLS handshake unanswered" "https://site.test/"
                  (server-address silent) (server-port silent) :deadline 3 :way way)
          (looks! "a stalled body" "http://site.test/"
                  (server-address stall) (server-port stall) :deadline 3 :way way)
          (idle-cost! "http://site.test/" (server-address stall) (server-port stall) way))
        (observe "easy and multi handles made and cleaned up in the whole probe"
                 (list (length *made*) (length *cleaned*)))
        (print-latencies! *phases*)
        (verdict 11
                 (if *failed* :fail :pass)
                 (format nil "~:[every phase cancelled within a second, all freed~;FAILED ~:*~{~A~^, ~}~]; ~
                              dripping body, ~D runs: worst ~,3F s from CANCEL! to return; ~
                              ~D of ~D freed descriptors, threads and both handles; worst ~
                              of every phase, ms:~{ ~A ~A~^,~}"
                         (reverse *failed*) *runs* worst freed *runs*
                         (alexandria:mappend (lambda (label) (list label (worst-of label :multi)))
                                             *phases*)))))))
