;;;; Case 3: a peer that completes the TLS handshake and then sends nothing.
;;;; Passes when the hop ends at the deadline, within one second of it, and the
;;;; thread is free: the call returns on the calling thread with :DEADLINE, and
;;;; the process has as many threads and descriptors as before.
;;;;
;;;; A peer that falls silent in the middle of a body is judged too, for each of the three
;;;; ways a body may end, because a client may wait for a body otherwise than for a head:
;;;; it ends at the deadline, and when the flag is set within a second of that. And what
;;;; is over although the connection stays open, a whole body or one past the limit, is
;;;; returned within a second.
;;;;
;;;; SPIKE_BREAK makes the verdict fail, to show that it can:
;;;;   late    the hop gets a deadline 2 s longer than the one judged
;;;;   leak    a descriptor is left open after each hop
;;;;   thread  a sleeping thread is left behind after each hop
;;;;   no-flag in the middle of a body, the flag that is set is not the hop's

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(defparameter *runs* 5)

(defvar *leaked* '())

(defun break? (name)
  (equal *break* name))

(defun resources ()
  "The process's open descriptors and OS threads."
  (list (open-descriptors) (status-field "Threads")))

(defun settled-resources (before)
  "The resources once they equal BEFORE, or what they are after two seconds."
  (or (wait-until (lambda () (equal before (resources))) :timeout 2)
      (observe "resources did not settle" (resources)))
  (resources))

(defun spoil! ()
  (when (break? "leak")
    (push (open "/proc/self/status") *leaked*))
  (when (break? "thread")
    (sb-thread:make-thread (lambda () (sleep 600)))))

(defun silent-hop (server authority deadline)
  (fetch-one-hop "https://site.test/feed" (server-address server) (server-port server)
                 :ca-file (certificate-file authority)
                 :deadline (if (break? "late") (+ deadline 2) deadline)))

(defun one-run! (server authority deadline number)
  "One hop on this thread. True when everything the case asks held."
  (let ((before (resources))
        (caller sb-thread:*current-thread*))
    (multiple-value-bind (outcome seconds)
        (timed (silent-hop server authority deadline))
      (spoil!)
      (let ((after (settled-resources before))
            (kind (and (failure-p outcome) (failure-kind outcome))))
        (observe (format nil "deadline ~D s, run ~D" deadline number)
                 (list :seconds seconds :outcome kind
                       :code (and kind (failure-code outcome))
                       :same-thread? (eq caller sb-thread:*current-thread*)
                       :descriptors+threads-before before :after after))
        (when (= 1 number)
          (observe-outcome outcome))
        (list seconds
              (and (eq :deadline kind)
                   (<= (abs (- seconds deadline)) 1)
                   (equal before after)))))))

(defun runs! (server authority deadline)
  "Five runs. Returns true when all passed, and the worst time."
  (let ((results (mapcar (lambda (number) (one-run! server authority deadline number))
                         (alexandria:iota *runs* :start 1))))
    (observe (format nil "deadline ~D s, all five times" deadline) (mapcar #'first results))
    (values (every #'second results)
            (reduce #'max (mapcar #'first results)))))

;;; Silent in the middle of a body

(defparameter *stalled*
  (list (list "a Content-Length" (http-head "HTTP/1.1 200 OK" "Content-Length: 50000") "hello")
        (list "chunks" (http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
              (format nil "C350~C~Chello" #\Return #\Newline))
        (list "the close" (http-head "HTTP/1.1 200 OK") "hello"))
  "How the body ends, the head and what comes of the body.")

(defun requests-read (server)
  (count-if (lambda (line) (uiop:string-prefix-p "GET /feed" line)) (server-log server)))

(defparameter *over*
  (list (list "a whole body with a Content-Length"
              (http-head "HTTP/1.1 200 OK" "Content-Length: 5") "hello" :answer)
        (list "a whole body in chunks"
              (http-head "HTTP/1.1 200 OK" "Transfer-Encoding: chunked")
              (format nil "5~C~Chello~2:*~C~C0~2:*~C~C~2:*~C~C" #\Return #\Newline) :answer)
        (list "a body without a length, past the limit of 10"
              (http-head "HTTP/1.1 200 OK") "hello, hello" :too-large))
  "What is sent before the silence, and how the hop is to end.")

(defun stalled-hop (server authority head part cancel? &key (limit 1048576) apart?)
  "Two values: the outcome, and the seconds from the call, or from CANCEL!, to its
return. With APART? the body is sent after the head has been read: what comes with a head
may be taken together with it, and no read for the body alone is then made."
  (let* ((before (requests-read server))
         (flag (make-cancel-flag))
         (start (get-internal-real-time))
         (hop (sb-thread:make-thread
               (lambda ()
                 (let ((outcome (fetch-one-hop
                                 "https://site.test/feed" (server-address server)
                                 (server-port server) :ca-file (certificate-file authority)
                                 :flag flag :limit limit
                                 :deadline (cond (cancel? 6) ((break? "late") 4) (t 2)))))
                   (cons outcome (get-internal-real-time)))))))
    (wait-until (lambda () (> (requests-read server) before)) :timeout 5)
    (cond (apart? (tls-server-send! server head)
                  (sleep 0.3)
                  (tls-server-send! server part))
          (t (tls-server-send! server head part)))
    (when cancel?
      (sleep 0.5)
      (setf start (get-internal-real-time))
      (cancel! (if (break? "no-flag") (make-cancel-flag) flag)))
    (destructuring-bind (outcome . end) (sb-thread:join-thread hop)
      (values outcome (/ (- end start) (float internal-time-units-per-second 1d0))))))

(defun not-over! (server authority)
  "Those of *OVER* that did not end as they should within a second."
  (section "over, and the connection left open")
  (mapcar #'first
          (remove-if (lambda (entry)
                       (destructuring-bind (label head part expected) entry
                         (multiple-value-bind (outcome seconds)
                             (stalled-hop server authority head part nil :limit 10 :apart? t)
                           (let ((kind (if (answer-p outcome) :answer (failure-kind outcome))))
                             (observe label (list :outcome kind :seconds seconds))
                             (and (eq expected kind) (<= seconds 1))))))
                     *over*)))

(defun stalled-bodies! (server authority)
  "What did not end as it should, as texts."
  (section "silent in the middle of a body")
  (remove nil
          (alexandria:mappend
           (lambda (entry)
             (destructuring-bind (ends head part) entry
               (mapcar (lambda (cancel?)
                         (multiple-value-bind (outcome seconds)
                             (stalled-hop server authority head part cancel?)
                           (let ((kind (and (failure-p outcome) (failure-kind outcome)))
                                 (label (format nil "ended by ~A, ~:[deadline 2 s~;cancelled~]"
                                                ends cancel?)))
                             (observe label (list :outcome kind :seconds seconds))
                             (if (if cancel?
                                     (and (eq :cancelled kind) (<= seconds 1))
                                     (and (eq :deadline kind) (<= (abs (- seconds 2)) 1)))
                                 nil
                                 label))))
                       '(nil t))))
           *stalled*)))

(section "handshake, then silence")
(observe "SPIKE_BREAK" *break*)

(let* ((authority (make-authority!))
       (certificate (issue-certificate! authority "site.test")))
  (with-server (server (start-tls-server! certificate :mode :silent))
    ;; Whatever the libraries open once is opened before anything is counted.
    (observe-outcome (silent-hop server authority 1))
    (multiple-value-bind (short-passed? short-worst) (runs! server authority 2)
      (multiple-value-bind (long-passed? long-worst) (runs! server authority 5)
        ;; The request is readable by the server only after a full handshake.
        (let* ((requests (requests-read server))
               (stalled (append (stalled-bodies! server authority)
                                (not-over! server authority))))
          (observe "requests the server decrypted (warm-up and runs)" requests)
          (verdict 3
                   (if (and short-passed? long-passed? (null stalled) (= requests (1+ (* 2 *runs*))))
                       :pass
                       :fail)
                   (format nil "worst of ~D: ~,3F s at a 2 s deadline (~:[FAILED~;ok~]), ~
                                ~,3F s at 5 s (~:[FAILED~;ok~]); ~D of ~D handshakes completed; ~
                                silent in a body, by the deadline and when cancelled, and silent after it: ~
                                ~:[FAILED: ~{~A~^; ~}~;~*ended in time~]"
                           *runs* short-worst short-passed? long-worst long-passed?
                           requests (1+ (* 2 *runs*))
                           (null stalled) stalled)))))))
