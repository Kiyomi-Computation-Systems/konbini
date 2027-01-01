;;;; Case 3: a peer that completes the TLS handshake and then sends nothing.
;;;; Passes when the hop ends at the deadline, within one second of it, and the
;;;; thread is free: the call returns on the calling thread with :DEADLINE, and
;;;; the process has as many threads and descriptors as before.
;;;;
;;;; SPIKE_BREAK makes the verdict fail, to show that it can:
;;;;   late    the hop gets a deadline 2 s longer than the one judged
;;;;   leak    a descriptor is left open after each hop
;;;;   thread  a sleeping thread is left behind after each hop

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
        (let ((requests (count-if (lambda (line) (uiop:string-prefix-p "GET /feed" line))
                                  (server-log server))))
          (observe "requests the server decrypted (warm-up and runs)" requests)
          (verdict 3
                   (if (and short-passed? long-passed? (= requests (1+ (* 2 *runs*))))
                       :pass
                       :fail)
                   (format nil "worst of ~D: ~,3F s at a 2 s deadline (~:[FAILED~;ok~]), ~
                                ~,3F s at 5 s (~:[FAILED~;ok~]); ~D of ~D handshakes completed"
                           *runs* short-worst short-passed? long-worst long-passed?
                           requests (1+ (* 2 *runs*)))))))))
