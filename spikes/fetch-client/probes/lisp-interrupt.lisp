;;;; Case 12 for a client written in Lisp. There is no callback that C calls, so the
;;;; question is what a condition inside the hop, or an interrupt at any moment of one,
;;;; leaves behind. Passes when an ERROR in ON-CHUNK ends the hop as :CALLBACK-FAILURE
;;;; with that very condition; when a condition that is no ERROR and is handled outside
;;;; leaves the hop; when a thread terminated at any moment leaves too, 50 times in each
;;;; phase; and when none of them leaves a descriptor, a thread, a TLS context or
;;;; foreign memory. Sockets and contexts made and given back are counted as well: SBCL's
;;;; collector closes a socket that was forgotten, and the descriptors would not tell.
;;;;
;;;; The same terminations of the client alone, without the adapter, are shown and not
;;;; judged.
;;;;
;;;; To watch the verdict fail, set SPIKE_BREAK:
;;;;   leak-context   a TLS context in ten is not freed: only the memory can show it
;;;;   leak-socket    a socket in ten is not closed: only the count can show it
;;;;   interruptible  interrupts are taken at any time, as SBCL does by itself
;;;;   lost           another condition is returned than the one of ON-CHUNK

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))
(defun break? (name) (equal name *break*))

(defparameter *runs* 50)
(defparameter *octets-per-run* 1024 "What malloc may keep for a run. One TLS context is far more.")

(defvar *closings* 0)

(declaim (type fixnum **balance**))
(sb-ext:defglobal **balance** 0 "Sockets and TLS contexts made and not given back.")

(defun watch-balance! (maker closer)
  "Count what MAKER makes and CLOSER is asked to close. Called before the breaks, so
that what a break keeps from CLOSER is not counted."
  (sb-int:encapsulate maker 'count
                      (lambda (function &rest arguments)
                        (let ((made (apply function arguments)))
                          (sb-ext:atomic-incf **balance**)
                          made)))
  (sb-int:encapsulate closer 'count
                      (lambda (function thing)
                        (funcall function thing)
                        (sb-ext:atomic-decf **balance**))))

(watch-balance! 'make-socket! 'close-socket!)
(watch-balance! 'make-tls-context! 'free-tls-context!)

(define-condition planted (error) ())
(define-condition planted-no-error (condition) ())

(defun leak-one-in-ten! (name)
  (sb-int:encapsulate name 'break
                      (lambda (function thing)
                        (unless (zerop (mod (incf *closings*) 10))
                          (funcall function thing)))))

(when (break? "leak-context") (leak-one-in-ten! 'free-tls-context!))
(when (break? "leak-socket") (leak-one-in-ten! 'close-socket!))
(when (break? "lost")
  (sb-int:encapsulate 'lisp-outcome 'break
                      (lambda (function hop peer)
                        (when (hop-condition hop)
                          (setf (hop-condition hop) (make-condition 'planted)))
                        (funcall function hop peer))))
(when (break? "interruptible")
  ;; The same function, with interrupts allowed in every part of it.
  (sb-int:encapsulate 'start-tls! 'break
                      (lambda (function &rest arguments)
                        (let ((stream (apply function arguments)))
                          (funcall *take-interrupts*)
                          (sleep 0.03)
                          (funcall *take-interrupts*)
                          stream))))

(defun holdings ()
  (list :descriptors (open-descriptors) :threads (status-field "Threads")
        :not-given-back **balance**))

(defun measured (label runs function)
  "Call FUNCTION with each number below RUNS, after a few calls to warm up. True when
nothing was left."
  (section label)
  (dotimes (number 5) (funcall function number))
  (sb-ext:gc :full t)
  (let ((before (holdings))
        (malloc (malloc-in-use)))
    (dotimes (number runs) (funcall function number))
    (wait-until (lambda () (equal before (holdings))) :timeout 2)
    (sb-ext:gc :full t)
    (let* ((after (holdings))
           (growth (- (malloc-in-use) malloc)))
      (observe "held before and after" (list before after))
      (observe "malloc's growth, octets, in all and a run"
               (list growth (round growth runs)))
      (and (equal before after) (< growth (* runs *octets-per-run*))))))

(defun fetch-from (server scheme &rest options)
  (apply #'fetch-one-hop (format nil "~A://site.test/" scheme)
         (server-address server) (server-port server) :deadline 20 options))

;;; Conditions

(defun error-kept? (server)
  (let ((all? t))
    (and (measured "an ERROR in ON-CHUNK" *runs*
                   (lambda (number)
                     (declare (ignore number))
                     (let* ((condition (make-condition 'planted))
                            (outcome (fetch-from server "http"
                                                 :on-chunk (lambda (octets)
                                                             (declare (ignore octets))
                                                             (error condition)))))
                       (unless (and (failure-p outcome)
                                    (eq :callback-failure (failure-kind outcome))
                                    (eq condition (failure-condition outcome)))
                         (setf all? nil)))))
         (observe "each ended as :CALLBACK-FAILURE with its condition" all?))))

(defun exit-clean? (server)
  (measured "a condition that is no ERROR, handled outside the hop" *runs*
            (lambda (number)
              (declare (ignore number))
              (handler-case (fetch-from server "http"
                                        :on-chunk (lambda (octets)
                                                    (declare (ignore octets))
                                                    (signal 'planted-no-error)))
                (planted-no-error () nil)))))

;;; Interrupts

(defun terminate-at-moments! (function spread)
  "A function of a number: run FUNCTION in a thread and terminate it after a delay
that grows with the number, up to SPREAD seconds."
  (lambda (number)
    (let ((thread (sb-thread:make-thread function)))
      (sleep (* spread (/ (1+ number) *runs*)))
      (when (sb-thread:thread-alive-p thread)
        (sb-thread:terminate-thread thread))
      (sb-thread:join-thread thread :default nil))))

(observe "SPIKE_BREAK" *break*)

(let* ((authority (make-authority!))
       (certificate (issue-certificate! authority "site.test"))
       (ca-file (certificate-file authority)))
  (with-server (page (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 5") "hello"))))
    (with-server (silent (start-scripted-server! '((:hold))))
      (with-server (flood (start-scripted-server!
                           `((:await-request) (:send ,(http-head "HTTP/1.1 200 OK"))
                             (:fill 4000000000 65))))
        (with-server (tls (start-tls-server! certificate :mode :silent))
          (let* ((hops
                   (list
                    (cons "no answer" (lambda () (fetch-from silent "http")))
                    (cons "a body at full speed"
                          (lambda () (fetch-from flood "http" :limit 4000000000)))
                    (cons "TLS handshake unanswered"
                          (lambda () (fetch-from silent "https" :ca-file ca-file)))
                    (cons "TLS, then no answer"
                          (lambda () (fetch-from tls "https" :ca-file ca-file)))))
                 (results
                   (append
                    (list (cons "an ERROR" (error-kept? page))
                          (cons "a condition that is no ERROR" (exit-clean? page)))
                    (mapcar (lambda (entry)
                              (cons (car entry)
                                    (measured (format nil "terminate-thread at any moment: ~A"
                                                      (car entry))
                                              *runs*
                                              (terminate-at-moments! (cdr entry) 0.15))))
                            hops)))
                 (failed (mapcar #'car (remove-if #'cdr results))))
            (section "the next hop")
            (let ((next? (answer-p (observe-outcome (fetch-from page "http")))))
              (unless *break*
                (measured "not part of the verdict: the client alone, TLS handshake unanswered"
                          *runs*
                          (terminate-at-moments!
                           (lambda ()
                             (funcall 'client-alone
                                      (format nil "https://127.0.0.1:~D/" (server-port silent))
                                      :address "127.0.0.1" :port (server-port silent)
                                      :limit 1000 :deadline 20 :ca-file ca-file))
                           0.15)))
              (section "conclusion")
              (verdict 12 (if (or failed (not next?)) :fail :pass)
                       (if (or failed (not next?))
                           (format nil "left something, or ended otherwise: ~{~A~^, ~}~:[; the next hop failed~;~]"
                                   failed next?)
                           "an ERROR in the hop is kept and returned; it, a condition handled outside and a thread terminated at any moment, 50 times in each of four phases, leave no descriptor, thread or foreign memory")))))))))
