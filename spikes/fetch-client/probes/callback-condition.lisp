;;;; Case 12, first half: a Lisp condition signalled inside a callback that C
;;;; calls. Passes when it never unwinds through C: the callback keeps it and
;;;; asks the transfer to stop, the hop returns :CALLBACK-FAILURE with that very
;;;; condition, the easy handle is cleaned up, and the next hop works.
;;;;
;;;; callback-unwind.lisp shows what happens when one does unwind through C.
;;;;
;;;; The hop offers a hook in the write callback only (:ON-CHUNK). For the
;;;; others this probe wraps, with SB-INT:ENCAPSULATE, a function each of the
;;;; hop's own callbacks calls, so it is the hop's callbacks that are tested and
;;;; not copies of them. The same device counts the handles and records how each
;;;; curl_multi_perform was left.
;;;;
;;;; To watch the verdict fail, set SPIKE_BREAK:
;;;;   unwind      every planted fault is a condition that is not an ERROR, with
;;;;               a handler outside the hop, so it does unwind through C
;;;;   no-cleanup  curl_easy_cleanup is not called

(in-package #:fetch-client)

(defparameter *break* (uiop:getenv "SPIKE_BREAK"))

(defun break? (name) (equal name *break*))

;;; Counters. Everything here runs on one thread.

(defvar *created* 0)
(defvar *cleaned* 0)
(defvar *entered* 0 "Calls of curl_multi_perform, of which a hop makes many.")
(defvar *returned* 0 "How many of them came back from C.")
(defvar *inside-curl?* nil "True while curl_multi_perform is on the stack.")
(defvar *multis-created* 0)
(defvar *multis-cleaned* 0)

(sb-int:encapsulate '%easy-init 'count
                    (lambda (function)
                      (incf *created*)
                      (funcall function)))

(sb-int:encapsulate 'easy-cleanup! 'count
                    (lambda (function handle)
                      (unless (break? "no-cleanup")
                        (funcall function handle)
                        (incf *cleaned*))))

(sb-int:encapsulate '%multi-init 'count
                    (lambda (function)
                      (incf *multis-created*)
                      (funcall function)))

(sb-int:encapsulate 'multi-cleanup! 'count
                    (lambda (function multi)
                      (let ((code (funcall function multi)))
                        (when (zerop code)
                          (incf *multis-cleaned*))
                        code)))

(sb-int:encapsulate '%multi-perform 'count
                    (lambda (function multi running)
                      (incf *entered*)
                      (let ((code (let ((*inside-curl?* t))
                                    (funcall function multi running))))
                        (incf *returned*)
                        code)))

;;; Planted conditions

(define-condition planted-error (error)
  ((place :initarg :place :reader planted-place))
  (:report (lambda (condition stream)
             (format stream "planted in the ~A callback" (planted-place condition)))))

(define-condition planted-notice (condition) ()
  (:documentation "Neither an ERROR nor a WARNING."))

(defvar *plant* nil "The place to signal at, or NIL.")
(defvar *planted* '() "The conditions signalled so far.")

(defun plant! (place)
  "Signal when PLACE is the one chosen and curl has called back."
  (when (and (eq place *plant*) *inside-curl?*)
    (let ((condition (if (break? "unwind")
                         (make-condition 'planted-notice)
                         (make-condition 'planted-error :place place))))
      (push condition *planted*)
      (if (break? "unwind")
          (signal condition)
          (error condition)))))

(sb-int:encapsulate 'receive-header-line! 'plant
                    (lambda (function hop line)
                      (plant! :header)
                      (funcall function hop line)))

;;; The progress callback asks the flag. FETCH-ONE-HOP and its loop do too, but
;;; not from inside curl.
(sb-int:encapsulate 'cancelled? 'plant
                    (lambda (function flag)
                      (plant! :progress)
                      (funcall function flag)))

;;; The trace callback shares this one with the header callback, but runs first.
(sb-int:encapsulate 'octets-to-text 'plant
                    (lambda (function octets)
                      (plant! :trace)
                      (funcall function octets)))

;;; The hops

(defparameter *server*
  (start-scripted-server!
   `((:await-request)
     (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 300000"))
     (:repeat 30 (:fill 10000 65) (:pause 0.01)))))

(defun hop! (&rest options)
  (apply #'fetch-one-hop "http://site.test/feed"
         (server-address *server*) (server-port *server*)
         :flag (make-cancel-flag) options))

(defun whole-answer? (outcome)
  (and (answer-p outcome) (= 200 (answer-status outcome)) (= 300000 (answer-octets outcome))))

(defun contained? (place)
  "Plant an error at PLACE, run a hop, then a plain one. True when the first
ended as case 12 asks and the second worked."
  (section (format nil "an error in the ~(~A~) callback" place))
  (setf *planted* '())
  (let* ((created *created*) (cleaned *cleaned*) (entered *entered*) (returned *returned*)
         (multis-created *multis-created*) (multis-cleaned *multis-cleaned*)
         (descriptors (open-descriptors))
         (outcome (let ((*plant* place))
                    (handler-case
                        (hop! :trace? (eq place :trace)
                              :on-chunk (lambda (octets)
                                          (declare (ignore octets))
                                          (plant! :write)))
                      (planted-notice () :unwound-through-c)))))
    (if (failure-p outcome)
        (observe-outcome outcome)
        (observe "outcome" outcome))
    (observe "times the fault was signalled" (length *planted*))
    (let ((kept? (observe "the hop carries the very condition signalled"
                          (and (failure-p outcome)
                               (eq :callback-failure (failure-kind outcome))
                               (eq (failure-condition outcome) (car (last *planted*))))))
          (returned? (let ((calls (observe "calls of curl_multi_perform, entered and returned"
                                           (list (- *entered* entered) (- *returned* returned)))))
                       (and (plusp (first calls)) (apply #'= calls))))
          (cleaned? (observe "easy handles created and cleaned up, multi handles the same"
                             (list (- *created* created) (- *cleaned* cleaned)
                                   (- *multis-created* multis-created)
                                   (- *multis-cleaned* multis-cleaned))))
          (descriptors? (observe "descriptors before and after"
                                 (list descriptors (open-descriptors))))
          (next? (observe "the next hop returns the whole answer" (whole-answer? (hop!)))))
      (and kept? returned? (equal '(1 1 1 1) cleaned?) (apply #'= descriptors?) next?))))

(defparameter *places* '(:write :header :progress :trace))
(defparameter *contained* (mapcar #'contained? *places*))

;;; Conditions that are not errors

(section "conditions that are not errors, in the write callback, with no handler outside")

(defun passes-unnoticed? (label function)
  "True when FUNCTION, called in every write callback, does not change the answer."
  (let ((calls 0))
    (let ((outcome (hop! :on-chunk (lambda (octets)
                                     (declare (ignore octets))
                                     (incf calls)
                                     (funcall function)))))
      (observe label (list :signalled calls
                           :outcome (if (whole-answer? outcome) :whole-answer outcome)))
      (and (plusp calls) (whole-answer? outcome)))))

(defparameter *unnoticed*
  (list (passes-unnoticed? "(signal 'planted-notice)" (lambda () (signal 'planted-notice)))
        (passes-unnoticed? "(warn \"...\")"
                           (lambda ()
                             (let ((*error-output* (make-broadcast-stream)))
                               (warn "planted"))))))

(section "which conditions the callbacks' handler for ERROR covers")

(mapc (lambda (name)
        (observe (format nil "~S is an ERROR" name) (and (subtypep name 'error) t)))
      '(sb-sys:memory-fault-error sb-ext:timeout sb-sys:deadline-timeout
        warning storage-condition sb-kernel::heap-exhausted-error
        sb-sys:interactive-interrupt))

(verdict 12
         (if (and (every #'identity *contained*) (every #'identity *unnoticed*)) :pass :fail)
         (format nil "contained, cleaned up and next hop works:~{ ~(~A~) ~:[NO~;yes~]~}; signal and warn with no handler change nothing: ~:[NO~;yes~]; curl_multi_perform entered ~D, returned ~D; easy handles ~D created, ~D cleaned up, multi ~D and ~D"
                 (alexandria:mappend #'list *places* *contained*)
                 (every #'identity *unnoticed*)
                 *entered* *returned* *created* *cleaned*
                 *multis-created* *multis-cleaned*))
