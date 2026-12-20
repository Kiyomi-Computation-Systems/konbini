;;;; Shared by every probe of the platform-facts spike. Spike code: read it,
;;;; never reuse it (spikes/README.org).

(asdf:load-system "serapeum")
(require "sb-introspect")
(require "sb-posix")

(defpackage #:platform-facts
  (:use #:cl)
  (:export #:section #:observe #:verdict #:seconds-since #:now
           #:machine #:finish #:wait-until #:spawn #:probe-directory
           #:scratch-directory #:timed))
(in-package #:platform-facts)

(defparameter *probe-directory*
  (uiop:pathname-directory-pathname (or *load-truename* *default-pathname-defaults*)))

(defun probe-directory () *probe-directory*)

(defun machine ()
  (format nil "~A ~A, ~A" (lisp-implementation-type) (lisp-implementation-version)
          (machine-type)))

(defun now () (get-internal-real-time))

(defun seconds-since (start)
  (/ (- (get-internal-real-time) start) (float internal-time-units-per-second 1d0)))

(defun section (title)
  (format t "~&~%== ~A~%" title)
  (finish-output))

(defun observe (what value)
  "Print one observation and return VALUE."
  (format t "~&   ~A: ~S~%" what value)
  (finish-output)
  value)

(defun verdict (item status &optional (note ""))
  "STATUS is :confirmed, :refuted or :not-determined. RESULT.org quotes
these lines."
  (check-type status (member :confirmed :refuted :not-determined))
  (format t "~&VERDICT ~A | ~(~A~) | ~A~%" item status note)
  (finish-output)
  status)

(defun wait-until (predicate &key (timeout 10) (step 0.02))
  "Poll PREDICATE until it is true or TIMEOUT seconds pass. Returns its value."
  (let ((start (now)))
    (serapeum:nlet poll ()
      (let ((value (funcall predicate)))
        (cond (value value)
              ((> (seconds-since start) timeout) nil)
              (t (sleep step) (poll)))))))

(defun spawn (name function)
  (sb-thread:make-thread function :name name))

(defun scratch-directory (name)
  "An empty directory for one probe, under out/scratch/ (not committed)."
  (let ((directory (merge-pathnames (format nil "../out/scratch/~A/" name) *probe-directory*)))
    (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore)
    (ensure-directories-exist directory)
    (truename directory)))

(defmacro timed (&body body)
  "The values of BODY as a list, then the seconds it took."
  (let ((start (gensym "START")))
    `(let ((,start (now)))
       (let ((values (multiple-value-list (progn ,@body))))
         (values values (seconds-since ,start))))))

(defun finish ()
  (finish-output)
  (uiop:quit 0))
