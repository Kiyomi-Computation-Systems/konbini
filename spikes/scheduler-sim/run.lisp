;;;; make spike NAME=scheduler-sim
;;;;
;;;; Loads the simulation, runs every example, then runs the experiments
;;;; and writes out/report.org. Environment:
;;;;
;;;;   FILE=<name>   load lib/ up to and including lib/<name>.lisp and run
;;;;                 that file's examples only (no experiments, no report)
;;;;   QUICK=1       shorter experiments, for a first look

(require "asdf")
(asdf:load-system "serapeum")

(defparameter cl-user::*spike-directory*
  (uiop:pathname-directory-pathname *load-truename*))

(defparameter cl-user::*spike-files*
  '("core" "fetch" "pass" "scheduler" "experiments"))

(defparameter cl-user::*spike-one-file*
  (let ((name (uiop:getenv "FILE")))
    (and name (string/= name "") name)))

(when (and cl-user::*spike-one-file*
           (not (member cl-user::*spike-one-file* cl-user::*spike-files* :test #'string=)))
  (format t "~&no such file: ~A~%" cl-user::*spike-one-file*)
  (uiop:quit 2))

(dolist (name cl-user::*spike-files*)
  (let ((path (merge-pathnames (format nil "lib/~A.lisp" name) cl-user::*spike-directory*)))
    (when (probe-file path)
      (load path)))
  (when (equal name cl-user::*spike-one-file*)
    (return)))

(in-package #:scheduler-sim)

(defparameter *here* cl-user::*spike-directory*)

(defun run-examples (file stream)
  "Run the examples of FILE, or all when FILE is NIL. Returns the number that
failed."
  (let ((failed 0))
    (dolist (example (reverse *examples*) failed)
      (destructuring-bind (owner rule title function) example
        (when (or (null file) (string= owner file))
          (let ((verdict (handler-case (progn (funcall function) "pass")
                           (error (condition)
                             (incf failed)
                             (let ((*print-pretty* nil))
                               (format nil "FAIL: ~A" condition))))))
            (format stream "| ~A | ~A | ~A | ~A |~%" owner rule title verdict)))))))

(let ((failed (run-examples cl-user::*spike-one-file* *standard-output*)))
  (format t "~&Example failures: ~D~%" failed)
  (cond (cl-user::*spike-one-file* (uiop:quit (if (zerop failed) 0 1)))
        ((fboundp 'run-experiments!)
         (uiop:quit (funcall 'run-experiments! *here* failed)))
        (t (uiop:quit (if (zerop failed) 0 1)))))
