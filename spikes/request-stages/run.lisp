;;;; make spike NAME=request-stages
;;;;
;;;; Loads the stage function and the fake operations, runs every example
;;;; and writes out/report.org. Environment:
;;;;
;;;;   FILE=<name>   load lib/core.lisp and lib/<name>.lisp only and run that
;;;;                 file's examples (no report)

(require "asdf")
(asdf:load-system "serapeum")

(defparameter cl-user::*spike-directory*
  (uiop:pathname-directory-pathname *load-truename*))

(defparameter cl-user::*spike-files*
  '("core" "note" "revision" "two-transactions" "unauthenticated"))

(defparameter cl-user::*spike-one-file*
  (let ((name (uiop:getenv "FILE")))
    (and name (string/= name "") name)))

(when (and cl-user::*spike-one-file*
           (not (member cl-user::*spike-one-file* cl-user::*spike-files* :test #'string=)))
  (format t "~&no such file: ~A~%" cl-user::*spike-one-file*)
  (uiop:quit 2))

(dolist (name cl-user::*spike-files*)
  (let ((path (merge-pathnames (format nil "lib/~A.lisp" name) cl-user::*spike-directory*)))
    (when (and (probe-file path)
               (or (null cl-user::*spike-one-file*)
                   (member name (list "core" cl-user::*spike-one-file*) :test #'string=)))
      (load path))))

(in-package #:request-stages)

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

(defun write-report! (failed-count)
  (let ((path (merge-pathnames "out/report.org" *here*)))
    (ensure-directories-exist path)
    (with-open-file (stream path :direction :output :if-exists :supersede)
      (format stream "#+title: Request stages: report~%~%Written by =make spike NAME=request-stages=.~%~%")
      (format stream "| File | Stages | Example | Result |~%|-~%")
      (run-examples nil stream)
      (format stream "~%Example failures: ~D~%" failed-count))))

(let ((failed (run-examples cl-user::*spike-one-file* *standard-output*)))
  (format t "~&Example failures: ~D~%" failed)
  (unless cl-user::*spike-one-file*
    (write-report! failed))
  (uiop:quit (if (zerop failed) 0 1)))
