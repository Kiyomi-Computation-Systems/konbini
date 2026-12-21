;;;; make spike NAME=deletion-fence
;;;;
;;;; Loads the toy Koseki, the toy participants, the worker, reconciliation
;;;; and the driver; runs every example; then runs the driver and writes
;;;; out/report.org. Environment:
;;;;
;;;;   FILE=<name>   load lib/ up to and including lib/<name>.lisp and run
;;;;                 that file's examples only (no driver, no report)
;;;;   DEPTH=<n>     the longest sequence the driver explores (default in
;;;;                 lib/driver.lisp)

(require "asdf")
(asdf:load-system "serapeum")
(asdf:load-system "sqlite")

(defparameter cl-user::*spike-directory*
  (uiop:pathname-directory-pathname *load-truename*))

(defparameter cl-user::*spike-files*
  '("db" "participant" "koseki" "worker" "reconcile" "driver"))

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

(in-package #:deletion-fence)

(defparameter *here* cl-user::*spike-directory*)

(defun call-with-fresh-env (function)
  "Call FUNCTION with an environment in a new empty directory, removed after."
  (let ((directory (uiop:ensure-directory-pathname
                    (merge-pathnames (format nil "deletion-fence-~36R/" (random (expt 36 8)
                                                                                (make-random-state t)))
                                     (uiop:temporary-directory)))))
    (ensure-directories-exist directory)
    (unwind-protect (funcall function (make-env :directory directory))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun run-examples (file stream)
  "Run the examples of FILE, or all when FILE is NIL. Returns the number that
failed."
  (let ((failed 0))
    (dolist (example (reverse *examples*) failed)
      (destructuring-bind (owner rule title function) example
        (when (or (null file) (string= owner file))
          (let ((verdict (handler-case (progn (call-with-fresh-env function) "pass")
                           (error (condition)
                             (incf failed)
                             (let ((*print-pretty* nil))
                               (format nil "FAIL: ~A" condition))))))
            (format stream "| ~A | ~A | ~A | ~A |~%" owner rule title verdict)))))))

(let ((failed (run-examples cl-user::*spike-one-file* *standard-output*)))
  (format t "~&Example failures: ~D~%" failed)
  (cond (cl-user::*spike-one-file* (uiop:quit (if (zerop failed) 0 1)))
        ((fboundp 'run-driver!)
         (uiop:quit (funcall 'run-driver! *here* failed)))
        (t (uiop:quit (if (zerop failed) 0 1)))))
