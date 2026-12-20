;;;; make spike NAME=lease-decisions
;;;;
;;;; Loads the candidate lease functions, the simulated worker and the four
;;;; callers, runs every row example, a smoke run for each caller and the
;;;; properties, and writes out/report.org. Set CALLER to load one caller
;;;; only (its examples and smoke run; no report file), and PROPERTIES=1 with
;;;; it to run the properties on that caller too:
;;;;
;;;;   scripts/guix-env sh -c 'CALLER=shimbun-fetch make spike NAME=lease-decisions'

(require "asdf")
(asdf:load-system "konbini.lib.test-support")

(defparameter cl-user::*spike-directory*
  (uiop:pathname-directory-pathname *load-truename*))

(dolist (file '("lib/leases.lisp" "lib/consumer.lisp" "lib/sim.lisp"))
  (load (merge-pathnames file cl-user::*spike-directory*)))

(in-package #:lease-decisions)

(defparameter *here* cl-user::*spike-directory*)

(defparameter *callers*
  '(("akaibu-refresh" :akaibu-refresh)
    ("shimbun-fetch" :shimbun-fetch)
    ("shimbun-retention" :shimbun-retention)
    ("koseki-deletion" :koseki-deletion))
  "File name in callers/ and the kind it defines.")

(defun chosen-callers ()
  (let ((one (uiop:getenv "CALLER")))
    (if (and one (string/= one ""))
        (or (remove one *callers* :key #'first :test-not #'string=)
            (progn (format t "~&no such caller: ~A~%" one) (uiop:quit 2)))
        *callers*)))

(defun load-callers! (callers)
  "Load each caller file that exists; return the entries that were loaded."
  (remove-if-not
   (lambda (caller)
     (let ((path (merge-pathnames (format nil "callers/~A.lisp" (first caller)) *here*)))
       (if (probe-file path)
           (progn (load path) t)
           (progn (format t "~&no caller yet: callers/~A.lisp~%" (first caller)) nil))))
   callers))

(defun run-example (example)
  "Two values: true when EXAMPLE passes, and the report of its failure."
  (destructuring-bind (kind id name thunk) example
    (declare (ignore kind id name))
    (handler-case (values (and (funcall thunk) t) "returned NIL")
      (error (condition) (values nil (princ-to-string condition))))))

(defun report-examples (kind stream)
  "Run KIND's examples; print one line each; return the number that failed."
  (let ((examples (reverse (remove kind *examples* :key #'first :test-not #'eq)))
        (failed 0))
    (dolist (example examples)
      (multiple-value-bind (passed? detail) (run-example example)
        (unless passed? (incf failed))
        (format stream "| ~A | ~A | ~:[FAIL: ~A~;pass~] |~%"
                (second example) (third example) passed? detail)))
    (let ((missing (set-difference (lease-rows kind) (mapcar #'second examples)
                                   :test #'string=)))
      (when missing
        (incf failed (length missing))
        (format stream "~%Rows with no example: ~{~A~^, ~}~%" (sort (copy-list missing) #'string<))))
    failed))

(defparameter *smoke-policy*
  (make-policy :lease-seconds 300 :attempt-limit 3 :backoff-base 60
               :backoff-cap 3600 :free-recovery-limit 2))

(defun smoke (kind nature)
  "Three fresh things of KIND with NATURE, run to the end by one worker with
two slots. Returns the outcomes, or :stuck."
  (let ((world (build-world (list kind kind kind) (list nature nature nature)
                            :policy *smoke-policy* :slots 2)))
    (if (run-out! world)
        (mapcar #'thing-outcome (world-things world))
        :stuck)))

(defun report-smoke (kind stream)
  "Every thing of a good run succeeds and every thing of a failing run
fails. Returns the number of runs that did not end so."
  (let ((good (smoke kind :good))
        (flaky (smoke kind :flaky)))
    (format stream "~%Smoke: all good -> ~S; all failing -> ~S~%" good flaky)
    (+ (if (equal good '(:succeeded :succeeded :succeeded)) 0 1)
       (if (equal flaky '(:failed :failed :failed)) 0 1))))

(defun report-misfits (kinds stream)
  (format stream "~%* Misfits~%~%| Caller | Row | Class | Misfit |~%|-~%")
  (dolist (misfit (reverse *misfits*))
    (when (member (first misfit) kinds)
      (format stream "| ~(~A~) | ~A | ~(~A~) | ~A |~%"
              (first misfit) (second misfit) (third misfit) (fourth misfit)))))

(defun report-callers (callers stream)
  "Print each caller's examples and smoke run; return the failure count."
  (let ((failures 0))
    (dolist (caller callers)
      (let ((kind (second caller)))
        (format stream "~%* Caller ~A~%~%| Row | Example | Result |~%|-~%" (first caller))
        (incf failures (report-examples kind stream))
        (incf failures (report-smoke kind stream))))
    (report-misfits (mapcar #'second callers) stream)
    (format stream "~%Caller failures: ~D~%" failures)
    failures))

(defun main ()
  (let* ((one? (plusp (length (or (uiop:getenv "CALLER") ""))))
         (callers (load-callers! (chosen-callers)))
         (properties (merge-pathnames "lib/properties.lisp" *here*)))
    (if one?
        (let ((failures (report-callers callers *standard-output*)))
          (when (plusp (length (or (uiop:getenv "PROPERTIES") "")))
            (load properties)
            (uiop:symbol-call '#:lease-decisions '#:report-properties
                              (mapcar #'second callers) *standard-output*))
          (uiop:quit (if (zerop failures) 0 1)))
        (let ((text (with-output-to-string (stream)
                      (format stream "#+title: Lease decisions: report~%~%")
                      (format stream "Written by =make spike NAME=lease-decisions=. Do not edit.~%")
                      (report-callers callers stream)
                      (when (probe-file properties)
                        (load properties)
                        (uiop:symbol-call '#:lease-decisions '#:report-properties
                                          (mapcar #'second callers) stream)))))
          (write-string text)
          (with-open-file (stream (merge-pathnames "out/report.org" *here*)
                                  :direction :output :if-exists :supersede)
            (write-string text stream))
          (uiop:quit 0)))))

(main)
