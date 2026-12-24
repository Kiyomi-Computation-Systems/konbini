(in-package #:konbini.lib.sqlite.tests)

;;; The cases of scripts/tests/doctor-test.sh, as a table, so that the Lisp
;;; rule and the shell rule cannot drift.
(defparameter *version-table*
  `(("3.51.3" . t) ("3.51.4" . t) ("3.52.0" . t) ("3.53.1" . t)
    ("3.100.0" . t) ("4.0.0" . t) ("3.50.7" . t) ("3.50.8" . t)
    ("3.44.6" . t) ("3.51.3.1" . t)
    ("3.51.0" . nil) ("3.51.2" . nil) ("3.50.6" . nil) ("3.44.5" . nil)
    ("3.49.9" . nil) ("3.45.0" . nil) ("3.39.3" . nil) ("2.8.17" . nil)
    ("" . nil) ("3.51" . nil) ("3.51.x" . nil) ("3.51.3; rm -rf /" . nil)
    (".51.3" . nil) ("3..3" . nil) ("3.51.3." . nil) ("3" . nil)
    (" 3.51.3" . nil) (,(format nil "3.51.~C" (code-char #x663)) . nil)))

(define-test version-rule-table
  (dolist (entry *version-table*)
    (is eq (cdr entry) (and (sqlite-version-supported? (car entry)) t)
        "version ~S" (car entry))))

(define-test version-rule-refuses-non-strings
  (false (sqlite-version-supported? nil))
  (false (sqlite-version-supported? 3.51))
  (false (sqlite-version-supported? '(3 51 3)))
  (false (sqlite-version-supported? #\3)))

(defun reference-supported? (major minor patch)
  (or (> major 3)
      (and (= major 3)
           (or (> minor 51)
               (and (= minor 51) (>= patch 3))
               (and (= minor 50) (>= patch 7))
               (and (= minor 44) (>= patch 6))))))

(define-test version-rule-property
  (true (check-property
         "sqlite-version-supported? agrees with the rule"
         (gen-tuple (gen-integer 0 5) (gen-integer 0 60) (gen-integer 0 12))
         (lambda (tuple)
           (destructuring-bind (major minor patch) tuple
             (eq (and (reference-supported? major minor patch) t)
                 (and (sqlite-version-supported?
                       (format nil "~D.~D.~D" major minor patch))
                      t)))))))

(define-test version-rule-ignores-a-fourth-group
  (true (check-property
         "a fourth group changes nothing"
         (gen-tuple (gen-integer 2 4) (gen-integer 40 55) (gen-integer 0 9)
                    (gen-integer 0 9))
         (lambda (tuple)
           (destructuring-bind (major minor patch extra) tuple
             (eq (and (sqlite-version-supported? (format nil "~D.~D.~D" major minor patch)) t)
                 (and (sqlite-version-supported?
                       (format nil "~D.~D.~D.~D" major minor patch extra))
                      t)))))))

(define-test the-loaded-library-is-supported
  (let ((version (loaded-sqlite-version)))
    (true (stringp version))
    (true (plusp (length version)))
    (true (sqlite-version-supported? version))
    (is string= version (check-sqlite-runtime!))))

(define-test an-unsupported-version-signals-with-the-version
  (handler-case (progn (check-sqlite-runtime! "3.51.0") (fail "no condition"))
    (sqlite-runtime-unsupported (condition)
      (is string= "3.51.0" (sqlite-runtime-unsupported-version condition))
      (true (search "3.51.0" (princ-to-string condition)))))
  (is string= "3.51.3" (check-sqlite-runtime! "3.51.3"))
  (fail (check-sqlite-runtime! "3.51") 'sqlite-runtime-unsupported)
  (fail (check-sqlite-runtime! nil) 'sqlite-runtime-unsupported))

;;; The join helper tells an aborted thread from a slow one.

(define-test join-outcome-tells-ended-abnormal-and-timed-out-apart
  (let ((*wait-limit-seconds* 1))
    (multiple-value-bind (result outcome)
        (join-outcome (sb-thread:make-thread (lambda () 42)))
      (is eq :ended outcome)
      (is = 42 result))
    (multiple-value-bind (result outcome)
        (join-outcome (sb-thread:make-thread (lambda () (sb-thread:abort-thread))))
      (is eq :abnormal outcome)
      (is eq nil result))
    (let* ((release (sb-thread:make-semaphore))
           (thread (sb-thread:make-thread (lambda () (sb-thread:wait-on-semaphore release) :late))))
      (is eq :timed-out (nth-value 1 (join-outcome thread)))
      (sb-thread:signal-semaphore release)
      (is eq :late (sb-thread:join-thread thread :timeout 10)))))

;;; ADR 0005, last acceptance criterion: every connection is opened through
;;; the version gate, which asks the loaded library, not a caller.

(defun call-with-reported-sqlite-version (version function)
  "Call FUNCTION while LOADED-SQLITE-VERSION answers VERSION to this thread
and to no other."
  (let ((konbini.lib.sqlite::*version-source* (lambda () version)))
    (funcall function)))

(defun gate-refusal-version (function)
  "The version a SQLITE-RUNTIME-UNSUPPORTED signalled by FUNCTION carries, or
NIL when FUNCTION signals none."
  (handler-case (progn (funcall function) nil)
    (sqlite-runtime-unsupported (condition)
      (sqlite-runtime-unsupported-version condition))))

(define-test the-reported-version-seam-takes-effect
  (let ((real (loaded-sqlite-version)))
    (call-with-reported-sqlite-version
     "3.51.0"
     (lambda ()
       (is string= "3.51.0" (loaded-sqlite-version))
       (is string= "3.51.0" (gate-refusal-version #'check-sqlite-runtime!))))
    (is string= real (loaded-sqlite-version))))

(define-test the-reported-version-seam-reaches-no-other-thread
  (let ((real (loaded-sqlite-version)))
    (call-with-reported-sqlite-version
     "3.51.0"
     (lambda ()
       (is string= "3.51.0" (loaded-sqlite-version))
       (is string= real
           (sb-thread:join-thread (sb-thread:make-thread #'loaded-sqlite-version)
                                  :timeout 10))))))

(define-test open-connection-asks-the-version-gate-and-opens-nothing
  (with-temporary-directory (directory)
    (let ((path (concatenate 'string directory "gate.db")))
      (call-with-reported-sqlite-version
       "3.51.0"
       (lambda ()
         (is string= "3.51.0"
             (gate-refusal-version (lambda () (open-connection! path :migration))))))
      (false (probe-file path) "no database file")
      (false (probe-file (concatenate 'string path "-wal")))
      (false (probe-file (concatenate 'string path "-shm")))
      ;; The gate is asked before the path is looked at: a path whose
      ;; directory is absent is refused for the version, not for the file.
      (call-with-reported-sqlite-version
       "3.51.0"
       (lambda ()
         (is string= "3.51.0"
             (gate-refusal-version
              (lambda ()
                (open-connection! (concatenate 'string directory "absent/gate.db")
                                  :migration))))))
      ;; With the real version the same call opens, so the refusal was the gate's.
      (close-connection! (open-connection! path :migration))
      (true (probe-file path)))))

(define-test the-pool-and-the-probe-open-through-the-version-gate
  (with-temporary-directory (directory)
    (let ((path (make-database directory)))
      (call-with-reported-sqlite-version
       "3.51.0"
       (lambda ()
         (is string= "3.51.0" (gate-refusal-version (lambda () (make-pool! path 1 1000))))
         (is string= "3.51.0"
             (gate-refusal-version (lambda () (open-readiness-probe! path)))))))))
