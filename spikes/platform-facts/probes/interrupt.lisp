;;;; A thread blocked in a SQLite call, and one blocked in an Argon2 hash:
;;;; can either be interrupted, and what happens if it is? ADR 0007 says
;;;; neither can be, and bounds each by its own timeout instead.

(asdf:load-system "sqlite")
(load (merge-pathnames "argon2-binding.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(in-package #:platform-facts)

(section (format nil "Interrupting blocked foreign calls (~A)" (machine)))

(defun tenths (seconds) (/ (round seconds 0.1) 10.0))

(defun run-blocked (name blocking-call interruption-kind &key (interrupt-after 1.0) (wait 12))
  "Run BLOCKING-CALL in a thread and interrupt it INTERRUPT-AFTER seconds in.
:FLAG runs a function that only records the time. :UNWIND makes the thread
exit. Returns when the interruption ran, when and how the thread ended."
  (let* ((start (now))
         (flag-at (list nil))
         (ended (list nil))
         (thread (spawn name
                        (lambda ()
                          (let ((normal? nil))
                            (unwind-protect
                                 (prog1 (funcall blocking-call) (setf normal? t))
                              (setf (first ended)
                                    (list (if normal? :returned :unwound)
                                          (tenths (seconds-since start))))))))))
    (sleep interrupt-after)
    (ecase interruption-kind
      (:flag (sb-thread:interrupt-thread
              thread (lambda () (setf (first flag-at) (tenths (seconds-since start))))))
      (:unwind (sb-thread:terminate-thread thread)))
    (let ((value (sb-thread:join-thread thread :default :no-value :timeout wait)))
      (list :interrupted-at interrupt-after
            :interruption-ran-at (first flag-at)
            :thread-ended (first ended)
            :value (if (stringp value) :a-phc-string value)))))

;;; ---------------------------------------------------------------- SQLite

(defparameter *directory* (scratch-directory "interrupt"))
(defparameter *path* (namestring (merge-pathnames "probe.db" *directory*)))

(defun open-connection (busy-timeout)
  (let ((db (sqlite:connect *path*)))
    (sqlite:execute-single db "PRAGMA journal_mode=WAL")
    (sqlite:execute-non-query db (format nil "PRAGMA busy_timeout=~D" busy-timeout))
    db))

(defparameter *holder* (open-connection 5000))
(sqlite:execute-non-query *holder* "create table t (n integer)")

(defun busy-wait (connection)
  "BEGIN IMMEDIATE against the holder's lock: blocks for the busy timeout."
  (lambda ()
    (handler-case (progn (sqlite:execute-non-query connection "BEGIN IMMEDIATE") :began)
      (sqlite:sqlite-error (condition) (sqlite:sqlite-error-code condition)))))

(defun try-with-timeout (name function &key (timeout 3))
  "FUNCTION's value, or :HUNG if it has not returned after TIMEOUT seconds."
  (sb-thread:join-thread
   (spawn name (lambda ()
                 (handler-case (funcall function)
                   (error (condition) (list :error (type-of condition)
                                            (princ-to-string condition))))))
   :default :hung :timeout timeout))

(section "SQLite: a 4-second busy wait, uninterrupted")
(sqlite:execute-non-query *holder* "BEGIN IMMEDIATE")
(defparameter *plain-connection* (open-connection 4000))
(defparameter *plain*
  (observe "no interruption"
           (let* ((start (now))
                  (value (funcall (busy-wait *plain-connection*))))
             (list :value value :seconds (tenths (seconds-since start))))))

(section "SQLite: the same wait, with an interruption that only records the time")
(defparameter *flag-connection* (open-connection 4000))
(defparameter *sqlite-flag* (observe "flag at 1.0 s" (run-blocked "sqlite flag" (busy-wait *flag-connection*) :flag)))
(verdict "sbcl: an interruption sent to a thread in a SQLite busy wait runs only when the call returns"
         (let ((ran-at (getf *sqlite-flag* :interruption-ran-at)))
           (cond ((null ran-at) :not-determined)
                 ((> ran-at 3.5) :confirmed)
                 (t :refuted)))
         (format nil "the interruption ran ~A s in; the wait still lasted ~A s and returned ~S"
                 (getf *sqlite-flag* :interruption-ran-at)
                 (second (getf *sqlite-flag* :thread-ended))
                 (getf *sqlite-flag* :value)))

(section "SQLite: the same wait, with the thread terminated")
(defparameter *victim-connection* (open-connection 4000))
(defparameter *sqlite-unwind*
  (observe "terminate-thread at 1.0 s"
           (run-blocked "sqlite unwind" (busy-wait *victim-connection*) :unwind)))
(verdict "sbcl: a thread in a SQLite busy wait cannot be made to exit before the call returns"
         (let ((ended (getf *sqlite-unwind* :thread-ended)))
           (cond ((null ended) :not-determined)
                 ((> (second ended) 3.5) :confirmed)
                 (t :refuted)))
         (format nil "the thread ~(~A~) ~A s in" (first (getf *sqlite-unwind* :thread-ended))
                 (second (getf *sqlite-unwind* :thread-ended))))
(sqlite:execute-non-query *holder* "COMMIT")
(defparameter *victim-reuse*
  (observe "the terminated thread's connection, used from another thread (3 s allowed)"
           (try-with-timeout "reuse" (lambda () (sqlite:execute-single *victim-connection* "select count(*) from t")))))
(defparameter *victim-write*
  (observe "a write on that connection"
           (try-with-timeout "reuse write"
                             (lambda ()
                               (sqlite:execute-non-query *victim-connection* "insert into t values (1)")
                               :written))))
(defparameter *victim-close*
  (observe "closing that connection"
           (try-with-timeout "close" (lambda () (sqlite:disconnect *victim-connection*) :closed))))
(defparameter *fresh*
  (observe "a fresh connection afterwards"
           (try-with-timeout "fresh" (lambda ()
                                       (let ((db (open-connection 1000)))
                                         (sqlite:execute-non-query db "insert into t values (2)")
                                         (prog1 (sqlite:execute-single db "select count(*) from t")
                                           (sqlite:disconnect db)))))))
(verdict "sbcl: a connection is still usable after its thread was terminated inside a SQLite call"
         (if (or (eq :hung *victim-reuse*) (eq :hung *victim-write*) (eq :hung *victim-close*)
                 (consp *victim-reuse*) (consp *victim-write*))
             :refuted :confirmed)
         (format nil "read ~S, write ~S, close ~S; one run, in a busy wait only: not evidence that it is safe in general"
                 *victim-reuse* *victim-write* *victim-close*))

;;; ---------------------------------------------------------------- Argon2

(defun long-hash ()
  ;; t=120 in place of 3: about forty times one sign-in hash.
  (argon2id-hash "correct horse battery staple" :t-cost 120))

(section "Argon2: a long hash, uninterrupted")
(defparameter *hash-seconds*
  (observe "seconds" (tenths (nth-value 1 (timed (long-hash))))))

(section "Argon2: the same hash, with an interruption that only records the time")
(defparameter *argon-flag* (observe "flag at 0.5 s" (run-blocked "argon flag" #'long-hash :flag :interrupt-after 0.5)))
(verdict "sbcl: an interruption sent to a thread in an Argon2 hash runs only when the hash returns"
         (let ((ran-at (getf *argon-flag* :interruption-ran-at)))
           (cond ((null ran-at) :not-determined)
                 ((> ran-at (* 0.8 *hash-seconds*)) :confirmed)
                 (t :refuted)))
         (format nil "the interruption ran ~A s in; the hash still ended ~A s in"
                 (getf *argon-flag* :interruption-ran-at)
                 (second (getf *argon-flag* :thread-ended))))

(section "Argon2: the same hash, with the thread terminated")
(sb-ext:gc :full t)
(defparameter *rss-before* (status-field "VmRSS"))
(defparameter *threads-before* (os-thread-count))
(defparameter *argon-unwind*
  (observe "terminate-thread at 0.5 s" (run-blocked "argon unwind" #'long-hash :unwind :interrupt-after 0.5)))
(sleep (+ 1 *hash-seconds*))
(sb-ext:gc :full t)
(defparameter *leak-mib* (round (- (status-field "VmRSS") *rss-before*) 1024))
(observe "resident memory growth once everything is quiet, MiB" *leak-mib*)
(observe "OS threads left over" (- (os-thread-count) *threads-before*))
(verdict "sbcl: a thread in an Argon2 hash cannot be made to exit before the hash returns"
         (let ((ended (getf *argon-unwind* :thread-ended)))
           (cond ((null ended) :not-determined)
                 ((> (second ended) (* 0.8 *hash-seconds*)) :confirmed)
                 (t :refuted)))
         (format nil "the thread ~(~A~) ~A s in" (first (getf *argon-unwind* :thread-ended))
                 (second (getf *argon-unwind* :thread-ended))))
(verdict "sbcl: terminating a thread inside an Argon2 hash frees the hash's memory"
         (if (> *leak-mib* 48) :refuted :confirmed)
         (format nil "~D MiB still resident afterwards" *leak-mib*))
(observe "a hash afterwards" (let ((encoded (argon2id-hash "x"))) (if (stringp encoded) :ok encoded)))

(finish)
