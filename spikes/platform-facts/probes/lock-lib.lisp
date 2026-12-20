;;;; Taking an advisory lock on a file, two ways. Used by lock-child.lisp, by
;;;; file-lock.lisp and by the standalone binary. Needs only SBCL.
;;;;
;;;;   :lockf  sb-posix:lockf with F_TLOCK: a POSIX record lock, owned by the
;;;;           process. This is what sb-posix offers.
;;;;   :flock  flock(2) with LOCK_EX|LOCK_NB, called through sb-alien: owned
;;;;           by the open file description. sb-posix has no binding for it.

(require "sb-posix")
(defpackage #:platform-facts.lock
  (:use #:cl)
  (:export #:open-lock-file #:try-lock #:hold-lock-command))
(in-package #:platform-facts.lock)

(defun open-lock-file (path)
  "A file descriptor on PATH, created empty if absent. lockf needs it open
for writing."
  (sb-posix:open path (logior sb-posix:o-creat sb-posix:o-rdwr) #o600))

(defun try-lock (fd kind)
  "Try to take the exclusive lock without waiting. Returns :locked, or
(:refused errno)."
  (ecase kind
    (:lockf
     (handler-case (progn (sb-posix:lockf fd sb-posix:f-tlock 0) :locked)
       (sb-posix:syscall-error (condition)
         (list :refused (sb-posix:syscall-errno condition)))))
    (:flock
     (if (zerop (sb-alien:alien-funcall
                 (sb-alien:extern-alien "flock" (function sb-alien:int sb-alien:int sb-alien:int))
                 fd 6))                 ; LOCK_EX | LOCK_NB
         :locked
         (list :refused (sb-alien:get-errno))))))

(defun hold-lock-command (path kind hold-seconds)
  "Take the lock, say so, hold it for HOLD-SECONDS, exit 0. Exit 7 at once if
the lock is refused."
  (let* ((start (get-internal-real-time))
         (fd (open-lock-file path))
         (result (try-lock fd kind))
         (milliseconds (round (* 1000 (- (get-internal-real-time) start))
                              internal-time-units-per-second)))
    (format t "~&lock: ~(~A~) ~S after ~D ms, pid ~D~%" kind result milliseconds (sb-posix:getpid))
    (finish-output)
    (cond ((eq result :locked) (sleep hold-seconds) 0)
          (t 7))))
