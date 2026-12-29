(in-package #:konbini.service.fake-koseki)

;;;; The budget of the sign-in: a stand-in for ADR 0014's "Authentication
;;;; budget", small enough to read at once. A key's window holds the attempts
;;;; that are in progress and those that failed.

(defconstant +attempt-limit+ 3
  "The units one key may hold in a window.")

(defconstant +attempt-window-ms+ 60000)

(defun reserve-attempt! (service key now)
  "Reserve a unit for KEY, any value EQUAL compares, at NOW, in milliseconds: NIL;
or, when the key's window holds +ATTEMPT-LIMIT+ of them, the seconds until the
window ends, and nothing is reserved. Safe from any thread."
  (check-type service fake-koseki)
  (check-type now integer)
  (sb-thread:with-mutex ((%attempts-mutex service))
    (destructuring-bind (start . units) (or (gethash key (%attempts service)) (cons now 0))
      (let ((left (- (+ start +attempt-window-ms+) now)))
        (cond ((not (plusp left))
               (setf (gethash key (%attempts service)) (cons now 1))
               nil)
              ((>= units +attempt-limit+) (ceiling left 1000))
              (t (setf (gethash key (%attempts service)) (cons start (1+ units)))
                 nil))))))

(defun refund-attempt! (service key)
  "Give back one unit of KEY."
  (check-type service fake-koseki)
  (sb-thread:with-mutex ((%attempts-mutex service))
    (let ((window (gethash key (%attempts service))))
      (when (and window (plusp (cdr window)))
        (setf (gethash key (%attempts service)) (cons (car window) (1- (cdr window)))))))
  (values))
