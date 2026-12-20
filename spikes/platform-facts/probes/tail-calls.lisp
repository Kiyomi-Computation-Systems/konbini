;;;; Tail calls: which compiler policies merge a tail call between separate
;;;; functions, and which declarations lose it under every policy
;;;; (AGENTS.md, "Compiler policy" and "Recursion and iteration").

(in-package #:platform-facts)

(section (format nil "Tail calls (~A)" (machine)))

(defparameter *depth* 1000000)

(defparameter *policies*
  '((:development (optimize (safety 3) (debug 2) (speed 0)))
    (:production  (optimize (speed 3) (safety 1) (debug 0)))
    (:debug-3     (optimize (safety 3) (debug 3) (speed 0)))))

(defun exhausts-the-stack? (function)
  "True if calling FUNCTION with *DEPTH* exhausts the control stack."
  (handler-case (progn (funcall function *depth*) nil)
    (storage-condition () t)))

(defun names (policy &rest stems)
  (mapcar (lambda (stem) (intern (format nil "~A/~A" stem policy) '#:platform-facts)) stems))

(defun define-case (policy-name policy kind)
  "Define the functions of one case under POLICY and return the entry point."
  (destructuring-bind (ping pong) (names policy-name (format nil "~A-PING" kind)
                                         (format nil "~A-PONG" kind))
    (let ((sb-ext:*evaluator-mode* :compile)
          (*error-output* (make-broadcast-stream)))
      (eval
       (ecase kind
         (:plain
          `(progn
             (defun ,ping (n) (declare ,policy) (if (zerop n) 0 (,pong (1- n))))
             (defun ,pong (n) (declare ,policy) (if (zerop n) 0 (,ping (1- n))))))
         (:nlet
          `(progn
             (defun ,pong (n) (declare (ignore n)) 0)
             (defun ,ping (n) (declare ,policy)
               (serapeum:nlet rec ((n n) (sum 0))
                 (if (zerop n) sum (rec (1- n) (1+ sum)))))))
         (:both-declared
          `(progn
             (declaim (ftype (function (integer) integer) ,ping ,pong))
             (defun ,ping (n) (declare ,policy) (if (zerop n) 0 (,pong (1- n))))
             (defun ,pong (n) (declare ,policy) (if (zerop n) 0 (,ping (1- n))))))
         (:one-declared
          `(progn
             (declaim (ftype (function (integer) integer) ,ping))
             (defun ,ping (n) (declare ,policy) (if (zerop n) 0 (,pong (1- n))))
             (defun ,pong (n) (declare ,policy) (if (zerop n) 0 (,ping (1- n))))))
         (:the-wrapped
          `(progn
             (defun ,ping (n) (declare ,policy) (if (zerop n) 0 (the integer (,pong (1- n)))))
             (defun ,pong (n) (declare ,policy) (if (zerop n) 0 (the integer (,ping (1- n))))))))))
    (symbol-function ping)))

(defparameter *kinds* '(:plain :nlet :both-declared :one-declared :the-wrapped))

(defparameter *table*
  (mapcar (lambda (entry)
            (destructuring-bind (policy-name policy) entry
              (cons policy-name
                    (mapcar (lambda (kind)
                              (let ((exhausted? (exhausts-the-stack?
                                                 (define-case policy-name policy kind))))
                                (observe (format nil "~(~A~), ~(~A~), ~:D calls deep"
                                                 policy-name kind *depth*)
                                         (if exhausted? :stack-exhausted :merged))
                                (cons kind (not exhausted?))))
                            *kinds*))))
          *policies*))

(defun merged? (policy kind) (cdr (assoc kind (cdr (assoc policy *table*)))))

(section "Verdicts")
(verdict "tail calls: merged between separate functions under the development policy"
         (if (merged? :development :plain) :confirmed :refuted))
(verdict "tail calls: merged between separate functions under the production policy"
         (if (merged? :production :plain) :confirmed :refuted))
(verdict "tail calls: not merged above debug 2"
         (if (merged? :debug-3 :plain) :refuted :confirmed))
(verdict "tail calls: nlet self-call merged under development and production"
         (if (and (merged? :development :nlet) (merged? :production :nlet)) :confirmed :refuted)
         (format nil "under debug 3 nlet is ~:[not merged~;merged~]" (merged? :debug-3 :nlet)))
(verdict "tail calls: a return type declared on one function of a group loses the tail call under every policy"
         (if (notany (lambda (policy) (merged? policy :one-declared)) '(:development :production))
             :confirmed :refuted))
(verdict "tail calls: a return type declared on every function of the group keeps it"
         (if (and (merged? :development :both-declared) (merged? :production :both-declared))
             :confirmed :refuted))
(verdict "tail calls: a tail call wrapped in THE is lost under every policy"
         (if (notany (lambda (policy) (merged? policy :the-wrapped)) '(:development :production))
             :confirmed :refuted))

(finish)
