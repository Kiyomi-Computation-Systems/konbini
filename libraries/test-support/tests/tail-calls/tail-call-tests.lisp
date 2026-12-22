(in-package #:konbini.lib.test-support.tail-calls)

;;; AGENTS.md, "Compiler policy": a policy change that stops SBCL merging
;;; tail calls must fail the build.
;;;
;;; The two-function test is the one that guards the policy: it makes a
;;; million tail calls between separate functions, and exhausts the control
;;; stack unless SBCL merges them. Under (debug 3) it fails.
;;;
;;; The NLET test cannot fail on the policy. Serapeum expands a self-call in
;;; tail position into a jump, whatever the compiler does. It guards that
;;; property of the library instead.
;;;
;;; The last three tests pin a way to lose a tail call that no policy
;;; setting restores; see "Declared return types" below.

(defun count-down-with-nlet (count)
  "COUNT, counted down to zero by a self-call in tail position."
  (nlet next ((remaining count) (steps 0))
    (if (zerop remaining)
        steps
        (next (1- remaining) (1+ steps)))))

(defun count-even-step (remaining steps)
  "Half of a two-function state machine: tail-calls COUNT-ODD-STEP."
  (if (zerop remaining)
      steps
      (count-odd-step (1- remaining) (1+ steps))))

(defun count-odd-step (remaining steps)
  "The other half: tail-calls COUNT-EVEN-STEP."
  (if (zerop remaining)
      steps
      (count-even-step (1- remaining) (1+ steps))))

;;; The policy this file was compiled under, read from the compiler's own
;;; environment when the macro below expands.

(defmacro compiled-policy (&environment environment)
  "The (SAFETY DEBUG SPEED) qualities in force where this form is compiled."
  (let ((qualities (sb-cltl2:declaration-information 'optimize environment)))
    `'(,(second (assoc 'safety qualities))
       ,(second (assoc 'debug qualities))
       ,(second (assoc 'speed qualities)))))

(define-test the-announced-policy-is-in-force
  ;; scripts/sbcl-sealed.sh sets the policy and announces which in
  ;; SEALED_POLICY. This file must have been compiled under that one: a
  ;; fasl of the other policy, or a wrapper that sets a third, fails here.
  (let ((announced (uiop:getenv "SEALED_POLICY"))
        (expected (uiop:getenv "SEALED_EXPECTED_POLICY")))
    ;; `make test-production` says which policy it means to run under.
    (when expected
      (is equal expected announced))
    (is equal
        (cond ((equal announced "development") '(3 2 0))
              ((equal announced "production") '(1 0 3))
              (t (list :no-known-policy-announced announced)))
        (compiled-policy))))

(define-test deep-recursion-with-nlet
  (is = 1000000 (count-down-with-nlet 1000000)))

(define-test deep-recursion-across-functions
  (is = 1000000 (count-even-step 1000000 0)))

;;; Declared return types
;;;
;;; A function whose return type is declared checks its own result. Its last
;;; call is then not a tail call, unless the callee's declared return type
;;; already satisfies the check. The same goes for a call wrapped in THE.
;;; This holds under the development, production and default policies alike.
;;; So, in a group of functions that tail-call each other (AGENTS.md,
;;; "Recursion and iteration"): declare a return type on all of them or on
;;; none, and never wrap a tail call in THE.
;;;
;;; The tests below run each case a million calls deep. Two must exhaust the
;;; control stack and one must not. If an SBCL upgrade changes any of them,
;;; the rule in AGENTS.md is out of date.

(defun exhausts-the-stack? (function)
  "True when calling FUNCTION, a function of no arguments, runs out of
control stack; false when it returns."
  (handler-case (progn (funcall function) nil)
    (storage-condition () t)))

;; Only one of the pair has a declared return type.
(declaim (ftype (function (integer integer) integer) one-declared-odd-step))

(defun one-declared-even-step (remaining steps)
  "Tail-calls ONE-DECLARED-ODD-STEP. Its own return type is not declared."
  (if (zerop remaining)
      steps
      (one-declared-odd-step (1- remaining) (1+ steps))))

(defun one-declared-odd-step (remaining steps)
  "Calls ONE-DECLARED-EVEN-STEP last, then checks that result against its
own declared return type: not a tail call."
  (if (zerop remaining)
      steps
      (one-declared-even-step (1- remaining) (1+ steps))))

;; Both have the same declared return type.
(declaim (ftype (function (integer integer) integer)
                both-declared-even-step both-declared-odd-step))

(defun both-declared-even-step (remaining steps)
  "Tail-calls BOTH-DECLARED-ODD-STEP, whose declared return type is its own."
  (if (zerop remaining)
      steps
      (both-declared-odd-step (1- remaining) (1+ steps))))

(defun both-declared-odd-step (remaining steps)
  "Tail-calls BOTH-DECLARED-EVEN-STEP, whose declared return type is its
own."
  (if (zerop remaining)
      steps
      (both-declared-even-step (1- remaining) (1+ steps))))

;; Neither is declared, but one wraps its last call in THE.
(defun the-wrapped-even-step (remaining steps)
  "Calls THE-WRAPPED-ODD-STEP last, inside THE: not a tail call."
  (if (zerop remaining)
      steps
      (the integer (the-wrapped-odd-step (1- remaining) (1+ steps)))))

(defun the-wrapped-odd-step (remaining steps)
  "Tail-calls THE-WRAPPED-EVEN-STEP."
  (if (zerop remaining)
      steps
      (the-wrapped-even-step (1- remaining) (1+ steps))))

(define-test a-return-type-declared-on-one-function-loses-the-tail-call
  (true (exhausts-the-stack? (lambda () (one-declared-even-step 1000000 0)))))

(define-test a-return-type-declared-on-every-function-keeps-the-tail-call
  (is = 1000000 (both-declared-even-step 1000000 0)))

(define-test a-tail-call-wrapped-in-the-is-not-a-tail-call
  (true (exhausts-the-stack? (lambda () (the-wrapped-even-step 1000000 0)))))
