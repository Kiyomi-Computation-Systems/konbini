(in-package #:konbini.lib.test-support.tests)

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
;;; Declaring the callee's FTYPE with a return type makes SBCL check the
;;; returned value in the caller, which takes the call out of tail position:
;;; with such a declaration on COUNT-ODD-STEP the second test fails. Do not
;;; declaim a return type on a function that is tail-called a number of
;;; times proportional to its input.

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

(define-test development-policy-is-in-force
  ;; safety 3, debug 2, speed 0: the Makefile's DEV_POLICY.
  (is equal '(3 2 0) (compiled-policy)))

(define-test deep-recursion-with-nlet
  (is = 1000000 (count-down-with-nlet 1000000)))

(define-test deep-recursion-across-functions
  (is = 1000000 (count-even-step 1000000 0)))
