(in-package #:konbini.lib.lifecycle.tests)

;;; Construct before preflight (ADR 0007, "Order"). The walk uses the
;;; library's own decisions, not the matrix literal: from :new it follows
;;; every answer the library accepts, for both machines and every guard
;;; value, along simple paths (no state repeats on a path, so a path has at
;;; most 9 states and the recursion is at most 9 deep).

(defun order-guard-variants (state event)
  "The keyword argument lists to try for SERVICE-TRANSITION on EVENT."
  (case event
    (:start-service '((:preflight-passed? t) (:preflight-passed? nil)))
    (:release-error
     (mapcar (lambda (context) (list :release-context context))
             (case state
               (:preflighting +release-contexts+)
               (:starting '(:failure-release :abort-release))
               (t '(:failure-release)))))
    (t '(()))))

(defun order-edges (machine state)
  "Every accepted answer in STATE, as (EVENT GUARDS TARGET ROW-ID), one
edge for each event and guard value."
  (mappend
   (lambda (event)
     (mappend
      (lambda (guards)
        (let ((result (drive-pair machine state event guards)))
          (if (eq :row (first result))
              (list (list event guards (third result) (second result)))
              '())))
      (ecase machine
        (:application '(()))
        (:service (order-guard-variants state event)))))
   (ecase machine
     (:application +application-events+)
     (:service +service-events+))))

(defun order-paths (machine)
  "Every maximal simple path from :NEW, each the list of its states in order."
  (labels ((extend (path)
             (let* ((state (first path))
                    (next (remove-duplicates
                           (remove-if (lambda (target) (member target path))
                                      (mapcar #'third (order-edges machine state))))))
               (if (endp next)
                   (list (reverse path))
                   (mappend (lambda (target) (extend (cons target path))) next)))))
    (extend (list :new))))

(defun comes-after-its-predecessor? (state predecessor path)
  "True when STATE does not occur in PATH, or PREDECESSOR occurs before it."
  (let ((at (position state path)))
    (or (null at)
        (let ((before (position predecessor path)))
          (and before (< before at))))))

(defun order-violations (path)
  (remove-if (lambda (rule)
               (comes-after-its-predecessor? (first rule) (second rule) path))
             '((:preflighting :constructed)
               (:starting :preflighting)
               (:running :starting))))

(defun check-order-of (machine)
  (let ((paths (order-paths machine)))
    (is equal '()
        (remove-if (lambda (entry) (null (second entry)))
                   (mapcar (lambda (path) (list path (order-violations path))) paths)))
    (true (some (lambda (path) (member :running path)) paths))))

(define-test application-constructs-before-it-preflights
  (check-order-of :application))

(define-test service-constructs-before-it-preflights
  (check-order-of :service))

(define-test stopped-is-reachable
  (true (some (lambda (path) (member :stopped path)) (order-paths :application)))
  (true (some (lambda (path) (member :stopped path)) (order-paths :service))))

(define-test stopped-is-terminal
  (dolist (machine '(:application :service))
    (let ((edges (order-edges machine :stopped)))
      (true edges)
      (is equal '() (remove :stopped (mapcar #'third edges))))))

(defparameter *normal-application-path*
  '((:new :serve-starts () :constructed)
    (:constructed :construction-completes () :preflighting)
    (:preflighting :preflight-completes () :starting)
    (:starting :startup-completes () :running)
    (:running :signal-or-stop () :draining)
    (:draining :requests-drained () :stopping)
    (:stopping :resources-released () :stopped))
  "The normal path of the application, one (STATE EVENT GUARDS TARGET) a step.")

(defparameter *normal-service-path*
  '((:new :make-service () :constructed)
    (:constructed :preflight-service () :preflighting)
    (:preflighting :preflight-passes () :preflighting)
    (:preflighting :start-service (:preflight-passed? t) :starting)
    (:starting :start-completes () :running)
    (:running :drain-service () :draining)
    (:draining :stop-service () :stopping)
    (:stopping :resources-released () :stopped))
  "The normal path of a service, one (STATE EVENT GUARDS TARGET) a step.")

(defun normal-path-mismatches (machine path)
  (mappend (lambda (step)
             (destructuring-bind (state event guards target) step
               (let ((actual (drive-pair machine state event guards)))
                 (unless (and (eq :row (first actual)) (eq target (third actual)))
                   (list (list :state state :event event :expected target
                               :actual actual))))))
           path))

(define-test normal-application-path-is-accepted-event-by-event
  (is equal '() (normal-path-mismatches :application *normal-application-path*)))

(define-test normal-service-path-is-accepted-event-by-event
  (is equal '() (normal-path-mismatches :service *normal-service-path*)))
