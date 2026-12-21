(in-package #:konbini.lib.lifecycle.tests)

;;; ADR 0007's two state and event matrices, held cell for cell.
;;;
;;; A matrix is a list with one entry per state row, in the record's order:
;;; (STATE CELL...), one CELL per event column, in the record's column order
;;; (the order of +APPLICATION-EVENTS+ and +SERVICE-EVENTS+).
;;;
;;; A cell is one of:
;;;   ("ID" TARGET)      the row that applies and its target state. The target
;;;                      :SAME stands for "unchanged": the state of the row.
;;;   :INVALID           the cell says invalid-lifecycle-transition
;;;   (:CANNOT-OCCUR "REASON")
;;;                      the cell says why the event cannot occur. Listed,
;;;                      never driven.
;;;   (:BY-GUARD (GUARDS ANSWER)...)
;;;                      a cell with two or more answers. GUARDS is a plist
;;;                      of the keyword arguments of SERVICE-TRANSITION, and
;;;                      ANSWER is a row or :INVALID.
;;;
;;; The expected targets of the row IDs come from the record's Target column.
;;; The library's tables are transcribed from the transition tables; these
;;; matrices are transcribed from the matrices; the tests compare the two.

(defparameter *application-matrix*
  '((:new
     ;; serve starts; Construction completes; Preflight completes; Startup completes
     ("APP-01" :constructed) :invalid :invalid :invalid
     ;; Failure; Startup deadline passes; Cleanup begins; Signal or stop
     ("APP-05" :failed) ("APP-06" :failed) :invalid ("APP-08" :stopping)
     ;; Admitted requests finish...; Every resource is released;
     ;; Shutdown deadline passes; Worker terminal condition
     :invalid :invalid (:cannot-occur "not yet set") (:cannot-occur "no worker exists"))
    (:constructed
     :invalid ("APP-02" :preflighting) :invalid :invalid
     ("APP-05" :failed) ("APP-06" :failed) :invalid ("APP-08" :stopping)
     :invalid :invalid (:cannot-occur "not yet set") (:cannot-occur "no worker exists"))
    (:preflighting
     :invalid :invalid ("APP-03" :starting) :invalid
     ("APP-05" :failed) ("APP-06" :failed) :invalid ("APP-08" :stopping)
     :invalid :invalid (:cannot-occur "not yet set") (:cannot-occur "no worker exists"))
    (:starting
     :invalid :invalid :invalid ("APP-04" :running)
     ("APP-05" :failed) ("APP-06" :failed) :invalid ("APP-08" :stopping)
     :invalid :invalid (:cannot-occur "not yet set") ("APP-17" :failed))
    (:running
     :invalid :invalid :invalid :invalid
     ("APP-10" :draining) (:cannot-occur "it no longer applies") :invalid ("APP-09" :draining)
     :invalid :invalid (:cannot-occur "not yet set") ("APP-10" :draining))
    (:draining
     :invalid :invalid :invalid :invalid
     ("APP-12" :same) (:cannot-occur "it no longer applies") :invalid ("APP-13" :same)
     ("APP-11" :stopping) :invalid ("APP-15" :stopped) ("APP-18" :same))
    (:stopping
     :invalid :invalid :invalid :invalid
     ("APP-12" :same) (:cannot-occur "it no longer applies") :invalid ("APP-13" :same)
     :invalid ("APP-14" :stopped) ("APP-15" :stopped) ("APP-18" :same))
    (:failed
     :invalid :invalid :invalid :invalid
     (:cannot-occur "no lifecycle step runs") (:cannot-occur "it no longer applies")
     ("APP-07" :stopping) ("APP-13" :same)
     :invalid :invalid (:cannot-occur "not yet set")
     (:cannot-occur "APP-07 leaves :failed at once, and the condition is APP-18 in :stopping"))
    (:stopped
     :invalid :invalid :invalid :invalid
     (:cannot-occur "no lifecycle step runs") (:cannot-occur "it no longer applies")
     :invalid ("APP-16" :same)
     :invalid :invalid :invalid ("APP-19" :same)))
  "The application matrix of ADR 0007, 9 state rows of 12 event cells.
Counted from the record: 34 driven cells, 57 invalid, 17 cannot-occur, no
two-answer cell (34 + 57 + 17 = 108 = 9 * 12).")

(defparameter *service-matrix*
  '((:new
     ;; make-service; preflight-service; Preflight passes; start-service; Start completes
     ("SVC-01" :constructed) (:cannot-occur "no service value") (:cannot-occur "no service value")
     (:cannot-occur "no service value") (:cannot-occur "no service value")
     ;; Failure: step error; release error; worker; initial report; readiness check
     (:cannot-occur "no service value") (:cannot-occur "no service value")
     (:cannot-occur "no service value") (:cannot-occur "no service value")
     (:cannot-occur "no service value")
     ;; Deadline passes, or the shutdown request is observed; drain-service;
     ;; stop-service; Every owned resource is released; Stop deadline passes
     (:cannot-occur "no service value") (:cannot-occur "no service value")
     (:cannot-occur "no service value") (:cannot-occur "no service value")
     (:cannot-occur "no service value"))
    (:constructed
     :invalid ("SVC-02" :preflighting) :invalid :invalid :invalid
     (:cannot-occur "no lifecycle step runs in this state")
     (:cannot-occur "no lifecycle step runs in this state")
     (:cannot-occur "no worker exists") (:cannot-occur "no worker exists")
     (:cannot-occur "checked only in :running")
     :invalid ("SVC-10" :same) ("SVC-12" :stopping) :invalid :invalid)
    (:preflighting
     :invalid :invalid ("SVC-03" :preflighting)
     ;; start-service: SVC-04 when "preflight passed" is recorded, else invalid
     (:by-guard ((:preflight-passed? t) ("SVC-04" :starting))
                ((:preflight-passed? nil) :invalid))
     :invalid
     ("SVC-06" :failed)
     ;; release error: SVC-06 (closing the bootstrap resource); SVC-06 or
     ;; SVC-07 (inside their release)
     (:by-guard ((:release-context :bootstrap-close) ("SVC-06" :failed))
                ((:release-context :failure-release) ("SVC-06" :failed))
                ((:release-context :abort-release) ("SVC-07" :failed)))
     (:cannot-occur "no worker exists") (:cannot-occur "no worker exists")
     (:cannot-occur "checked only in :running")
     ("SVC-07" :failed) ("SVC-10" :same) ("SVC-12" :stopping) :invalid :invalid)
    (:starting
     :invalid :invalid :invalid :invalid ("SVC-05" :running)
     ("SVC-06" :failed)
     ;; release error: SVC-06 or SVC-07 (inside their release)
     (:by-guard ((:release-context :failure-release) ("SVC-06" :failed))
                ((:release-context :abort-release) ("SVC-07" :failed)))
     ("SVC-18" :same) ("SVC-06" :failed) (:cannot-occur "checked only in :running")
     ("SVC-07" :failed) :invalid ("SVC-13" :stopping) :invalid :invalid)
    (:running
     :invalid :invalid :invalid :invalid :invalid
     (:cannot-occur "no step runs") (:cannot-occur "no step runs")
     ("SVC-08" :same) (:cannot-occur "made only in :starting") ("SVC-08" :same)
     :invalid ("SVC-09" :draining) ("SVC-11" :stopping) :invalid :invalid)
    (:draining
     :invalid :invalid :invalid :invalid :invalid
     (:cannot-occur "no check or acquisition runs") ("SVC-14" :same)
     ("SVC-19" :same) (:cannot-occur "made only in :starting")
     (:cannot-occur "checked only in :running")
     :invalid ("SVC-10" :same) ("SVC-11" :stopping) :invalid :invalid)
    (:stopping
     :invalid :invalid :invalid :invalid :invalid
     (:cannot-occur "no check or acquisition runs") ("SVC-14" :same)
     ("SVC-19" :same) (:cannot-occur "made only in :starting")
     (:cannot-occur "checked only in :running")
     :invalid ("SVC-10" :same) ("SVC-17" :same) ("SVC-15" :stopped) ("SVC-16" :stopped))
    (:failed
     :invalid :invalid :invalid :invalid :invalid
     (:cannot-occur "no lifecycle step runs in this state")
     (:cannot-occur "no lifecycle step runs in this state")
     ("SVC-19" :same) (:cannot-occur "made only in :starting")
     (:cannot-occur "checked only in :running")
     :invalid ("SVC-10" :same) ("SVC-12" :stopping) :invalid :invalid)
    (:stopped
     :invalid :invalid :invalid :invalid :invalid
     (:cannot-occur "no lifecycle step runs in this state")
     (:cannot-occur "no lifecycle step runs in this state")
     ("SVC-19" :same) (:cannot-occur "made only in :starting")
     (:cannot-occur "checked only in :running")
     :invalid ("SVC-10" :same) ("SVC-17" :same) :invalid :invalid))
  "The service matrix of ADR 0007, 9 state rows of 15 event cells. Counted
from the record: 35 driven cells, 3 two-answer cells ((:preflighting,
:start-service), (:preflighting, :release-error), (:starting,
:release-error)), 57 invalid, 40 cannot-occur (35 + 3 + 57 + 40 = 135 =
9 * 15). In :new, :make-service is the one event; the other 14 cannot occur.")

;;; Reading a cell

(defun answer-row? (answer)
  (and (consp answer) (stringp (first answer))))

(defun cell-kind (cell)
  (cond ((eq cell :invalid) :invalid)
        ((answer-row? cell) :driven)
        ((and (consp cell) (eq (first cell) :cannot-occur)) :cannot-occur)
        ((and (consp cell) (eq (first cell) :by-guard)) :two-answer)
        (t (error "Not a matrix cell: ~S" cell))))

(defun guard-sets (machine)
  "Every combination of guard inputs that MACHINE's decision takes. The
application's decision takes none."
  (ecase machine
    (:application (list '()))
    (:service
     (mappend (lambda (passed?)
                (mapcar (lambda (context)
                          (list :preflight-passed? passed?
                                :release-context context))
                        (cons nil +release-contexts+)))
              '(nil t)))))

(defun cell-scenarios (machine cell)
  "The list of (GUARDS ANSWER) pairs to drive for CELL. A cell with one
answer is driven under every combination of guard inputs, because the
answer does not depend on them: a row that accepts the event only under
some guard would otherwise pass unseen. A cell with two answers names its
own guards. A cannot-occur cell has none."
  (ecase (cell-kind cell)
    (:invalid (mapcar (lambda (guards) (list guards :invalid))
                      (guard-sets machine)))
    (:driven (mapcar (lambda (guards) (list guards cell))
                     (guard-sets machine)))
    (:cannot-occur '())
    (:two-answer (rest cell))))

;;; Driving the library

(defun drive-pair (machine state event guards)
  "Call the library for one pair. Return (:ROW ID TARGET), or (:INVALID
MACHINE STATE EVENT) read from the condition that was signalled."
  (handler-case
      (multiple-value-bind (target row-id)
          (ecase machine
            (:application (application-transition state event))
            (:service (apply #'service-transition state event guards)))
        (list :row row-id target))
    (invalid-lifecycle-transition (condition)
      (list :invalid
            (invalid-lifecycle-transition-machine condition)
            (invalid-lifecycle-transition-state condition)
            (invalid-lifecycle-transition-event condition)))))

(defun expected-for (machine state event answer)
  (if (eq answer :invalid)
      (list :invalid machine state event)
      (destructuring-bind (row-id target) answer
        (list :row row-id (if (eq target :same) state target)))))

(defun matrix-mismatches (machine matrix events)
  "The list of every driven scenario whose result differs from the matrix:
each a plist naming the state, the event, the guards, what the matrix
expects and what the library returned."
  (mappend
   (lambda (entry)
     (let ((state (first entry)))
       (mappend
        (lambda (event+cell)
          (destructuring-bind (event cell) event+cell
            (mappend
             (lambda (scenario)
               (destructuring-bind (guards answer) scenario
                 (let ((expected (expected-for machine state event answer))
                       (actual (drive-pair machine state event guards)))
                   (unless (equal expected actual)
                     (list (list :state state :event event :guards guards
                                 :expected expected :actual actual))))))
             (cell-scenarios machine cell))))
        (mapcar #'list events (rest entry)))))
   matrix))

(defun matrix-counts (matrix)
  "The count of each kind of cell, as a plist in a fixed order."
  (let ((counts (mapcar #'cell-kind (mappend #'rest matrix))))
    (flet ((count-of (kind) (count kind counts)))
      (list :driven (count-of :driven)
            :two-answer (count-of :two-answer)
            :invalid (count-of :invalid)
            :cannot-occur (count-of :cannot-occur)))))

;;; The shape of the tables

(define-test application-matrix-shape
  (is equal +lifecycle-states+ (mapcar #'first *application-matrix*))
  (is = 12 (length +application-events+))
  (is equal '() (remove 12 (mapcar (lambda (entry) (length (rest entry)))
                                   *application-matrix*)))
  (is = 9 (length *application-matrix*))
  (is equal '(:driven 34 :two-answer 0 :invalid 57 :cannot-occur 17)
      (matrix-counts *application-matrix*)))

(define-test service-matrix-shape
  (is equal +lifecycle-states+ (mapcar #'first *service-matrix*))
  (is = 15 (length +service-events+))
  (is equal '() (remove 15 (mapcar (lambda (entry) (length (rest entry)))
                                   *service-matrix*)))
  (is = 9 (length *service-matrix*))
  (is equal '(:driven 35 :two-answer 3 :invalid 57 :cannot-occur 40)
      (matrix-counts *service-matrix*)))

;;; Every cell

(define-test application-transitions-match-the-matrix
  (is equal '()
      (matrix-mismatches :application *application-matrix* +application-events+)))

(define-test service-transitions-match-the-matrix
  (is equal '()
      (matrix-mismatches :service *service-matrix* +service-events+)))

;;; The two cells that the verification plan names

(define-test stop-service-is-accepted-in-every-state-except-new
  (is equal '()
      (remove-if (lambda (state)
                   (eq :row (first (drive-pair :service state :stop-service '()))))
                 (remove :new +lifecycle-states+))))

(define-test drain-service-in-starting-signals
  (let ((condition (handler-case (progn (service-transition :starting :drain-service)
                                        nil)
                     (invalid-lifecycle-transition (condition) condition))))
    (true condition)
    (when condition
      (is eq :service (invalid-lifecycle-transition-machine condition))
      (is eq :starting (invalid-lifecycle-transition-state condition))
      (is eq :drain-service (invalid-lifecycle-transition-event condition)))))

;;; What the tables must not list
;;;
;;; The record's tables are complete: a pair with no row signals. A cell
;;; that says the event cannot occur has no row either, so the library
;;; signals for it too. Without this test a row could list an event in a
;;; state where the matrix says it cannot arise, and no driven cell would
;;; show it.

(defun rows-listed-for-cannot-occur-cells (machine matrix events)
  "Every cannot-occur cell of MATRIX for which the library answers with a
row, under any guard inputs: each a plist naming the state, the event, the
guards and the answer."
  (let ((guard-sets (guard-sets machine)))
    (mappend
     (lambda (entry)
       (let ((state (first entry)))
         (mappend
          (lambda (event+cell)
            (destructuring-bind (event cell) event+cell
              (when (eq :cannot-occur (cell-kind cell))
                (mappend
                 (lambda (guards)
                   (let ((actual (drive-pair machine state event guards)))
                     (when (eq :row (first actual))
                       (list (list :state state :event event :guards guards
                                   :actual actual)))))
                 guard-sets))))
          (mapcar #'list events (rest entry)))))
     matrix)))

(define-test no-application-row-is-listed-where-the-event-cannot-occur
  (is equal '()
      (rows-listed-for-cannot-occur-cells
       :application *application-matrix* +application-events+)))

(define-test no-service-row-is-listed-where-the-event-cannot-occur
  (is equal '()
      (rows-listed-for-cannot-occur-cells
       :service *service-matrix* +service-events+)))

(define-test a-release-error-before-running-needs-its-context
  ;; No context, and the bootstrap resource outside preflight, name no row.
  (is equal '(:invalid :service :preflighting :release-error)
      (drive-pair :service :preflighting :release-error '()))
  (is equal '(:invalid :service :starting :release-error)
      (drive-pair :service :starting :release-error '()))
  (is equal '(:invalid :service :starting :release-error)
      (drive-pair :service :starting :release-error
                  '(:release-context :bootstrap-close))))

(define-test no-pair-has-two-rows
  ;; Two rows for one pair is a defect of the table, whatever the inputs.
  (is equal '() (konbini.lib.lifecycle::%ambiguous-pairs)))

;;; Every row, and no way back

(defun every-answer (machine events)
  "Every (STATE TARGET ROW-ID) that the library gives for MACHINE, over every
state, event and combination of guard inputs."
  (mappend
   (lambda (state)
     (mappend
      (lambda (event)
        (mappend
         (lambda (guards)
           (let ((actual (drive-pair machine state event guards)))
             (when (eq :row (first actual))
               (list (list state (third actual) (second actual))))))
         (guard-sets machine)))
      events))
   +lifecycle-states+))

(defun row-ids (prefix)
  (mapcar (lambda (n) (format nil "~A-~2,'0D" prefix n))
          (alexandria:iota 19 :start 1)))

(define-test every-row-of-both-tables-answers-some-pair
  ;; ADR 0007 has APP-01 to APP-19 and SVC-01 to SVC-19. A row dropped from
  ;; the table and from the matrix above together would fail nothing else.
  (flet ((ids (machine events)
           (sort (remove-duplicates
                  (mapcar #'third (every-answer machine events))
                  :test #'string=)
                 #'string<)))
    (is equal (row-ids "APP") (ids :application +application-events+))
    (is equal (row-ids "SVC") (ids :service +service-events+))))

(defparameter *forward-order*
  '(:new :constructed :preflighting :starting :failed :running :draining
    :stopping :stopped)
  "The states in the order a component passes through them. :FAILED is left
only for :STOPPING, and is entered only before :RUNNING.")

(define-test no-row-leads-back-to-an-earlier-state
  ;; "A stopped or failed component is never started again." No row of
  ;; either table moves a component to a state it has already left.
  (flet ((backward (machine events)
           (remove-if-not
            (lambda (answer)
              (destructuring-bind (state target id) answer
                (declare (ignore id))
                (< (position target *forward-order*)
                   (position state *forward-order*))))
            (every-answer machine events))))
    (is equal '() (backward :application +application-events+))
    (is equal '() (backward :service +service-events+))))
