(in-package #:konbini.lib.lifecycle)

;;; The two transition tables of ADR 0007, row for row.
;;;
;;; A row is (ID EVENT SOURCES TARGET . PLIST). SOURCES is a list of states.
;;; TARGET is a state, or :UNCHANGED where the record's Target cell says
;;; "unchanged". The PLIST holds what else a decision needs from the row:
;;;
;;;   :FAILURE? T     the row makes the exit status nonzero (application
;;;                   table only; the record lists these rows after the
;;;                   table)
;;;   :REQUIRES ...   a guard that the caller's inputs must meet
;;;
;;; The tables are transcribed from the record's transition tables, not from
;;; its matrices. The tests hold the matrices, so the two are compared.

(alexandria:define-constant +application-rows+
    '()
  :test #'equal
  :documentation "The application table, APP-01 to APP-19.")

(alexandria:define-constant +service-rows+
    '()
  :test #'equal
  :documentation "The service table, SVC-01 to SVC-19.")
