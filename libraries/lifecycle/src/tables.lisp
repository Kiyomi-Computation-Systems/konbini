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
;;;   :REQUIRES (KEY VALUE ...)
;;;                   guards on the caller's inputs. :PREFLIGHT-PASSED? T
;;;                   needs that input true. :RELEASE-CONTEXT (C ...) needs
;;;                   the input to be one of the listed contexts.
;;;
;;; Two things depart from one entry for each ID. EVENT may be a list of
;;; events, for a row that answers more than one column of the matrix
;;; (APP-10, SVC-08). And an ID may have several adjacent entries, one for
;;; each combination of event, sources and guard, where the matrix splits
;;; the record's Failure event by kind (SVC-06, SVC-07).
;;;
;;; The tables are transcribed from the record's transition tables, not from
;;; its matrices. The tests hold the matrices, so the two are compared.

(alexandria:define-constant +application-rows+
    '(("APP-01" :serve-starts (:new) :constructed)
      ("APP-02" :construction-completes (:constructed) :preflighting)
      ("APP-03" :preflight-completes (:preflighting) :starting)
      ("APP-04" :startup-completes (:starting) :running)
      ("APP-05" :failure (:new :constructed :preflighting :starting) :failed
       :failure? t)
      ("APP-06" :startup-deadline-passes
       (:new :constructed :preflighting :starting) :failed :failure? t)
      ("APP-07" :cleanup-begins (:failed) :stopping)
      ("APP-08" :signal-or-stop (:new :constructed :preflighting :starting)
       :stopping)
      ("APP-09" :signal-or-stop (:running) :draining)
      ("APP-10" (:failure :worker-terminal-condition) (:running) :draining
       :failure? t)
      ("APP-11" :requests-drained (:draining) :stopping)
      ("APP-12" :failure (:draining :stopping) :unchanged :failure? t)
      ("APP-13" :signal-or-stop (:failed :draining :stopping) :unchanged)
      ("APP-14" :resources-released (:stopping) :stopped)
      ("APP-15" :shutdown-deadline-passes (:draining :stopping) :stopped
       :failure? t)
      ("APP-16" :signal-or-stop (:stopped) :stopped)
      ("APP-17" :worker-terminal-condition (:starting) :failed :failure? t)
      ("APP-18" :worker-terminal-condition (:draining :stopping) :unchanged
       :failure? t)
      ("APP-19" :worker-terminal-condition (:stopped) :stopped))
  :test #'equal
  :documentation "The application table, APP-01 to APP-19.")

(alexandria:define-constant +service-rows+
    '(("SVC-01" :make-service (:new) :constructed)
      ("SVC-02" :preflight-service (:constructed) :preflighting)
      ("SVC-03" :preflight-passes (:preflighting) :preflighting)
      ("SVC-04" :start-service (:preflighting) :starting
       :requires (:preflight-passed? t))
      ("SVC-05" :start-completes (:starting) :running)
      ("SVC-06" :step-error (:preflighting :starting) :failed)
      ("SVC-06" :initial-report-failure (:starting) :failed)
      ("SVC-06" :release-error (:preflighting :starting) :failed
       :requires (:release-context (:failure-release)))
      ("SVC-06" :release-error (:preflighting) :failed
       :requires (:release-context (:bootstrap-close)))
      ("SVC-07" :deadline-or-shutdown-request (:preflighting :starting)
       :failed)
      ("SVC-07" :release-error (:preflighting :starting) :failed
       :requires (:release-context (:abort-release)))
      ("SVC-08" (:worker-failure :readiness-check-failure) (:running)
       :unchanged)
      ("SVC-09" :drain-service (:running) :draining)
      ("SVC-10" :drain-service
       (:constructed :preflighting :failed :draining :stopping :stopped)
       :unchanged)
      ("SVC-11" :stop-service (:running :draining) :stopping)
      ("SVC-12" :stop-service (:constructed :preflighting :failed) :stopping)
      ("SVC-13" :stop-service (:starting) :stopping)
      ("SVC-14" :release-error (:draining :stopping) :unchanged)
      ("SVC-15" :resources-released (:stopping) :stopped)
      ("SVC-16" :stop-deadline-passes (:stopping) :stopped)
      ("SVC-17" :stop-service (:stopping :stopped) :unchanged)
      ("SVC-18" :worker-failure (:starting) :unchanged)
      ("SVC-19" :worker-failure (:draining :stopping :failed :stopped)
       :unchanged))
  :test #'equal
  :documentation "The service table, SVC-01 to SVC-19.")
