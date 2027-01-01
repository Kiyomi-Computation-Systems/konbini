;;;; The codes of the events the application itself reports (ADR 0009 and ADR
;;;; 0007 on what is logged; MD-LIF-91). A service's log function refuses them, so
;;;; that a line that says what the application did was written by it. A test
;;;; reads the sources of this system and holds the list to them.

(in-package #:konbini.app)

(alexandria:define-constant +application-event-codes+
    '("application_running" "application_starting" "application_stopped"
      "authentication_unavailable" "backup_completed" "client_request_id"
      "command_failed" "command_interrupted" "configuration_invalid" "configuration_key"
      "configuration_problem" "database_verified" "deletion_participant_failed"
      "deletion_repaired" "deletions_reconciled" "deletions_to_repeat" "gc_pause"
      "heap_mismatch" "insecure_transport_allowed" "listener_stop_failed"
      "migration_completed" "origin_refused" "process_failed" "purge_completed"
      "purge_planned" "readiness_degraded"
      "readiness_recovered" "reconciliation_at_next_start" "recorded_subjects_counted" "recorded_subjects_purged" "request_busy" "request_completed" "request_failed"
      "response_write_failed" "restore_completed" "restore_planned" "server_answer_failed"
      "server_warning" "shutdown_started" "startup_refused" "thread_failed"
      "unknown_subject_data" "unknown_subjects_counted" "unknown_subjects_purged"
      "unknown_subjects_recorded"
      "unrecorded_deletions_counted" "unrecorded_deletions_recorded"
      "worker_failure" "worker_terminal")
  :test #'equal
  :documentation "Every event code this system reports, in alphabetical order.")

(defun application-event-code? (code)
  "True when CODE, a string, is an event code of the application's own."
  (check-type code string)
  (and (member code +application-event-codes+ :test #'string=) t))
