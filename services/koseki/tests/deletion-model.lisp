;;;; The reference model of the deletion-work machine (the verification plan, "Independent executable
;;;; reference model"; the state model, DEL-01 to DEL-10). H writes it from the state model's text and never
;;;; from src/deletion-*.lisp. Two participants: archives in the build, reader first missing from it; one that
;;;; is dropped from the build after it confirmed; a limit of 2 and one free recovery.

(in-package #:konbini.service.koseki.deletion-model.tests)

(define-condition model-not-built (error) ()
  (:report "The model of the deletion-work machine is not built yet."))

(defun initial-work (&key participants build limit free-recovery-limit)
  "The state of the machine right after DEL-01, for a snapshot of PARTICIPANTS, the running BUILD, the LIMIT
of the failures and the FREE-RECOVERY-LIMIT."
  (declare (ignore participants build limit free-recovery-limit))
  (error 'model-not-built))

(defun run-work-command (state command)
  "The next state and the outcome of COMMAND, a list: a claim, each answer of the port, a finalization that
succeeds or fails, an expiry, a recovery by either runner, a drain, a stall, a restart in a new generation,
a resumption, a build that gains or loses reader, a lowered limit, the clock past a due time."
  (declare (ignore state command))
  (error 'model-not-built))
