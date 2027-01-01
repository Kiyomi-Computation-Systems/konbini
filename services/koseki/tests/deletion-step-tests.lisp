(in-package #:konbini.service.koseki.tests)

;;;; What the deletion worker does next (WP35, WP37): src/deletion-step.lisp.

(define-test a-stall-leaves-the-lease-and-a-drain-gives-it-back
  ;; ADR 0007 AC 18, 21, 22; the state model, DEL-09, "applies only in drain".
  ;; WATCHED: a cancellation of either reason taken for a drain
  (let ((held (make-deletion-operation
               :id +deletion-id+ :state :leased :lease-token +deletion-token+
               :participants (list (make-deletion-participant :id "archives")))))
    (flet ((next (cancellation gate-open? &optional (operation held) (token +deletion-token+))
             (next-deletion-step :cancellation cancellation :gate-open? gate-open?
                                 :operation operation :token token :build +deletion-build+)))
      (is equal '(:leave) (next :stall t))
      (is equal '(:release) (next :drain nil))
      (is equal '(:leave) (next :drain nil nil nil))
      (is equal '(:forget) (next nil t held "another-token"))
      (is equal '(:wait) (next nil nil))
      (is equal '(:claim) (next nil t nil nil))
      (is equal '(:call "archives") (next nil t)))))

(defun step-participants (&rest statuses)
  "Participants with STATUSES, named a, b and so on."
  (let ((index -1))
    (mapcar (lambda (status)
              (make-deletion-participant :id (string (code-char (+ (char-code #\a) (incf index))))
                                         :status status))
            statuses)))

(defun step-next (operation &key cancellation (gate-open? t) (token +deletion-token+))
  (next-deletion-step :cancellation cancellation :gate-open? gate-open? :operation operation
                      :token token :build '("a" "b" "c")))

(defun step-operation (participants &key (state :leased)
                                      (lease-token (and (eq :leased state) +deletion-token+)))
  (make-deletion-operation :id +deletion-id+ :state state :lease-token lease-token
                           :participants participants))

(define-test the-next-participant-is-the-first-that-has-not-confirmed
  ;; ADR 0012, "Leases, retries, and blocking": one at a time, ascending. One that the build has not was
  ;; recorded at once, and another that it has not is asked for like any (AC 18).
  ;; WATCHED: the last one; a participant that is not in the build called again
  (flet ((next (&rest statuses) (step-next (step-operation (apply #'step-participants statuses)))))
    (is equal '(:call "a") (next :unacknowledged :unacknowledged :unacknowledged))
    (is equal '(:call "b") (next :acknowledged :unacknowledged :unacknowledged))
    (is equal '(:call "c") (next :acknowledged :not-in-build :unacknowledged))
    ;; outside the build, "d"
    (is equal '(:call "d") (next :acknowledged :acknowledged :acknowledged :unacknowledged))
    (is equal '(:finalize) (next :acknowledged :not-in-build :acknowledged))
    (is equal '(:finalize) (next))))

(define-test a-lease-that-is-not-the-workers-is-forgotten-and-never-released
  ;; decision 31; DEL-07. WATCHED: the tokens alone compared, of which NIL equals NIL; a drain that
  ;; releases what another runner has recovered
  (dolist (operation (list nil
                           (step-operation (step-participants :unacknowledged) :state :retry)
                           (step-operation (step-participants :acknowledged) :state :completed)
                           (step-operation (step-participants :unacknowledged) :lease-token "other")))
    (is equal '(:forget) (step-next operation))
    (is equal '(:forget) (step-next operation :gate-open? nil))
    (is equal '(:leave) (step-next operation :cancellation :drain))
    (is equal '(:leave) (step-next operation :cancellation :drain :gate-open? nil))
    (is equal '(:leave) (step-next operation :cancellation :stall)))
  (is equal '(:claim) (step-next nil :token nil))
  (is equal '(:claim) (step-next (step-operation (step-participants :unacknowledged) :state :retry)
                                 :token nil))
  (is equal '(:wait) (step-next nil :token nil :gate-open? nil)))
