(in-package #:konbini.service.koseki)

;;;; What the deletion worker does next (ADR 0007, "Drain and leased work"; DEL-02 to DEL-10). Pure.

(defun next-deletion-step (&key (cancellation (alexandria:required-argument :cancellation))
                             (gate-open? (alexandria:required-argument :gate-open?))
                             (operation (alexandria:required-argument :operation))
                             (token (alexandria:required-argument :token))
                             (build (alexandria:required-argument :build)))
  "The next step of the worker, a list. CANCELLATION is WORKER-CANCELLATION's answer: NIL, :DRAIN or
:STALL. GATE-OPEN? is the claim gate's. OPERATION is the DELETION-OPERATION that the worker holds, read
just now, and TOKEN the token it was claimed with; both are NIL when it holds none. The first that applies:

  cancelled for :STALL                              (:LEAVE): a lease is left as it is (ADR 0007 AC 21, 22)
  cancelled for :DRAIN, with a lease                (:RELEASE), and the next step is (:LEAVE)
  cancelled for :DRAIN, with none                   (:LEAVE)
  OPERATION is not leased with TOKEN                (:FORGET): another runner has recovered it
  the gate is closed, with a lease or without       (:WAIT): a held lease waits for the drain
  no lease                                          (:CLAIM)
  a lease, and a participant is unacknowledged      (:CALL PARTICIPANT): the first ascending, whether it is
                                                    in BUILD or not
  a lease, and none is                              (:FINALIZE)

A cancellation for :DRAIN of an OPERATION that is not leased with TOKEN is (:LEAVE): there is nothing to
release. An identifier of BUILD that the operation lacks has no (:CALL ...): the claim has added every one,
and FINALIZE-DELETION!'s own guard refuses such an operation."
  (declare (ignore build))
  (let ((held? (and token operation (eq :leased (deletion-operation-state operation))
                    (equal token (deletion-operation-lease-token operation)))))
    (ecase cancellation
      (:stall (list :leave))
      (:drain (if held? (list :release) (list :leave)))
      ((nil)
       (cond ((and token (not held?)) (list :forget))
             ((not gate-open?) (list :wait))
             ((not held?) (list :claim))
             (t (let ((next (find :unacknowledged (deletion-operation-participants operation)
                                  :key #'deletion-participant-status)))
                  (if next
                      (list :call (deletion-participant-id next))
                      (list :finalize)))))))))
