;;;; The participant port (Phase 3 plan, WP35; ADR 0002, "Deletion participants"; ADR 0012,
;;;; "Participants"): what a service's worker is given to reach a participant by its identifier. The
;;;; opening itself is participant-tests.lisp's. Helpers of this file are prefixed PP-.

(in-package #:konbini.app.tests)

;; This one passes: the identifiers are complete
(define-test pp-the-identifiers-are-those-of-the-profile-enabled-or-not
  ;; WATCHED: the names of the services in the place of the identifiers
  (is equal '("archives") (participant-identifiers (konbini.app.full:make-full-profile)))
  (is equal '() (participant-identifiers (ks-profile))))

(defun pp-application (koseki akaibu on-event)
  "A full application, not started, but that it has a plan: its one participant is disabled, so an opening
needs no running service."
  (let ((application (make-application (konbini.app.full:make-full-profile)
                                       (pt-configuration koseki akaibu +pt-off+)
                                       :on-event on-event
                                       :lock-function #'identity
                                       :listen-function (fk-null-listen-function))))
    (start-application! application)
    application))

(define-test pp-a-participant-is-reached-by-its-identifier-and-a-fault-tells-nothing
  ;; ADR 0012 AC 43, 44; ADR 0009 on what is logged. A disabled participant is purged and answers its
  ;; receipt; one that the build has not is not called; and an error of the purge is one event with the type
  ;; of the condition. THE DEFECT TO PLANT: the ERROR let through; its report in the event
  (pt-with-koseki (directory koseki)
    (let* ((akaibu (ctf-migrate! directory "akaibu"
                                 (konbini.service.fake-akaibu:fake-akaibu-registry)))
           (events '())
           (application (pp-application koseki akaibu
                                        (lambda (level code &rest fields)
                                          (push (list* level code fields) events)))))
      (unwind-protect
           (let ((port (make-participant-port application)))
             (flet ((ask (participant)
                      (multiple-value-list
                       (funcall port participant :subject +fixture-subject-id+
                                                 :operation +pt-operation+))))
               (is equal (list :purged (cons +fixture-subject-id+ +pt-operation+)) (ask "archives"))
               (is equal (list :already-purged (cons +fixture-subject-id+ +pt-operation+))
                   (ask "archives"))
               (is equal '(:not-in-build) (ask "reader"))
               (sb-int:encapsulate 'konbini.app::call-with-deletion-opening 'pp-fault
                                   (lambda (next &rest arguments)
                                     (declare (ignore next arguments))
                                     (error "canary-report")))
               (unwind-protect (is equal '(:unavailable "participant_error") (ask "archives"))
                 (sb-int:unencapsulate 'konbini.app::call-with-deletion-opening 'pp-fault))
               (let ((faults (remove "deletion_participant_failed" events
                                     :key #'second :test-not #'string=)))
                 (is = 1 (length faults))
                 (false (search "canary" (prin1-to-string faults))))))
        (stop-application! application)))))
