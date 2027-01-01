;;;; The participant port (Phase 3 plan, WP35; ADR 0002, "Deletion participants"; ADR 0012,
;;;; "Participants"): what a service's worker is given to reach a participant by its identifier. The
;;;; opening itself is participant-tests.lisp's. Helpers of this file are prefixed PP-.

(in-package #:konbini.app.tests)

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
  ;; of the condition. WATCHED: the ERROR let through; its report in the event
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

;;; Every other answer

(defun pp-call-with-port (akaibu-name function &key (registry (konbini.service.fake-akaibu:fake-akaibu-registry)))
  "Call FUNCTION with a function that asks the port of an application, whose one participant is disabled
and has its database at the file AKAIBU-NAME of a new directory, and answers its values as a list; the path
of that database; and a function that answers the events of the application so far. The database has the
history of REGISTRY, or is not made when that is NIL."
  (pt-with-koseki (directory koseki)
    (let* ((akaibu (if registry
                       (ctf-migrate! directory akaibu-name registry)
                       (concatenate 'string directory akaibu-name ".db")))
           (events '())
           (application (pp-application koseki akaibu
                                        (lambda (level code &rest fields)
                                          (push (list* level code fields) events)))))
      (unwind-protect
           (let ((port (make-participant-port application)))
             (funcall function
                      (lambda (&optional (participant "archives"))
                        (multiple-value-list
                         (funcall port participant :subject +fixture-subject-id+
                                                   :operation +pt-operation+)))
                      akaibu
                      (lambda () (reverse events))))
        (stop-application! application)))))

(defun pp-call-with-purge (purge function)
  "Call FUNCTION while PURGE, a function of a connection, is called in the place of a participant's purge,
in the same opening."
  (sb-int:encapsulate 'konbini.app::call-with-deletion-opening 'pp-purge
                      (lambda (next application spec called)
                        (declare (ignore called))
                        (funcall next application spec purge)))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.app::call-with-deletion-opening 'pp-purge)))

(define-test pp-an-absent-database-is-acknowledged-and-is-not-made
  ;; ADR 0002, "Deletion participants". WATCHED: an absent file answered as unavailable
  (pp-call-with-port "akaibu"
                     (lambda (ask akaibu events)
                       (declare (ignore events))
                       (is equal '(:acknowledged-no-data) (funcall ask))
                       (false (probe-file akaibu)))
                     :registry nil))

(define-test pp-a-database-that-cannot-be-used-is-unavailable-with-a-closed-word
  ;; ADR 0012 AC 44, "a pending migration". WATCHED: a fixed reason in the place of the opening's
  (pp-call-with-port "akaibu"
                     (lambda (ask akaibu events)
                       (declare (ignore akaibu))
                       (is equal '(:unavailable "database_not_migrated") (funcall ask))
                       ;; it is the participant's state and no fault: the worker tells of it
                       (false (find "deletion_participant_failed" (funcall events)
                                    :key #'second :test #'string=)))
                     :registry (konbini.lib.sqlite:make-registry "akaibu" '())))

(define-test pp-a-storage-error-of-the-purge-is-its-word-and-no-fault
  ;; the Phase 3 plan, "From WP18". WATCHED: a DATABASE-ERROR taken for any other ERROR
  (pp-call-with-port
   "akaibu"
   (lambda (ask akaibu events)
     (declare (ignore akaibu))
     (dolist (row (list (list 'konbini.lib.sqlite:database-unavailable :reason :read-only)
                        (list 'konbini.lib.sqlite:database-busy)))
       (let ((answer (pp-call-with-purge
                      (lambda (connection)
                        (declare (ignore connection))
                        (apply #'error row))
                      ask)))
         (is equal (list :unavailable
                         (first (konbini.app::%database-reason (apply #'make-condition row))))
             answer)
         (true (konbini.lib.logging:event-code? (second answer)))))
     (false (find "deletion_participant_failed" (funcall events) :key #'second :test #'string=)))))

(define-test pp-an-answer-that-is-no-purges-is-a-fault-of-the-participant
  ;; a purge function that forgets its values must not pass for a purge. WATCHED: the answer
  ;; handed on as it is
  (pp-call-with-port
   "akaibu"
   (lambda (ask akaibu events)
     (declare (ignore akaibu))
     (is equal '(:unavailable "participant_error")
         (pp-call-with-purge (constantly nil) ask))
     (is equal '("participant" "archives" "operation_id" "condition")
         (remove +pt-operation+
                 (butlast (cddr (find "deletion_participant_failed" (funcall events)
                                      :key #'second :test #'string=)))
                 :test #'equal))
     ;; no subject in any event
     (false (search +fixture-subject-id+ (prin1-to-string (funcall events)))))))

(define-test pp-a-purge-that-fails-after-it-wrote-has-written-nothing-and-the-next-call-purges
  ;; WATCHED: a fault answered as a confirmation
  (pp-call-with-port
   "akaibu"
   (lambda (ask akaibu events)
     (declare (ignore akaibu events))
     (is equal '(:unavailable "participant_error")
         (pp-call-with-purge
          (lambda (connection)
            (konbini.lib.sqlite:with-write-transaction (connection)
              (funcall (service-spec-deletion-purge (pt-participant)) connection
                       :subject +fixture-subject-id+ :operation +pt-operation+)
              (error 'fk-error)))
          ask))
     (is equal (list :purged (cons +fixture-subject-id+ +pt-operation+)) (funcall ask)))))

(define-test pp-an-enabled-participant-that-is-not-running-is-not-called
  ;; ADR 0007, "Drain and leased work": not charged to it. WATCHED: PARTICIPANT-NOT-RUNNING
  ;; taken for any other ERROR
  (pt-call-with-enabled-participant
   (constantly 0) (constantly nil)
   (lambda (application)
     (let ((port (make-participant-port application)))
       (flet ((ask ()
                (multiple-value-list
                 (funcall port "archives" :subject +fixture-subject-id+
                                          :operation +pt-operation+))))
         (is equal '(:not-running) (ask))
         (start-application! application)
         ;; its purge, which answers NIL, is called now
         (is equal '(:unavailable "participant_error") (ask))
         (stop-application! application)
         (is equal '(:not-running) (ask)))))))

(define-test pp-the-port-of-an-operator-command-calls-nobody
  ;; WATCHED: an answer that confirms
  (is equal '(:not-running)
      (multiple-value-list (konbini.app::closed-participant-port
                            "archives" :subject +fixture-subject-id+ :operation +pt-operation+))))

;;; A whole deletion in a started application

(alexandria:define-constant +pp-deletion+ "0190f5a1-7c3e-7b21-9d44-00000000d002" :test #'string=)

(defun pp-with-database (path function)
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect (funcall function connection)
      (konbini.lib.sqlite:close-connection! connection))))

(defun pp-ask-for-deletion! (koseki)
  "An account of the fixture subject in the database at KOSEKI, as its deletion's admission leaves it, and the
operation, by this test's own SQL."
  (pp-with-database
   koseki
   (lambda (connection)
     (konbini.lib.sqlite:with-write-transaction (connection)
       (konbini.lib.sqlite:execute!
        connection
        "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, 'pp-login', 'pp-display', 'deletion-pending', 2, 1, 1)"
        +fixture-subject-id+)
       (konbini.lib.sqlite:execute!
        connection
        "INSERT INTO deletion_operations (id, subject, requested_by, state, attempts, finalization_failures, process_recoveries, next_due_ms, created_at_ms) VALUES (?, ?, 'owner', 'pending', 0, 0, 0, 1700000000000, 1700000000000)"
        +pp-deletion+ +fixture-subject-id+)))))

(defun pp-await-completed (koseki)
  "True once the operation in the database at KOSEKI is completed, or NIL after a minute: a bound for a worker
that never ends it. It looks once a second."
  (pp-with-database
   koseki
   (lambda (connection)
     (serapeum:nlet again ((tries 1200))
       (let ((state (konbini.lib.sqlite:query-value
                     connection "SELECT state FROM deletion_operations WHERE id = ?" +pp-deletion+)))
         (cond ((string= "completed" state) t)
               ((zerop tries) nil)
               (t (sleep 0.05)
                  (again (1- tries)))))))))

(defun pp-data (akaibu)
  "The subjects and the receipts that the database at AKAIBU holds."
  (list (pp-with-database akaibu (service-spec-deletion-subjects (pt-participant)))
        (pp-with-database akaibu (service-spec-deletion-receipts (pt-participant)))))

(define-test pp-the-worker-of-a-started-application-purges-an-enabled-and-a-disabled-participant
  ;; ADR 0012 AC 43, 44; ADR 0002, "Deletion participants". The application's own clock, gate and port, over
  ;; two real databases, and no name of the person in its events.
  ;; WATCHED: a port that calls nobody
  (flet ((check (koseki akaibu events)
           (pp-ask-for-deletion! koseki)
           (true (pp-await-completed koseki))
           (is equal (list '() (list (cons +fixture-subject-id+ +pp-deletion+))) (pp-data akaibu))
           (let ((told (prin1-to-string (funcall events))))
             (true (search "deletion_completed" told))
             (dolist (secret (list +fixture-subject-id+ "pp-login" "pp-display"))
               (false (search secret told))))))
    (call-with-spine-directory
     (lambda (directory)
       (let ((events '()))
         (ctf-call-with-application
          directory '()
          (lambda (application port)
            (declare (ignore application))
            (is eql 201 (hc-parse-response
                         (hc-exchange port (ct-request-text
                                            :post "/api/v1/archives/items"
                                            (ct-post-headers (ct-authorization))
                                            "{\"title\":\"a\"}")
                                      :timeout 30)))
            (check (concatenate 'string directory "koseki.db")
                   (concatenate 'string directory "akaibu.db")
                   (lambda () events)))
          :on-event (lambda (&rest event) (push event events))))))
    ;; its second database has an item, and its events go nowhere this test reads
    (pt-call-with-disabled-archives
     (lambda (application port akaibu)
       (declare (ignore application port))
       (is equal (list (list +fixture-subject-id+) '()) (pp-data akaibu))
       (check (concatenate 'string (directory-namestring akaibu) "koseki.db") akaibu
              (constantly '("deletion_completed")))))))
