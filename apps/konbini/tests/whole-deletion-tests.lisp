(in-package #:konbini.app.tests)

;;;; A whole deletion (Phase 3 plan, WP34 to WP37): asked for over HTTP, carried out by the deletion worker
;;;; of a started application in its own loop, and read over HTTP again. No test here calls a store
;;;; function of a deletion. The application is that of the full profile, whose one participant is the
;;;; fixture of the archives with a database of its own. The helpers are prefixed DJ-.

(defvar *dj-directory-name* (spine-directory-name)
  "The one directory of these tests, empty at each call of DJ-CALL.")

(alexandria:define-constant +dj-login+ "canary-login" :test #'string=)
(alexandria:define-constant +dj-display+ "Canary Display" :test #'string=)
(alexandria:define-constant +dj-items+ "/api/v1/archives/items" :test #'string=)

(defstruct (dj-world (:conc-name dj-) (:copier nil))
  "What a test of a whole deletion holds: the DIRECTORY of the two databases; the HASHER, which outlives one
application; and two cells, a list of one list, latest first: the EVENTS of every application, and the
ANSWERS of the participant, as the worker got them."
  (directory "" :read-only t)
  (hasher (make-ksi-hasher) :read-only t)
  (events (list '()) :read-only t)
  (answers (list '()) :read-only t))

(defun dj-koseki (world) (concatenate 'string (dj-directory world) "koseki.db"))
(defun dj-akaibu (world) (concatenate 'string (dj-directory world) "akaibu.db"))

(defun dj-answers-of (world)
  "The first value of each answer of the participant so far, in order."
  (reverse (car (dj-answers world))))

(defun dj-told (world code)
  "The events CODE so far, in order."
  (remove code (reverse (car (dj-events world))) :key #'second :test-not #'string=))

(defun dj-call (function)
  "Call FUNCTION with the DJ-WORLD of an empty directory."
  (call-with-spine-directory
   (lambda (directory)
     (let ((world (make-dj-world :directory directory)))
       (sb-int:encapsulate 'konbini.service.koseki:judge-purge-answer 'dj-answers
                           (lambda (next answer subject)
                             (sb-ext:atomic-push (first answer) (car (dj-answers world)))
                             (funcall next answer subject)))
       (unwind-protect (funcall function world)
         (sb-int:unencapsulate 'konbini.service.koseki:judge-purge-answer 'dj-answers))))
   *dj-directory-name*))

(defun dj-start (world function &optional pairs)
  "Call FUNCTION with an application that is started on the databases of WORLD, as they are, and its port;
then stop it."
  (ks-call-without-maintenance
   (lambda ()
     (ctf-call-with-application
      (dj-directory world) pairs function
      :authenticator nil :hasher (dj-hasher world)
      :on-event (lambda (level code &rest fields)
                  (sb-ext:atomic-push (list* level code fields) (car (dj-events world))))))))

(defun dj-people! (world application port)
  "Ada, an administrator, and a person whom she creates under +DJ-LOGIN+ and +DJ-DISPLAY+ with a key, so that
the stored answer holds both names; each with *KS-PASSWORD*, a session and an item of the archives. Three
values: the headers of Ada's session, the subject of the person and the headers of theirs."
  (let ((path (dj-koseki world))
        (phc (ksi-hash application)))
    (ksi-add-account! path +ksi-aki+ "ada" :phc phc)
    (ksx-administrator! path +ksi-aki+)
    (let ((ada (ks-session-headers port "ada")))
      (multiple-value-bind (status headers body)
          (ksc-post port (ks-keyed "make" ada) (ksc-body +dj-login+ :display-name +dj-display+))
        (declare (ignore headers))
        (is eql 201 status)
        (let ((subject (ksi-member body "id")))
          (kss-execute! path "INSERT INTO password_credentials (subject, phc, version) VALUES (?, ?, 1)"
                        subject phc)
          (let ((person (ks-session-headers port +dj-login+)))
            (dolist (headers (list ada person))
              (is eql 201 (ks-request port :post +dj-items+ :headers headers
                                                            :body "{\"title\":\"a\"}")))
            (values ada subject person)))))))

(defun dj-row (world statement)
  "The first row of STATEMENT on Koseki's database."
  (first (ks-rows (dj-koseki world) statement)))

(defun dj-await! (world state)
  "Wait until the one operation of WORLD is in STATE. The bound is for a worker that never gets there."
  (true (pp-with-database
         (dj-koseki world)
         (lambda (connection)
           (serapeum:nlet again ((tries 2400))
             (cond ((equal state (konbini.lib.sqlite:query-value
                                  connection "SELECT state FROM deletion_operations"))
                    t)
                   ((zerop tries) nil)
                   (t (sleep 0.025)
                      (again (1- tries)))))))
        "the operation is ~A" state))

(defun dj-operation (port ada id)
  "(STATE REASON (PARTICIPANT STATUS)) of the operation ID as an administrator reads it."
  (multiple-value-bind (status headers body) (ks-request port :get (ksx-operation id) :headers ada)
    (declare (ignore headers))
    (is eql 200 status)
    (let ((participants (ksi-member body "participants")))
      (is = 1 (length participants))
      (list (ksi-member body "state") (ksi-member body "reason")
            (list (konbini.lib.json:json-object-get (aref participants 0) "id")
                  (konbini.lib.json:json-object-get (aref participants 0) "status"))))))

(defun dj-tables (path)
  "Every row of every table of the database at PATH, as one text."
  (ksx-text
   (mapcar (lambda (row) (ks-rows path (format nil "SELECT * FROM ~A" (first row))))
           (ks-rows path "SELECT name FROM sqlite_schema WHERE type = 'table'"))))

(defun dj-gone! (world subject id)
  "Nothing of the person SUBJECT is left but what may be: the archives have Ada's item alone and one receipt,
Koseki has one tombstone and one completed operation ID, and no table and no event holds a name."
  (is equal (list (list +ksi-aki+) (list (cons subject id))) (pp-data (dj-akaibu world)))
  (is equal (list (list subject id)) (ks-rows (dj-koseki world) "SELECT subject, operation FROM tombstones"))
  (is equal (list id subject "completed" nil 0 nil)
      (dj-row world "SELECT id, subject, state, reason, process_recoveries, lease_token FROM deletion_operations"))
  (is equal (list (list subject id nil))
      (ks-rows (dj-koseki world) "SELECT subject, resource, actor FROM audit_events WHERE kind = 'deletion_finalized'"))
  (let ((texts (list (dj-tables (dj-koseki world)) (dj-tables (dj-akaibu world))
                     (prin1-to-string (car (dj-events world))))))
    (dolist (name (list +dj-login+ +dj-display+))
      (is equal '(nil nil nil) (mapcar (lambda (text) (search name text)) texts) "~A" name))))

(defun dj-carried-out! (world port ada subject id)
  "The deletion ID of SUBJECT, just accepted, is carried out, and what the world sees of it then."
  (dj-await! world "completed")
  (is equal '(:purged) (dj-answers-of world))
  (is equal (list "completed" :null (list "archives" "acknowledged")) (dj-operation port ada id))
  (dj-gone! world subject id)
  (is equal '("deletion_completed")
      (mapcar #'second (remove-if-not (lambda (event) (search "deletion" (second event)))
                                      (reverse (car (dj-events world))))))
  ;; the old password fails as that of a name that nobody ever had
  (flet ((sign-in (name)
           (multiple-value-call #'ksi-comparable (ks-sign-in port name *ks-password*))))
    (is eql 401 (first (sign-in +dj-login+)))
    (is equal (sign-in "nobody-at-all") (sign-in +dj-login+)))
  (multiple-value-bind (status headers body) (ks-request port :get (ksa-subject subject) :headers ada)
    (is eql 200 status)
    (is equal nil (ksi-header headers "etag"))
    (is equal (list subject "deleted") (list (ksi-member body "id") (ksi-member body "state"))))
  ;; the name is free, and who takes it is somebody else
  (multiple-value-bind (status headers body)
      (ksc-post port (ks-keyed "make" ada) (ksc-body +dj-login+ :display-name +dj-display+))
    (declare (ignore headers))
    (is eql 201 status)
    (false (equal subject (ksi-member body "id")))))

(define-test the-owner-s-deletion-is-carried-out-by-the-worker-and-leaves-no-name
  ;; ADR 0012 AC 2, 43, 49; ADR 0014 AC 4, 50. The key of the person's creation is good for a new request,
  ;; since its record went with them.
  ;; WATCHED: the records about the person kept; the account's row left; the login name in an event
  (dj-call
   (lambda (world)
     (dj-start
      world
      (lambda (application port)
        (multiple-value-bind (ada subject person) (dj-people! world application port)
          (multiple-value-bind (status headers body) (ksx-delete-own port person)
            (declare (ignore headers))
            (is eql 202 status)
            (dj-carried-out! world port ada subject (ksi-member body "operation_id")))))))))

(define-test an-administrator-s-deletion-is-carried-out-by-the-worker-and-leaves-no-name
  ;; As the one above, asked for by another: what the key of the request leaves goes too.
  ;; WATCHED: the records about the person kept
  (dj-call
   (lambda (world)
     (dj-start
      world
      (lambda (application port)
        (multiple-value-bind (ada subject) (dj-people! world application port)
          (multiple-value-bind (status headers body)
              (ks-request port :post (ksx-deletion-of subject) :headers (ks-keyed "delete" ada))
            (declare (ignore headers))
            (is eql 202 status)
            (dj-carried-out! world port ada subject (ksi-member body "operation_id")))))))))

(define-test a-participant-that-fails-blocks-the-deletion-until-an-administrator-resumes-it
  ;; DEL-04, DEL-10, DEL-06; ADR 0012 AC 17, 19, 45. The archives' own database refuses the purge, twice.
  ;; WATCHED: the failures kept at the resumption, so that the next failure would block at once; a failure
  ;; taken for a confirmation
  (dj-call
   (lambda (world)
     (dj-start
      world
      (lambda (application port)
        (multiple-value-bind (ada subject person) (dj-people! world application port)
          (kss-execute! (dj-akaibu world)
                        "CREATE TRIGGER stuck BEFORE DELETE ON items BEGIN SELECT RAISE(ABORT, 'no'); END")
          (let ((id (ksi-member (nth-value 2 (ksx-delete-own port person)) "operation_id")))
            (dj-await! world "blocked")
            (is equal '(:unavailable :unavailable) (dj-answers-of world))
            (destructuring-bind (state reason participant) (dj-operation port ada id)
              (is equal "blocked" state)
              (true (konbini.lib.logging:event-code? reason))
              (is equal '("archives" "unacknowledged") participant))
            (is equal '(1 1) (mapcar (lambda (code) (length (dj-told world code)))
                                     '("deletion_retry_scheduled" "deletion_blocked")))
            ;; nothing of the person is gone yet, and nobody comes in
            (is = 2 (length (first (pp-data (dj-akaibu world)))))
            (is equal '() (second (pp-data (dj-akaibu world))))
            (is eql 401 (ks-sign-in port +dj-login+ *ks-password*))
            (kss-execute! (dj-akaibu world) "DROP TRIGGER stuck")
            (is equal '(202) (ksx-code :post port (ksx-resumption-of id) (ks-keyed "again" ada)))
            (is equal '((0)) (ks-rows (dj-koseki world) "SELECT failures FROM deletion_participants"))
            (dj-await! world "completed")
            (is equal '(:unavailable :unavailable :purged) (dj-answers-of world))
            (dj-gone! world subject id)
            (is equal '("deletion_requested" "deletion_resumed" "deletion_finalized")
                (remove-if-not (lambda (kind) (search "deletion" kind))
                               (kso-kinds (dj-koseki world)))))))
      '(("koseki.deletion.max-attempts" . "2")
        ("koseki.deletion.retry-base-seconds" . "1"))))))

;;; A stop in the middle

(defun dj-held-in-purge (function)
  "Call FUNCTION with two functions while every purge, once it is done, waits before it answers: the first
waits for one to have come there, the second lets them go. They are let go in the end whatever happens."
  (let ((arrived (sb-thread:make-semaphore))
        (release (sb-thread:make-semaphore)))
    (flet ((let-go! () (sb-thread:signal-semaphore release 1000)))
      (sb-int:encapsulate 'konbini.app::call-with-deletion-opening 'dj-held
                          (lambda (next &rest arguments)
                            (multiple-value-prog1 (apply next arguments)
                              (sb-thread:signal-semaphore arrived)
                              (sb-thread:wait-on-semaphore release :timeout 60))))
      (unwind-protect
           (funcall function
                    (lambda () (true (sb-thread:wait-on-semaphore arrived :timeout 60)))
                    #'let-go!)
        (let-go!)
        (sb-int:unencapsulate 'konbini.app::call-with-deletion-opening 'dj-held)))))

(defun dj-await-gate! (application)
  "Wait until the shutdown of APPLICATION has begun, which closes every claim gate in the same step."
  (true (serapeum:nlet again ((tries 12000))
          (cond ((not (eq :running (application-state application))) t)
                ((zerop tries) nil)
                (t (sleep 0.005)
                   (again (1- tries)))))))

(define-test a-stop-in-a-purge-gives-the-lease-back-and-the-next-start-completes-it
  ;; ADR 0007, "Drain and leased work"; DEL-09; ADR 0012 AC 27. The stop comes while the archives are purged:
  ;; the confirmation is written down, nothing more is started, the lease is given back and nothing is
  ;; charged. The next process asks the archives nothing.
  ;; WATCHED: a drain that releases nothing; one that charges a failure; a finalization with the gate closed
  (dj-call
   (lambda (world)
     (let ((subject nil) (id nil))
       (dj-start
        world
        (lambda (application port)
          (multiple-value-bind (ada person-subject person) (dj-people! world application port)
            (declare (ignore ada))
            (setf subject person-subject)
            (dj-held-in-purge
             (lambda (await-purge! let-go!)
               (setf id (ksi-member (nth-value 2 (ksx-delete-own port person)) "operation_id"))
               (funcall await-purge!)
               (let ((stop (sb-thread:make-thread (lambda () (stop-application! application))
                                                  :name "dj stop")))
                 (dj-await-gate! application)
                 (funcall let-go!)
                 (is eq :stopped (sb-thread:join-thread stop :timeout 60 :default :never))))))
          ;; the worker ended within the bound: nothing is unreleased and no row records a failure
          (true (final-report-complete? (application-final-report application)))
          (is eql 0 (application-exit-status application))))
       (is equal (list "retry" nil nil nil 1 0 0)
           (dj-row world "SELECT state, reason, lease_token, lease_expires_at_ms, attempts, finalization_failures, process_recoveries FROM deletion_operations"))
       (is equal '(("acknowledged" 0))
           (ks-rows (dj-koseki world) "SELECT status, failures FROM deletion_participants"))
       (is equal '() (dj-told world "deletion_completed"))
       (dj-start world (lambda (application port)
                         (declare (ignore application port))
                         (dj-await! world "completed")))
       (is equal '(:purged) (dj-answers-of world))
       (is equal '() (dj-told world "deletion_recovered"))
       (dj-gone! world subject id)))))

;;; A crash after each step

(defun dj-copy! (from to)
  "Put the files of the two databases of the directory FROM, with their logs, into the directory TO, in the
place of those that are there: what a process that is killed now leaves."
  (dolist (name '("koseki.db" "akaibu.db"))
    (dolist (suffix '("" "-wal" "-shm"))
      (let ((old (concatenate 'string to name suffix)))
        (when (probe-file old) (delete-file old))))
    ;; the log after the file: what a checkpoint had moved meanwhile would be in both
    (dolist (suffix '("" "-wal"))
      (let ((file (concatenate 'string from name suffix)))
        (when (probe-file file)
          (uiop:copy-file file (concatenate 'string to name suffix)))))))

(defun dj-copying-after-each-commit (world function)
  "Call FUNCTION while the files of WORLD are copied after each commit of its deletion worker. The directories
of the copies, in order."
  (let ((copies '()))
    (sb-int:encapsulate
     'konbini.lib.sqlite:call-with-write-transaction 'dj-copies
     (lambda (next connection body)
       (multiple-value-prog1 (funcall next connection body)
         (when (and (search "worker deletion" (sb-thread:thread-name sb-thread:*current-thread*))
                    (not (konbini.lib.sqlite:connection-in-transaction? connection)))
           (let ((to (format nil "~Acrash-~D/" (dj-directory world) (length copies))))
             (ensure-directories-exist to)
             (dj-copy! (dj-directory world) to)
             (push to copies))))))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate 'konbini.lib.sqlite:call-with-write-transaction 'dj-copies))
    (reverse copies)))

(defun dj-left-by-crash (world)
  "What a crash has left: the state of the operation, the status of the archives, and the receipts."
  (append (dj-row world "SELECT state, status FROM deletion_operations JOIN deletion_participants ON operation = id")
          (list (length (second (pp-data (dj-akaibu world)))))))

(define-test a-crash-after-any-step-loses-nothing-and-nobody-is-purged-twice
  ;; ADR 0012 AC 26, 29 to 31; the plan's worked example. The files are copied after the admission and after
  ;; each commit of the worker, and a new application starts on each copy, whose lease has run out.
  ;; WATCHED: the acknowledgement written before the call, so that the archives are never asked; a receipt
  ;; that is no confirmation; no recovery at all
  (dj-call
   (lambda (world)
     (let ((subject nil) (id nil)
           (admitted (concatenate 'string (dj-directory world) "admitted/"))
           (steps '()))
       (ensure-directories-exist admitted)
       (dj-start
        world
        (lambda (application port)
          (multiple-value-bind (ada person-subject person) (dj-people! world application port)
            (declare (ignore ada))
            (setf subject person-subject
                  steps (dj-copying-after-each-commit
                         world
                         (lambda ()
                           (ksc-call-without-deletions
                            (lambda ()
                              (setf id (ksi-member (nth-value 2 (ksx-delete-own port person))
                                                   "operation_id"))
                              (dj-copy! (dj-directory world) admitted)))
                           (dj-await! world "completed")))))))
       (is equal
           ;; what was left, and what the archives answer to the next process
           '((("pending" "unacknowledged" 0) (:purged) ())
             (("leased" "unacknowledged" 0) (:purged) ("free"))
             (("leased" "unacknowledged" 1) (:already-purged) ("free"))
             (("leased" "acknowledged" 1) () ("free"))
             (("completed" "acknowledged" 1) () ()))
           (mapcar (lambda (copy)
                     (dj-copy! copy (dj-directory world))
                     (setf (car (dj-answers world)) '()
                           (car (dj-events world)) '())
                     (let ((left (dj-left-by-crash world)))
                       (kss-execute! (dj-koseki world)
                                     "UPDATE deletion_operations SET lease_expires_at_ms = lease_expires_at_ms - 3600000 WHERE lease_token IS NOT NULL")
                       (dj-start world (lambda (application port)
                                         (declare (ignore application port))
                                         (dj-await! world "completed")))
                       (dj-gone! world subject id)
                       (list left (dj-answers-of world)
                             (mapcar (lambda (event) (second (member "outcome" event :test #'equal)))
                                     (dj-told world "deletion_recovered")))))
                   (cons admitted steps)))))))

;;; A database is put back from before the deletion (WP38)

(defun dj-copy-one! (from to)
  "Put the database at FROM, which nobody has open, in the place of the one at TO."
  (dolist (suffix '("-wal" "-shm"))
    (uiop:delete-file-if-exists (concatenate 'string to suffix)))
  (uiop:copy-file from to))

(defun dj-deleted! (world)
  "A whole deletion on the databases of WORLD, which are copied before it is asked for, while no application
runs: the subject, the operation, and the headers of Ada's session. The events so far are forgotten."
  (let ((subject nil) (id nil) (ada nil) (person nil))
    (dj-start world (lambda (application port)
                      (multiple-value-setq (ada subject person) (dj-people! world application port))))
    (dolist (path (list (dj-koseki world) (dj-akaibu world)))
      (dj-copy-one! path (concatenate 'string path ".before")))
    (dj-start world (lambda (application port)
                      (declare (ignore application))
                      (setf id (ksi-member (nth-value 2 (ksx-delete-own port person)) "operation_id"))
                      (dj-await! world "completed")))
    (dj-gone! world subject id)
    (setf (car (dj-events world)) '()
          (car (dj-answers world)) '())
    (values subject id ada)))

(defun dj-repairs (world)
  "The fields of the events of the repairs, and then of their numbers, without the level."
  (mapcar #'cddr (append (dj-told world "deletion_repaired") (dj-told world "deletions_reconciled"))))

(define-test archives-put-back-from-before-a-deletion-are-purged-again-before-the-start-is-ready
  ;; ADR 0005, restore case 1; REC-03. Nothing is asked of the worker: the pass itself purges.
  ;; WATCHED: a pass that does nothing
  (dj-call
   (lambda (world)
     (multiple-value-bind (subject id) (dj-deleted! world)
       (dj-copy-one! (concatenate 'string (dj-akaibu world) ".before") (dj-akaibu world))
       (is equal (list (sort (list subject +ksi-aki+) #'string<) '()) (pp-data (dj-akaibu world)))
       (dj-start world (lambda (application port)
                         (is eq :running (application-state application))
                         (is eql 200 (ks-request port :get "/health/ready"))
                         (dj-gone! world subject id)))
       (is equal '() (dj-answers-of world))
       (is equal (list (list "action" "purged" "operation_id" id "participant" "archives")
                       '("readmitted" 0 "tombstones_recorded" 0 "purged" 1))
           (dj-repairs world))))))

(define-test a-koseki-put-back-from-before-a-deletion-deletes-the-account-again-through-the-worker
  ;; ADR 0005, restore case 2; KAC-11, REC-01. The receipt of the archives is the proof, and the worker of the
  ;; started application carries the new deletion to its tombstone. WATCHED: a pass that does nothing
  (dj-call
   (lambda (world)
     (multiple-value-bind (subject id ada) (dj-deleted! world)
       (dj-copy-one! (concatenate 'string (dj-koseki world) ".before") (dj-koseki world))
       (is equal '((2)) (ks-rows (dj-koseki world) "SELECT count(*) FROM accounts"))
       (dj-start
        world
        (lambda (application port)
          (declare (ignore application))
          (is eql 401 (ks-sign-in port +dj-login+ *ks-password*))
          (dj-await! world "completed")
          (let ((again (first (dj-row world "SELECT id FROM deletion_operations"))))
            (false (equal id again))
            (is equal (list "completed" :null (list "archives" "acknowledged")) (dj-operation port ada again))
            (is equal (list (list subject again))
                (ks-rows (dj-koseki world) "SELECT subject, operation FROM tombstones")))
          (is equal '((1)) (ks-rows (dj-koseki world) "SELECT count(*) FROM accounts"))
          (is eql 401 (ks-sign-in port +dj-login+ *ks-password*))))
       ;; the receipt that was there is the answer of the archives
       (is equal '(:already-purged) (dj-answers-of world))
       (is equal (list (cons subject id)) (second (pp-data (dj-akaibu world))))
       (is equal (list (list "action" "readmitted" "operation_id" id)
                       '("readmitted" 1 "tombstones_recorded" 0 "purged" 0))
           (dj-repairs world))))))

;;; With libargon2

(define-test an-own-deletion-costs-one-real-hash-and-settles-its-unit
  ;; ADR 0014, "Authentication budget": a wrong password keeps its unit and a deletion that succeeds gives its
  ;; own back, while the failures that were kept stay. Three fill the budget here. Real hashes: the start's,
  ;; the account's, and five verifications.
  ;; WATCHED: the unit of the accepted request kept; a second verification
  (ks-call-with-application
   (lambda (application port events path)
     (declare (ignore events))
     (ksi-add-account! path +ks-subject+ "hana" :phc (ksi-hash application))
     (let ((hana (ks-session-headers port "hana"))
           (hashes (list 0)))
       (flet ((costing (function)
                "The values of FUNCTION's request, its status first, and how many hashes it cost."
                (setf (car hashes) 0)
                (let ((status (values (funcall function))))
                  (list status (car hashes)))))
         (dolist (name '(konbini.service.koseki:verify-password konbini.service.koseki:hash-password))
           (sb-int:encapsulate name 'dj-hashes
                               (lambda (next &rest arguments)
                                 (sb-ext:atomic-incf (car hashes))
                                 (apply next arguments))))
         (unwind-protect
              (progn
                (dotimes (_ 2)
                  (is equal '(403 1)
                      (costing (lambda () (ksx-delete-own port hana "another password~~~")))))
                (is equal '(202 1) (costing (lambda () (ksx-delete-own port hana))))
                ;; two units are held, so there is room for one more failure and for no other
                (is equal '(401 1) (costing (lambda () (ks-sign-in port "hana" *ks-password*))))
                (is equal '(429 0) (costing (lambda () (ks-sign-in port "hana" *ks-password*)))))
           (dolist (name '(konbini.service.koseki:verify-password konbini.service.koseki:hash-password))
             (sb-int:unencapsulate name 'dj-hashes))))))
   '(("koseki.auth.max-failures-per-login-and-client" . "3"))))
