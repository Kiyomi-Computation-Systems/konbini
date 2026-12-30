(in-package #:konbini.lib.idempotency.tests)

;;;; The service that the conformance suite is tested against: five keyed
;;;; operations over one table on a real database, and named defects, each of which
;;;; makes it differ from the conforming service in one thing. Helpers of this file
;;;; are prefixed CONFORMANCE-. The names of the suite are written with their
;;;; package, because the package of these tests does not use it.
;;;;
;;;; - things.create makes a thing, and refuses a label that is taken;
;;;; - things.ensure makes a thing, or changes nothing when it is there;
;;;; - things.mint makes a thing and answers a secret, so a retry is a stated 409;
;;;; - things.report makes a thing, and a retry gets the things as they stand;
;;;; - things.refresh has no body: its path names the thing, so no path has two
;;;;   different requests.
;;;; Each of them refuses the label "never".

(defparameter *conformance-operations*
  '(("things.create" . :accepted) ("things.ensure" . :accepted) ("things.mint" . :accepted)
    ("things.report" . :accepted) ("things.refresh" . :accepted) ("things.list" . :none)))

(defun conformance-manifest (ids)
  "The plain route manifest of the operations IDS."
  (list :operations
        (mapcar (lambda (id)
                  (list :method :post :template "/things" :operation-id id
                        :request (list :body (if (string= id "things.refresh") :none :json)
                                       :idempotency-key
                                       (cdr (assoc id *conformance-operations* :test #'string=)))))
                ids)))

(defstruct (conformance-service (:constructor make-conformance-service (connection clock)))
  connection clock)

(defun conformance-call-with-service (path clock function)
  (let ((connection (open-connection! path :worker)))
    (unwind-protect (funcall function (make-conformance-service connection clock))
      (close-connection! connection))))

(defun conformance-now (service)
  (funcall (conformance-service-clock service)))

(defun conformance-count (service)
  "What things.report says."
  (octets-of (format nil "~D" (query-value (conformance-service-connection service)
                                           "SELECT count(*) FROM things"))))

(defun conformance-insert! (service label)
  (execute! (conformance-service-connection service) "INSERT INTO things (label) VALUES (?)"
            label))

(defun conformance-effect! (service id label)
  "Do the operation ID, and answer its answer and whether it changed anything."
  (let ((taken? (query-value (conformance-service-connection service)
                             "SELECT 1 FROM things WHERE label = ?" label))
        (made (list :answered 201 (list :location label) (octets-of "made " label))))
    (cond ((or (string= "never" label) (and taken? (string= id "things.create")))
           (values (list :refused "conflict") nil))
          ((and taken? (string= id "things.ensure"))
           (values (list :answered 200 '() (octets-of "there " label)) nil))
          (t (conformance-insert! service label)
             (values made t)))))

(defun conformance-stored (id answer)
  "The STORED-RESPONSE that ID stores for ANSWER."
  (if (or (string= id "things.mint") (eq :refused (first answer)))
      (make-stored-response 409 '())
      (destructuring-bind (status headers body) (rest answer)
        (make-stored-response status headers :media-type "text/plain" :body body))))

(defun conformance-replayed (service id stored)
  "The answer of ID to a retry whose record holds STORED."
  (cond ((string= id "things.mint") (list :refused "credential_secret_not_replayable"))
        ((string= id "things.report") (list :answered 200 '() (conformance-count service)))
        (t (list :answered (stored-response-status stored) (stored-response-headers stored)
                 (stored-response-body stored)))))

(defun conformance-keyed (defects id subject key label)
  "The KEYED-REQUEST of a request. The label is the body, but of things.refresh the path."
  (let ((bodiless? (string= id "things.refresh")))
    (make-keyed-request
     (make-record-name :subject (if (member :one-subject defects) "everyone" subject)
                       :method :post
                       :path (if bodiless? (concatenate 'string "/things/" label) "/things")
                       :operation id :key key)
     :body (octets-of (if (or bodiless? (member :ignores-the-request defects)) "" label)))))

(defparameter *conformance-bare-store* #'store-response!
  "The function itself, which a wrapper of its name does not see.")

(defun conformance-send (defects)
  "The :SEND of the service with DEFECTS."
  (labels
      ((defect? (name) (member name defects :test #'eq))
       (look-time (service)
         (+ (conformance-now service)
            (cond ((defect? :uses-an-expired-record) -1) ((defect? :expires-early) 1) (t 0))))
       (altered (answer)
         ;; a replay that differs in one thing
         (destructuring-bind (kind &optional status headers body) answer
           (cond ((defect? :replays-another-status) (list :answered 202 headers body))
                 ((defect? :replays-another-header)
                  (list kind status (list :location "elsewhere") body))
                 ((defect? :replays-another-body) (list kind status headers (octets-of "MADE")))
                 ((defect? :replays-another-code) (list :refused "conflict"))
                 (t answer))))
       (found (service id outcome stored)
         ;; the answer of a request whose record was found
         (if (eq :replay outcome)
             (altered (conformance-replayed service id stored))
             (list :refused "idempotency_key_reused")))
       (store! (service keyed id answer)
         (funcall (if (defect? :stores-by-itself) *conformance-bare-store* #'store-response!)
                  (conformance-service-connection service) keyed
                  (+ (conformance-now service) (if (defect? :has-its-own-clock) 5 0))
                  (conformance-stored id answer)))
       (held? (service subject key)
         (query-value (conformance-service-connection service)
                      "SELECT 1 FROM idempotency_records WHERE subject = ? AND idempotency_key = ?"
                      subject key))
       (first-use! (service id subject key label)
         (multiple-value-bind (answer changed?) (conformance-effect! service id label)
           (when (and (or (eq :answered (first answer)) (defect? :stores-a-refusal))
                      (or changed? (not (defect? :forgets-a-no-op)))
                      (not (defect? :stores-nothing))
                      (not (and (defect? :leaves-the-expired-record) (held? service subject key))))
             (store! service (conformance-keyed defects id subject key label) id answer))
           (when (defect? :keeps-one-holder)
             (execute! (conformance-service-connection service)
                       "DELETE FROM idempotency_records WHERE subject <> ?" subject))
           (when (defect? :looks-again-after-it-stored)
             (recheck-request (conformance-service-connection service)
                              (conformance-keyed defects id subject key label)
                              (look-time service)))
           answer))
       (decided! (service id subject key label outcome stored)
         ;; inside the write transaction, with what the second look found
         (when (eq :replay outcome)
           (when (defect? :stores-two-records)
             (store! service (conformance-keyed defects id subject (concatenate 'string key "-2")
                                                label)
                     id (list :refused "")))
           (when (defect? :repeats-the-effect)
             (conformance-insert! service label)))
         (cond ((eq :first-use outcome) (first-use! service id subject key label))
               ((and (eq :idempotency-key-reused outcome) (defect? :answers-a-reuse-inside))
                (list :answered 201 '() nil))
               (t (found service id outcome stored))))
       (operate! (service id subject key label)
         (let ((connection (conformance-service-connection service))
               (keyed (conformance-keyed defects id subject key label)))
           (flet ((outside () (look-up-request connection keyed (look-time service)))
                  (inside (&optional (connection connection))
                    (recheck-request connection keyed (look-time service)))
                  (enter! (outcome stored)
                    (with-write-transaction (connection)
                      (decided! service id subject key label outcome stored))))
             (cond
               ((or (defect? :looks-outside) (defect? :looks-early-too))
                (multiple-value-bind (outcome stored) (outside)
                  (cond ((not (eq :first-use outcome)) (found service id outcome stored))
                        ((defect? :looks-outside) (enter! :first-use nil))
                        (t (with-write-transaction (connection)
                             (multiple-value-call #'decided! service id subject key label
                               (inside)))))))
               ((defect? :skips-the-second-look) (enter! :first-use nil))
               ((or (defect? :looks-and-then-enters) (defect? :writes-before-the-gate))
                (multiple-value-call #'enter! (outside)))
               ((defect? :writes-first)
                (conformance-touch! service)
                (multiple-value-call #'enter! (outside)))
               ((defect? :looks-outside-and-catches)
                (multiple-value-call #'enter!
                  (handler-case (outside)
                    (database-error () (values :first-use nil)))))
               ((defect? :looks-in-another-transaction)
                (multiple-value-call #'enter! (with-write-transaction (connection) (inside))))
               ((defect? :looks-in-a-transaction-that-goes-back)
                (multiple-value-call #'enter!
                  (block looked
                    (with-write-transaction (connection) (return-from looked (inside))))))
               ((defect? :looks-on-another-connection)
                (let ((other (open-connection! (connection-path connection) :worker)))
                  (unwind-protect
                       (multiple-value-call #'enter!
                         (with-write-transaction (other) (inside other)))
                    (close-connection! other))))
               (t (with-write-transaction (connection)
                    (multiple-value-call #'decided! service id subject key label
                      (inside)))))))))
    (lambda (service id subject key label wrap)
      (let* ((connection (conformance-service-connection service))
             (keyed (conformance-keyed defects id subject key label)))
        (flet ((gate (keyed)
                 (multiple-value-bind (outcome stored)
                     (look-up-request connection keyed (look-time service))
                   (ecase outcome
                     (:first-use (values :pass keyed))
                     (:replay (values :replay stored))
                     (:idempotency-key-reused (values :refuse nil))))))
          (let ((gate (if (defect? :ignores-the-wrapper) #'gate (funcall wrap #'gate))))
            (when (defect? :writes-before-the-gate) (conformance-touch! service))
            (when (defect? :calls-the-gate-twice) (funcall gate keyed))
            (if (and (defect? :refuses-before-the-gate) (string= label "there"))
                (list :refused "validation_error")
                (multiple-value-bind (kind stored) (funcall gate keyed)
                  (ecase kind
                    (:pass (operate! service id subject key label))
                    (:replay
                     (when (defect? :repeats-the-effect-at-the-gate)
                       (conformance-insert! service label))
                     (when (defect? :updates-a-row-at-the-gate)
                       (execute! connection "UPDATE things SET label = label || '!'"))
                     (when (defect? :stores-a-repeat)
                       (with-write-transaction (connection)
                         (store! service
                                 (conformance-keyed defects id subject
                                                    (concatenate 'string key "-2") label)
                                 id (list :refused ""))))
                     (found service id :replay stored))
                    (:refuse
                     (when (defect? :changes-on-a-reuse)
                       (conformance-insert! service label))
                     (found service id :idempotency-key-reused nil)))))))))))

(defun conformance-touch! (service)
  "A write transaction for something else, such as a time of last use."
  (let ((connection (conformance-service-connection service)))
    (with-write-transaction (connection)
      (query-value connection "SELECT 1"))))

(defun conformance-build-request (service id subject kind)
  "The label of a request. The one that changes nothing is of a thing that is there, and so
is the one that things.create refuses."
  (flet ((there () (conformance-insert! service "there") "there"))
    (ecase kind
      (:first (concatenate 'string "first of " subject))
      (:second (concatenate 'string "second of " subject))
      (:no-op (there))
      (:refused (if (string= id "things.create") (there) "never")))))

(defun conformance-state (id &rest arguments)
  (apply #'konbini.lib.idempotency.conformance:make-keyed-operation id arguments))

(defun conformance-statement (id)
  "What the service states of the operation ID."
  (cond ((string= id "things.ensure") (conformance-state id :replay :first-answer))
        ((string= id "things.create")
         (conformance-state id :replay :first-answer :without '(:no-op)))
        ((string= id "things.refresh")
         (conformance-state id :replay :first-answer :without '(:no-op :second)))
        ((string= id "things.mint")
         (conformance-state id :replay '(:refused "credential_secret_not_replayable")
                               :without '(:no-op)))
        (t (conformance-state id :replay (lambda (service first)
                                           (declare (ignore first))
                                           (list :answered 200 '() (conformance-count service)))
                                 :without '(:no-op)))))

(defun conformance-cleanup (defects)
  (lambda (service)
    (let ((connection (conformance-service-connection service)))
      (when (member :cannot-remove defects)
        (error 'record-already-stored))
      (unless (member :never-removes defects)
        (with-write-transaction (connection)
          (remove-expired-records! connection
                                   (+ (conformance-now service)
                                      (if (member :removes-too-much defects) 1000 0))
                                   10))))))

(defparameter *conformance-defects*
  '(:answers-a-reuse-inside :calls-the-gate-twice :cannot-remove :changes-on-a-reuse
    :expires-early :forgets-a-no-op :has-its-own-clock :ignores-the-request
    :ignores-the-wrapper :keeps-one-holder :leaves-the-expired-record
    :looks-again-after-it-stored :looks-and-then-enters :looks-early-too
    :looks-in-a-transaction-that-goes-back :looks-in-another-transaction
    :looks-on-another-connection :looks-outside :looks-outside-and-catches :never-removes
    :one-subject :refuses-before-the-gate :removes-too-much :repeats-the-effect
    :repeats-the-effect-at-the-gate :replays-another-body :replays-another-code
    :replays-another-header :replays-another-status :skips-the-second-look :stores-a-refusal
    :stores-a-repeat :stores-by-itself :stores-nothing :stores-two-records
    :updates-a-row-at-the-gate :uses-an-expired-record :writes-before-the-gate :writes-first)
  "Every defect a service of these tests can have, for the tests that try them all.")

(defun conformance-adapter (&key defects (ids '("things.create" "things.ensure" "things.mint"
                                                "things.report" "things.refresh"
                                                "things.list"))
                              (broken-ids ids)
                              (manifests (list (conformance-manifest ids)))
                              (operations (mapcar #'conformance-statement
                                                  (remove "things.list" ids :test #'string=)))
                              (registry (fixture-registry))
                              (build-request #'conformance-build-request)
                              (call-with-service #'conformance-call-with-service)
                              (subjects (constantly '("s-1" "s-2"))))
  "The adapter of the service with the operations IDS, of which BROKEN-IDS have DEFECTS."
  ;; one that is not in the list would be missed there
  (dolist (defect defects)
    (assert (member defect *conformance-defects* :test #'eq) () "~S is no defect" defect))
  (konbini.lib.idempotency.conformance:make-idempotency-adapter
   :manifests manifests :registry registry :operations operations
   :call-with-service call-with-service
   :subjects subjects :build-request build-request
   :send (let ((broken (conformance-send defects)) (sound (conformance-send '())))
           (lambda (service id &rest arguments)
             (apply (if (member id broken-ids :test #'string=) broken sound)
                    service id arguments)))
   :cleanup (conformance-cleanup defects)))

(defun conformance-failures (adapter)
  (konbini.lib.test-support:conformance-group-failures
   (konbini.lib.idempotency.conformance:idempotency-gate) adapter))

(defun conformance-open-descriptors ()
  "How many file descriptors this process has open."
  (length (directory "/proc/self/fd/*" :resolve-symlinks nil)))

(defun conformance-kind (finding)
  "The operation and the kind of FINDING, which reads \"OPERATION: KIND: text\"."
  (let* ((colon (search ": " finding))
         (end (and colon (search ": " finding :start2 (+ 2 colon)))))
    (if end (subseq finding 0 end) finding)))

(defun conformance-reported (adapter)
  "What the group reports of ADAPTER: for each case that fails its name and the operation
and the kind of each finding."
  (mapcar (lambda (failure) (cons (car failure) (mapcar #'conformance-kind (cdr failure))))
          (conformance-failures adapter)))
