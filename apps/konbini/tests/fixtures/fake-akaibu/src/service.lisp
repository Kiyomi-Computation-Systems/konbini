(in-package #:konbini.service.fake-akaibu)

;;;; The service: its value, its registry, its lifecycle and its items. Every
;;;; mutable thing is a slot of the instance. It has no worker.

(defun fake-akaibu-registry ()
  "The migration registry of the service, a fresh value on each call:
0001-items, which creates the table items and its child item_revisions;
0002-idempotency-records and 0003-deletion-receipts, version 1 of the fragments of
konbini.lib.idempotency and konbini.lib.deletion (ADR 0005, \"Library migration
fragments\"). Each digest is written out, so that a changed statement is seen."
  (konbini.lib.sqlite:make-registry
   "fake-akaibu"
   (list (konbini.lib.sqlite:make-migration
          "0001-items"
          '("CREATE TABLE items (id TEXT PRIMARY KEY, subject TEXT NOT NULL, title TEXT NOT NULL, note TEXT, revision INTEGER NOT NULL, created_at TEXT NOT NULL, UNIQUE (subject, title))"
            "CREATE TABLE item_revisions (item_id TEXT NOT NULL REFERENCES items (id), revision INTEGER NOT NULL, title TEXT NOT NULL, PRIMARY KEY (item_id, revision))")
          "51186eb2e08cc2617acf6b6cdfaef8e887adcc862c2a296ea88cb959fc754226")
         (konbini.lib.sqlite:make-migration
          "0002-idempotency-records"
          (konbini.lib.sqlite:migration-fragment-statements
           (konbini.lib.idempotency:idempotency-fragment) 1)
          "9d17d1e44146d11e25372640f48f7898325d787a188a3bc19b42e807c3caaac2")
         (konbini.lib.sqlite:make-migration
          "0003-deletion-receipts"
          (konbini.lib.sqlite:migration-fragment-statements
           (konbini.lib.deletion:deletion-receipt-fragment) 1)
          "0722ddd56472fbd19eba3bb7d01eb14456e5618939b103111a6991d8da83d8fc"))))

(defun fake-akaibu-declarations (name)
  "The key declarations the service owns besides the database keys, owned by
NAME: none."
  (check-type name string)
  '())

(defclass fake-akaibu ()
  ((path :initarg :path :reader %path)
   (pool-size :initarg :pool-size :reader %pool-size)
   (checkout-timeout-ms :initarg :checkout-timeout-ms :reader %checkout-timeout-ms)
   (readiness-timeout-ms :initarg :readiness-timeout-ms :reader %readiness-timeout-ms)
   (wall-clock :initarg :wall-clock :reader %wall-clock)
   (log-event :initarg :log-event :reader %log-event)
   (pool :initform nil :accessor %pool)
   (probe :initform nil :accessor %probe))
  (:documentation "A service value. The pool and the readiness probe are set
while it is started and NIL otherwise."))

(defun %slice-value (slice name suffix)
  "The value of the key NAME.SUFFIX in SLICE, a list of (KEY . VALUE) pairs."
  (let* ((key (concatenate 'string name suffix))
         (entry (assoc key slice :test #'string=)))
    (unless entry
      (error 'type-error :datum slice :expected-type `(cons (cons (eql ,key) t) list)))
    (cdr entry)))

(defun make-fake-akaibu (&key name configuration process-generation (wall-clock (constantly 0))
                           (log-event (constantly nil)) &allow-other-keys)
  "A service named NAME from CONFIGURATION, the slice of its keys as
CONFIG-SLICE returns it, WALL-CLOCK and LOG-EVENT, which only its operator command
uses. It has no side effect: no file, connection or thread."
  (check-type name string)
  (check-type configuration list)
  (check-type process-generation string)
  (check-type wall-clock function)
  (check-type log-event function)
  (flet ((value (suffix) (%slice-value configuration name suffix)))
    (make-instance 'fake-akaibu
                   :wall-clock wall-clock :log-event log-event
                   :path (value ".database.path")
                   :pool-size (value ".database.pool-size")
                   :checkout-timeout-ms (value ".database.checkout-timeout-ms")
                   :readiness-timeout-ms (value ".database.readiness-timeout-ms"))))

;;; The lifecycle protocol (ADR 0007)

(defmethod konbini.lib.lifecycle:preflight-service! ((service fake-akaibu) context)
  (konbini.lib.lifecycle:check-operation! context)
  (let ((connection (konbini.lib.sqlite:open-connection! (%path service) :verifier)))
    (unwind-protect
         (let ((state (konbini.lib.sqlite:database-history-state
                       connection (fake-akaibu-registry))))
           (unless (eq state :current)
             (error 'fake-akaibu-history-not-current :state state)))
      (konbini.lib.sqlite:close-connection! connection)))
  (values))

(defmethod konbini.lib.lifecycle:start-service! ((service fake-akaibu) context ledger)
  (konbini.lib.lifecycle:check-operation! context)
  (let ((pool (konbini.lib.sqlite:make-pool! (%path service) (%pool-size service)
                                             (%checkout-timeout-ms service))))
    (setf (%pool service) pool)
    (konbini.lib.lifecycle:record-handle!
     ledger :request-pool
     (lambda ()
       (setf (%pool service) nil)
       (konbini.lib.sqlite:close-pool! pool))))
  (konbini.lib.lifecycle:check-operation! context)
  (let ((probe (konbini.lib.sqlite:open-readiness-probe! (%path service))))
    (setf (%probe service) probe)
    (konbini.lib.lifecycle:record-handle!
     ledger :readiness-probe
     (lambda ()
       (setf (%probe service) nil)
       (konbini.lib.sqlite:close-readiness-probe! probe))))
  (values))

(defmethod konbini.lib.lifecycle:service-health ((service fake-akaibu) &optional context)
  (let ((pool (%pool service))
        (probe (%probe service)))
    (if (and pool probe)
        (let ((answer (konbini.lib.sqlite:check-database-readiness
                       pool probe
                       (if context
                           (konbini.lib.lifecycle:operation-remaining-ms context)
                           (%readiness-timeout-ms service))
                       (%readiness-timeout-ms service))))
          (cond ((not (eq answer :ready))
                 (konbini.lib.lifecycle:make-health :reasons (list answer)))
                ;; a pool never replaces a lost connection
                ((plusp (konbini.lib.sqlite:pool-lost-count pool))
                 (konbini.lib.lifecycle:make-health :ready? t :degraded? t
                                                    :reasons '(:pool-shrunken)))
                (t (konbini.lib.lifecycle:make-health :ready? t))))
        (konbini.lib.lifecycle:make-health :reasons '(:not-started)))))

(defmethod konbini.lib.lifecycle:drain-service! ((service fake-akaibu))
  (values))

(defmethod konbini.lib.lifecycle:stop-service! ((service fake-akaibu) context)
  (declare (ignore context))
  (values))

;;; The items. Every one belongs to a subject, and no function shows or changes an item
;;; of another

(defstruct (item (:constructor %make-item (id title note revision created-at))
                 (:copier nil))
  "One item. NOTE is a string or NIL. REVISION counts the writes of the item."
  (id "" :type string :read-only t)
  (title "" :type string :read-only t)
  (note nil :type (or null string) :read-only t)
  (revision 1 :type integer :read-only t)
  (created-at "" :type string :read-only t))

(defun %started-pool (service)
  (or (%pool service) (error 'fake-akaibu-not-started)))

(defmacro %with-subject-transaction ((connection service subject transaction) &body body)
  "BODY in a transaction of a pooled CONNECTION of SERVICE, TRANSACTION being the macro that
makes it, whose first step is the deletion fence (ADR 0018, stage 7): :SUBJECT-DELETED, and no
BODY, when the data of SUBJECT was purged."
  `(konbini.lib.sqlite:with-pooled-connection (,connection (%started-pool ,service))
     (,transaction (,connection)
       (if (konbini.lib.deletion:subject-fenced? ,connection ,subject)
           :subject-deleted
           (progn ,@body)))))

(defun subject-purged? (service subject)
  "True when the data of SUBJECT was purged: the deletion fence at a request's entry (ADR
0018, stage 2)."
  (check-type service fake-akaibu)
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool service))
    (konbini.lib.deletion:subject-fenced? connection subject)))

(defun %row-item (row)
  (destructuring-bind (id title note revision created-at) row
    (%make-item id title note revision created-at)))

(defun %select (connection subject id)
  "The item ID of SUBJECT, or NIL."
  (let ((row (first (konbini.lib.sqlite:query-rows
                     connection
                     "SELECT id, title, note, revision, created_at FROM items WHERE id = ? AND subject = ?"
                     id subject))))
    (and row (%row-item row))))

(defun %title-held-by-another? (connection subject title id)
  (nth-value 1 (konbini.lib.sqlite:query-value
                connection "SELECT 1 FROM items WHERE subject = ? AND title = ? AND id <> ?"
                subject title id)))

(defun %record-revision! (connection id revision title)
  "Keep the TITLE that the item ID has at REVISION, a row of the child table."
  (konbini.lib.sqlite:execute!
   connection "INSERT INTO item_revisions (item_id, revision, title) VALUES (?, ?, ?)"
   id revision title))

(defun list-items (service subject after limit)
  "At most LIMIT items of SUBJECT in the order of their identifiers, those after the
identifier AFTER, or from the first when AFTER is NIL; or :SUBJECT-DELETED."
  (check-type service fake-akaibu)
  (check-type after (or null string))
  (check-type limit (integer 1))
  (%with-subject-transaction (connection service subject
                                         konbini.lib.sqlite:with-read-transaction)
    (mapcar #'%row-item
            (konbini.lib.sqlite:query-rows
             connection
             "SELECT id, title, note, revision, created_at FROM items WHERE subject = ? AND id > ? ORDER BY id LIMIT ?"
             subject (or after "") limit))))

(defun item-count (service)
  "The number of items, of every subject."
  (check-type service fake-akaibu)
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool service))
    (values (konbini.lib.sqlite:query-value connection "SELECT count(*) FROM items"))))

(defun find-item (service subject id)
  "The item ID of SUBJECT, or NIL; or :SUBJECT-DELETED."
  (check-type service fake-akaibu)
  (check-type id string)
  (%with-subject-transaction (connection service subject
                                         konbini.lib.sqlite:with-read-transaction)
    (%select connection subject id)))

(defun %insert-item! (connection subject id title note created-at)
  "CREATE-ITEM! in the write transaction that CONNECTION is in, after the fence."
  (if (%title-held-by-another? connection subject title id)
      (values :title-taken nil)
      (progn
        (konbini.lib.sqlite:execute!
         connection
         "INSERT INTO items (id, subject, title, note, revision, created_at) VALUES (?, ?, ?, ?, 1, ?)"
         id subject title note created-at)
        (%record-revision! connection id 1 title)
        (values :created (%make-item id title note 1 created-at)))))

(defun create-item! (service subject id title note created-at)
  "Create the item ID of SUBJECT. Answer :CREATED and the item, :TITLE-TAKEN when an
item of SUBJECT holds TITLE, or :SUBJECT-DELETED."
  (check-type service fake-akaibu)
  (check-type id string)
  (check-type title string)
  (check-type note (or null string))
  (check-type created-at string)
  (%with-subject-transaction (connection service subject
                                         konbini.lib.sqlite:with-write-transaction)
    (%insert-item! connection subject id title note created-at)))

;;; A creation that takes an idempotency key (Phase 3 plan, WP14): the shape that a
;;; keyed operation of a real service has

(defconstant +expired-records-removed+ 100
  "The most expired idempotency records that one keyed creation removes: the service has
no maintenance worker (ADR 0003, \"Idempotency and retries\").")

(defun look-up-save (service subject keyed now-ms)
  "What the records say of KEYED, a request of SUBJECT, at NOW-MS, as LOOK-UP-REQUEST
answers it, or :SUBJECT-DELETED: the look of the gate, before the write transaction."
  (check-type service fake-akaibu)
  (%with-subject-transaction (connection service subject
                                         konbini.lib.sqlite:with-read-transaction)
    (konbini.lib.idempotency:look-up-request connection keyed now-ms)))

(defun save-item! (service subject keyed now-ms respond id title note created-at)
  "Create the item ID as CREATE-ITEM! does, once for KEYED, a KEYED-REQUEST of SUBJECT, or
with no record when KEYED is NIL. In one write transaction: ask the fence, look for the
record again, create the item, and store the response that RESPOND, a function of the item,
makes. Answer :CREATED and the item, :TITLE-TAKEN or :SUBJECT-DELETED, for which nothing is
stored, or what the second look found: :REPLAY and the stored response, or
:IDEMPOTENCY-KEY-REUSED."
  (check-type service fake-akaibu)
  (check-type now-ms integer)
  (check-type respond function)
  (%with-subject-transaction (connection service subject
                                         konbini.lib.sqlite:with-write-transaction)
    (multiple-value-bind (found stored)
        ;; the second look. That it is inside the write transaction is proved by the
        ;; run of the library's conformance suite in the tests of this service
        (if keyed
            (konbini.lib.idempotency:recheck-request connection keyed now-ms)
            (values :first-use nil))
      (if (eq :first-use found)
          (multiple-value-bind (outcome item)
              (%insert-item! connection subject id title note created-at)
            (when (and keyed (eq :created outcome))
              (konbini.lib.idempotency:store-response! connection keyed now-ms
                                                       (funcall respond item))
              (konbini.lib.idempotency:remove-expired-records! connection now-ms
                                                               +expired-records-removed+))
            (values outcome item))
          (values found stored)))))

(defun replace-item! (service subject id current? title note)
  "Replace the title and the note of the item ID of SUBJECT when CURRENT?, a function of
the stored item, answers true of it, in one write transaction. Answer
:REPLACED and the new item, :SUBJECT-DELETED, :NOT-FOUND, :STALE, or :TITLE-TAKEN when
another item of SUBJECT holds TITLE; in that order."
  (check-type service fake-akaibu)
  (check-type id string)
  (check-type current? function)
  (check-type title string)
  (check-type note (or null string))
  (%with-subject-transaction (connection service subject
                                         konbini.lib.sqlite:with-write-transaction)
    (let ((stored (%select connection subject id)))
      (cond ((null stored) (values :not-found nil))
            ((not (funcall current? stored)) (values :stale nil))
            ((%title-held-by-another? connection subject title id) (values :title-taken nil))
            (t (let ((revision (1+ (item-revision stored))))
                 (konbini.lib.sqlite:execute!
                  connection
                  "UPDATE items SET title = ?, note = ?, revision = ? WHERE id = ?"
                  title note revision id)
                 (%record-revision! connection id revision title)
                 (values :replaced
                         (%make-item id title note revision (item-created-at stored)))))))))

;;; The deletion participant archives (ADR 0002, "Deletion participants"; ADR 0012). Each
;;; function is given a connection alone, since the service may be disabled

(defun %delete-subject! (connection subject)
  "Remove every row of SUBJECT, the children first: no foreign key cascades."
  (konbini.lib.sqlite:execute!
   connection
   "DELETE FROM item_revisions WHERE item_id IN (SELECT id FROM items WHERE subject = ?)"
   subject)
  (konbini.lib.sqlite:execute! connection "DELETE FROM items WHERE subject = ?" subject)
  (konbini.lib.idempotency:delete-subject-records! connection subject))

(defun purge-items! (connection &key subject operation)
  "Purge SUBJECT for the deletion operation OPERATION in one write transaction, as
KONBINI.LIB.DELETION:PURGE-SUBJECT! answers it: the service's :DELETION-PURGE."
  (konbini.lib.sqlite:with-write-transaction (connection)
    (konbini.lib.deletion:purge-subject! connection #'%delete-subject!
                                         :subject subject :operation operation)))

(defun item-receipts (connection)
  "Every deletion receipt: the service's :DELETION-RECEIPTS."
  (konbini.lib.deletion:deletion-receipts connection))

(defun item-subjects (connection)
  "Every subject that holds an item or an idempotency record: the service's
:DELETION-SUBJECTS. A revision has the subject of its item."
  (konbini.lib.sqlite:with-read-transaction (connection)
    (konbini.lib.deletion:data-subjects
     connection
     (lambda (connection)
       (append (mapcar #'first (konbini.lib.sqlite:query-rows
                                connection "SELECT DISTINCT subject FROM items"))
               (konbini.lib.idempotency:record-subjects connection))))))

;;; The operator command count-items (Phase 3 plan, WP11), which only reads

(defun count-items! (service connection)
  "Log the event \"items_counted\" with the number of items CONNECTION reads."
  (check-type service fake-akaibu)
  (funcall (%log-event service)
           (konbini.lib.logging:make-event
            (funcall (%wall-clock service)) :info "items_counted"
            (list (cons "item_count" (konbini.lib.sqlite:query-value
                                      connection "SELECT count(*) FROM items")))))
  :done)
