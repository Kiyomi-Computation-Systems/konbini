(in-package #:konbini.service.fake-akaibu)

;;;; The service: its value, its registry, its lifecycle and its items. Every
;;;; mutable thing is a slot of the instance. It has no worker.

(defun fake-akaibu-registry ()
  "The migration registry of the service, a fresh value on each call:
0001-items, which creates the table items."
  (konbini.lib.sqlite:make-registry
   "fake-akaibu"
   (list (konbini.lib.sqlite:make-migration
          "0001-items"
          '("CREATE TABLE items (id TEXT PRIMARY KEY, title TEXT NOT NULL UNIQUE, note TEXT, revision INTEGER NOT NULL, created_at TEXT NOT NULL)")
          "128d8a056dfc8b0a180a9cc5ac8c6c34daac239381110c9a7f3f745ec9185466"))))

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

;;; The items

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

(defun %row-item (row)
  (destructuring-bind (id title note revision created-at) row
    (%make-item id title note revision created-at)))

(defun %select (connection id)
  "The item ID, or NIL."
  (let ((row (first (konbini.lib.sqlite:query-rows
                     connection
                     "SELECT id, title, note, revision, created_at FROM items WHERE id = ?"
                     id))))
    (and row (%row-item row))))

(defun %title-held-by-another? (connection title id)
  (nth-value 1 (konbini.lib.sqlite:query-value
                connection "SELECT 1 FROM items WHERE title = ? AND id <> ?" title id)))

(defun list-items (service after limit)
  "At most LIMIT items in the order of their identifiers, those after the
identifier AFTER, or from the first when AFTER is NIL."
  (check-type service fake-akaibu)
  (check-type after (or null string))
  (check-type limit (integer 1))
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool service))
    (mapcar #'%row-item
            (konbini.lib.sqlite:query-rows
             connection
             "SELECT id, title, note, revision, created_at FROM items WHERE id > ? ORDER BY id LIMIT ?"
             (or after "") limit))))

(defun item-count (service)
  "The number of items."
  (check-type service fake-akaibu)
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool service))
    (values (konbini.lib.sqlite:query-value connection "SELECT count(*) FROM items"))))

(defun find-item (service id)
  "The item ID, or NIL."
  (check-type service fake-akaibu)
  (check-type id string)
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool service))
    (%select connection id)))

(defun create-item! (service id title note created-at)
  "Create the item ID. Answer :CREATED and the item, or :TITLE-TAKEN when an
item holds TITLE."
  (check-type service fake-akaibu)
  (check-type id string)
  (check-type title string)
  (check-type note (or null string))
  (check-type created-at string)
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool service))
    (konbini.lib.sqlite:with-write-transaction (connection)
      (if (%title-held-by-another? connection title id)
          (values :title-taken nil)
          (progn
            (konbini.lib.sqlite:execute!
             connection
             "INSERT INTO items (id, title, note, revision, created_at) VALUES (?, ?, ?, 1, ?)"
             id title note created-at)
            (values :created (%make-item id title note 1 created-at)))))))

(defun replace-item! (service id current? title note)
  "Replace the title and the note of the item ID when CURRENT?, a function of
the stored item, answers true of it, in one write transaction. Answer
:REPLACED and the new item, :NOT-FOUND, :STALE, or :TITLE-TAKEN when another
item holds TITLE; in that order."
  (check-type service fake-akaibu)
  (check-type id string)
  (check-type current? function)
  (check-type title string)
  (check-type note (or null string))
  (konbini.lib.sqlite:with-pooled-connection (connection (%started-pool service))
    (konbini.lib.sqlite:with-write-transaction (connection)
      (let ((stored (%select connection id)))
        (cond ((null stored) (values :not-found nil))
              ((not (funcall current? stored)) (values :stale nil))
              ((%title-held-by-another? connection title id) (values :title-taken nil))
              (t (let ((revision (1+ (item-revision stored))))
                   (konbini.lib.sqlite:execute!
                    connection
                    "UPDATE items SET title = ?, note = ?, revision = ? WHERE id = ?"
                    title note revision id)
                   (values :replaced
                           (%make-item id title note revision (item-created-at stored))))))))))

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
