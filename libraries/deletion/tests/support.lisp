(in-package #:konbini.lib.deletion.tests)

;;;; A fixture participant: one table of notes, each owned by a subject, and the two
;;;; library tables, each in a migration of its own.

(defun fixture-registry ()
  "The registry of the fixture. The digests of the fragments are written out, as a service
writes them: a published version is never edited, and an edit of it fails here."
  (let ((notes '("CREATE TABLE notes (subject TEXT NOT NULL, label TEXT NOT NULL) STRICT")))
    (make-registry
     "fixture"
     (list (make-migration "0001-notes" notes (compute-migration-digest "0001-notes" notes))
           (make-migration "0002-idempotency"
                           (migration-fragment-statements (idempotency-fragment) 1)
                           "aead459f49714909f5a84a79fa93cec8d7e18ebed01cf0be333757237739cab8")
           (make-migration "0003-receipts"
                           (migration-fragment-statements (deletion-receipt-fragment) 1)
                           "71d8dce47caab75e91101e9526f426095d853a57e2c996a58857d16defd15f9d")))))

(defvar *directory-name* (format nil "konbini-deletion-~36R-~36R/" (get-universal-time)
                                 (random (expt 36 8) (make-random-state t)))
  "The one name, below the temporary directory, of each test's database directory in turn.
The lock of a database is never given back: its file stays open for the life of the process,
once for each name (ADR 0005).")

(defun call-with-database (function)
  "Call FUNCTION with the path of a new database migrated by FIXTURE-REGISTRY. One call at a
time: a second inside it would get the same directory."
  (let* ((directory (ensure-directories-exist
                     (uiop:ensure-directory-pathname
                      (merge-pathnames *directory-name* (uiop:temporary-directory)))))
         (path (concatenate 'string (sb-ext:native-namestring (truename directory))
                            "fixture.db")))
    (unwind-protect
         (progn (migrate-database! (acquire-database-lock! path) (fixture-registry)
                                   (constantly "2026-01-01T00:00:00Z") "test")
                (funcall function path))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-connections ((&rest variables) &body body)
  "BODY with each of VARIABLES a connection of its own to one new database. A variable is a
symbol, for the role :WORKER, or a list of a symbol and a role."
  (let ((path (gensym "PATH"))
        (specs (mapcar (lambda (variable) (if (listp variable) variable (list variable :worker)))
                       variables)))
    `(call-with-database
      (lambda (,path)
        (let ,(mapcar (lambda (spec) `(,(first spec) (open-connection! ,path ,(second spec))))
                      specs)
          (unwind-protect (progn ,@body)
            ,@(mapcar (lambda (spec) `(close-connection! ,(first spec))) specs)))))))

(defun open-descriptors ()
  "How many file descriptors this process has open."
  (length (directory "/proc/self/fd/*" :resolve-symlinks nil)))

;;; What the service supplies

(defun delete-rows! (connection subject)
  "The fixture's delete function: its own table, and the subject's idempotency records."
  (execute! connection "DELETE FROM notes WHERE subject = ?" subject)
  (delete-subject-records! connection subject))

(defun list-subjects (connection)
  "The fixture's list function: one query after another, a subject of both twice."
  (append (mapcar #'first (query-rows connection "SELECT subject FROM notes"))
          (record-subjects connection)))

(defun purge! (connection subject operation &optional (delete-function #'delete-rows!))
  "The fixture's :DELETION-PURGE. The outcome and the receipt, as a list."
  (multiple-value-list
   (with-write-transaction (connection)
     (purge-subject! connection delete-function :subject subject :operation operation))))

(defun keyed-of (subject)
  (make-keyed-request (make-record-name :subject subject :method :post :path "/notes"
                                        :operation "notes.create" :key "key-1")
                      :body (make-array 0 :element-type '(unsigned-byte 8))))

(defun write-note! (connection subject label)
  "A keyed write as a participant makes it: the fence is the first step of the transaction
that writes (ADR 0018, stage 7)."
  (with-write-transaction (connection)
    (cond ((subject-fenced? connection subject) :subject-deleted)
          ((eq :replay (recheck-request connection (keyed-of subject) 0)) :replayed)
          (t (execute! connection "INSERT INTO notes (subject, label) VALUES (?, ?)"
                       subject label)
             (store-response! connection (keyed-of subject) 0 (make-stored-response 204 '()))
             :created))))

;;; What a test reads

(defun note-rows (connection)
  (query-rows connection "SELECT subject, label FROM notes ORDER BY subject, label"))

(defun receipt-rows (connection)
  "The receipts, by the test's own SQL."
  (query-rows connection
              "SELECT subject, deletion_operation FROM deletion_receipts ORDER BY subject"))

(defun contents (connection)
  "The rows of the three tables: two are equal when nothing changed between them."
  (list (note-rows connection) (record-subjects connection) (receipt-rows connection)))

(define-condition fixture-failure (error) ()
  (:documentation "What a test signals at a failpoint."))

(defun signalled (function)
  "The type of the error that calling FUNCTION signals, or NIL."
  (handler-case (progn (funcall function) nil)
    (error (condition) (type-of condition))))

(defun invalid-member (function)
  "The member that calling FUNCTION finds invalid, or NIL. The report must show no more."
  (handler-case (progn (funcall function) nil)
    (deletion-value-invalid (condition)
      (let ((member (deletion-value-invalid-member condition)))
        (is equal (format nil "The ~(~A~) of a deletion is invalid." member)
            (princ-to-string condition))
        (false (search "SECRET" (format nil "~S" condition)))
        member))))
