(in-package #:konbini.lib.idempotency.tests)

;;;; Helpers shared by the test files.

(defun octets-of (&rest items)
  "A fresh octet vector of ITEMS, each an octet or a string of ASCII."
  (coerce (mapcan (lambda (item)
                    (if (stringp item) (map 'list #'char-code item) (list item)))
                  items)
          '(simple-array (unsigned-byte 8) (*))))

(defun invalid-member (function)
  "The member that calling FUNCTION finds invalid, or NIL when it signals nothing.
The report must show no more than that member's name."
  (handler-case (progn (funcall function) nil)
    (idempotency-value-invalid (condition)
      (let ((member (idempotency-value-invalid-member condition)))
        (is equal (format nil "The ~(~A~) of an idempotency record is invalid." member)
            (princ-to-string condition))
        member))))

(defun name-of (&rest overrides)
  "A RECORD-NAME like every other but for OVERRIDES."
  (apply #'make-record-name
         (append overrides (list :subject "s-1" :method :post :path "/api/v1/things"
                                 :operation "things.create" :key "key-1"))))

(defun keyed-of (&key (name (name-of)) (body "{}") query validator)
  "A KEYED-REQUEST of NAME with the text BODY."
  (make-keyed-request name :body (octets-of body) :query query :validator validator))

(defun response-of (text)
  "A STORED-RESPONSE, a 201 that TEXT tells from others."
  (make-stored-response 201 (list :location "/api/v1/things/1")
                        :media-type "application/json" :body (octets-of text)))

;;; The fixture service

(defun fixture-registry ()
  "The registry of a service that consumes the fragment and has a table of its own.
The digest of version 1 is written out, as a service writes it: a published
version is never edited, and an edit of it fails here."
  (flet ((own (id statement)
           (make-migration id (list statement) (compute-migration-digest id (list statement)))))
    (make-registry
     "fixture"
     (list (own "0001-things" "CREATE TABLE things (label TEXT NOT NULL)")
           (make-migration "0002-idempotency"
                           (migration-fragment-statements (idempotency-fragment) 1)
                           "aead459f49714909f5a84a79fa93cec8d7e18ebed01cf0be333757237739cab8")))))

(defun call-with-database (function)
  "Call FUNCTION with the path of a new database migrated by FIXTURE-REGISTRY."
  (let* ((base (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "konbini-idempotency-~36R-~36R/"
                                         (get-universal-time)
                                         (random (expt 36 8) (make-random-state t)))
                                 (uiop:temporary-directory))))
         (directory (ensure-directories-exist base))
         (path (concatenate 'string (sb-ext:native-namestring directory) "fixture.db")))
    (unwind-protect
         (progn (migrate-database! (acquire-database-lock! path) (fixture-registry)
                                   (constantly "2026-01-01T00:00:00Z") "test")
                (funcall function path))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defmacro with-connections ((&rest variables) &body body)
  "BODY with each of VARIABLES a connection of its own to one new database. A
variable is a symbol, for the role :WORKER, or a list of a symbol and a role."
  (let ((path (gensym "PATH")))
    `(call-with-database
      (lambda (,path)
        (let ,(mapcar (lambda (variable)
                        (destructuring-bind (name &optional (role :worker))
                            (if (listp variable) variable (list variable))
                          `(,name (open-connection! ,path ,role))))
                      variables)
          (unwind-protect (progn ,@body)
            ,@(mapcar (lambda (variable) `(close-connection! ,(if (listp variable) (first variable) variable)))
                      variables)))))))

(defun store! (connection keyed now-ms &optional (text "first"))
  "Store the response of TEXT for KEYED in a transaction of its own."
  (with-write-transaction (connection)
    (store-response! connection keyed now-ms (response-of text))))

(defun look (connection keyed now-ms)
  "What the gate finds: the outcome, and the text of the stored body or NIL."
  (multiple-value-bind (outcome response) (look-up-request connection keyed now-ms)
    (list outcome (and response (map 'string #'code-char (stored-response-body response))))))

(defun report-of (function)
  "What the condition that calling FUNCTION signals reports and prints, as one text,
or the empty text when it signals nothing."
  (handler-case (progn (funcall function) "")
    (error (condition) (format nil "~A ~:*~S" condition))))

(defun record-count (connection)
  (query-value connection "SELECT count(*) FROM idempotency_records"))

(defun signalled (function)
  "The type of the IDEMPOTENCY-ERROR that calling FUNCTION signals, or NIL."
  (handler-case (progn (funcall function) nil)
    (idempotency-error (condition) (type-of condition))))
