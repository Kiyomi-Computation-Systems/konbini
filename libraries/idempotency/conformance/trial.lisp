(in-package #:konbini.lib.idempotency.conformance)

;;;; What the cases are made of: the findings, a trial of one operation on a new
;;;; database, one request sent, and what the database holds afterwards.

;;; Findings

(define-symbol-macro +finding-kinds+
    '(;; the adapter: nothing, or not enough, would be tested
      :bad-manifest :no-keyed-operation :not-stated :stated-twice :not-keyed
      :fragment-fault :no-table :no-record :wrong-time :no-effect
      :not-a-success :not-a-no-op :not-refused :not-two-subjects
      :second-not-waivable :gate-not-wrapped :gate-did-not-pass :refused-before-gate
      :signalled
      ;; the service: an assertion does not hold
      :wrong-replay :repeated-effect :record-count :reused-key-accepted :refusal-stored
      :key-crosses-subjects :live-record-ignored :expired-record-used
      :expired-record-kept :live-record-removed :race-not-replayed :race-reuse-accepted
      :stored-without-look :looked-outside-transaction))

(deftype finding-kind ()
  `(member ,@+finding-kinds+))

(defun %finding (subject kind control &rest arguments)
  "A list of one finding: SUBJECT, an operation's identifier or \"service\", KIND, one of
+FINDING-KINDS+, and the text that CONTROL and ARGUMENTS format. The protocol of
KONBINI.LIB.TEST-SUPPORT takes strings, so the kind is written into one. No argument is a
value of a request, of a record or of a condition."
  (check-type kind finding-kind)
  (list (format nil "~A: ~(~A~): ~?" subject kind control arguments)))

;;; The databases

(defvar *directory-name* (format nil "konbini-idempotency-gate-~36R-~36R/" (get-universal-time)
                                 (random (expt 36 8) (make-random-state t)))
  "The one name, below the temporary directory, that the suite gives each database's directory
in turn. The lock that a migration needs is never given back: its file stays open for the
life of the process, once for each name (ADR 0005). With a name for each database a run
would leave as many descriptors open as it made databases.")

(defun %call-with-directory (function)
  "Call FUNCTION with the native name, ending in a slash, of a new directory below the
temporary directory, and remove it afterwards. One call at a time: a second inside it would
get the same directory."
  (let ((directory (ensure-directories-exist
                    (uiop:ensure-directory-pathname
                     (merge-pathnames *directory-name* (uiop:temporary-directory))))))
    (unwind-protect (funcall function (sb-ext:native-namestring (truename directory)))
      (uiop:delete-directory-tree directory :validate t :if-does-not-exist :ignore))))

(defun %call-with-database (registry function)
  "Call FUNCTION with the path of a new database migrated by REGISTRY."
  (%call-with-directory
   (lambda (directory)
     (let ((path (concatenate 'string directory "service.db")))
       (migrate-database! (acquire-database-lock! path) registry
                          (constantly "2026-01-01T00:00:00Z") "conformance")
       (funcall function path)))))

(defun %call-with-connection (path role function)
  "Call FUNCTION with a connection of ROLE, the suite's own, to the database at PATH."
  (let ((connection (open-connection! path role)))
    (unwind-protect (funcall function connection)
      (close-connection! connection))))

(defun %rows (path sql)
  "The rows of SQL in the database at PATH, as they are committed now."
  (%call-with-connection path :verifier (lambda (connection) (query-rows connection sql))))

(defun %tables (path)
  "The names of the tables of the database at PATH, in order, without SQLite's own."
  (remove-if (lambda (name) (eql 0 (search "sqlite_" name)))
             (mapcar #'first
                     (%rows path "SELECT name FROM sqlite_schema WHERE type = 'table'
                                  ORDER BY name"))))

(defun %record-table? (path)
  (and (member "idempotency_records" (%tables path) :test #'string=) t))

(defun %records (path)
  "The records, each a list (SUBJECT KEY STORED-AT-MS)."
  (%rows path "SELECT subject, idempotency_key, stored_at_ms FROM idempotency_records"))

(defun %effects (path)
  "Everything that the database at PATH holds but the records of requests, as a text: two
are equal when a request between them changed nothing. It is the contents of each table and
not a count, since a request can change a row and add none."
  (let ((tables (remove "idempotency_records" (%tables path) :test #'string=)))
    (with-standard-io-syntax
      (let ((*print-readably* nil))
        (prin1-to-string
         (mapcar (lambda (table)
                   (cons table (sort (mapcar #'prin1-to-string
                                             (%rows path (format nil "SELECT * FROM \"~A\"" table)))
                                     #'string<)))
                 tables))))))

;;; The operations of the manifests

(defun %property-list? (value)
  "True when VALUE is a property list with keywords for names, as a service writes one."
  (or (null value)
      (and (consp value) (keywordp (first value)) (consp (rest value))
           (%property-list? (cddr value)))))

(defun %manifest-operation? (value)
  (and (%property-list? value)
       (stringp (getf value :operation-id))
       (%property-list? (getf value :request))))

(defun %manifest? (value)
  "True when VALUE is a plain route manifest as far as this suite reads one."
  (and (%property-list? value)
       (not (eq :absent (getf value :operations :absent)))
       (%list-of? (getf value :operations) '(satisfies %manifest-operation?))))

(defun %keyed-manifest-operations (adapter)
  "The operations that the adapter's manifests declare a key for. A manifest that is none
has no operation: the case of the keyed operations reports it."
  (mapcan (lambda (manifest)
            ;; a copy, since REMOVE may answer the manifest's own list and MAPCAN joins
            ;; what it is given
            (copy-list
             (remove :accepted (getf manifest :operations)
                     :key (lambda (operation) (getf (getf operation :request) :idempotency-key))
                     :test-not #'eq)))
          (remove-if-not #'%manifest? (adapter-%manifests adapter))))

(defun %keyed-ids (adapter)
  (mapcar (lambda (operation) (getf operation :operation-id))
          (%keyed-manifest-operations adapter)))

(defun %one-request? (operation)
  "True when the OPERATION of a manifest declares nothing that two valid requests on one path
can differ in, of what the digest of a record holds: the body, the query, the validator."
  (let ((request (getf operation :request)))
    (and (eq :none (getf request :body :none))
         (eq :none (getf request :validator :none))
         (null (getf request :query)))))

(defun %without? (operation kind)
  "True when the KEYED-OPERATION is stated to have no request of KIND."
  (and (member kind (keyed-operation-%without operation) :test #'eq) t))

(defun %tested-operations (adapter)
  "The KEYED-OPERATIONs that the cases run: each that is stated and declared, once."
  (let ((ids (%keyed-ids adapter)))
    (remove-duplicates
     (remove-if-not (lambda (operation)
                      (member (keyed-operation-%id operation) ids :test #'string=))
                    (adapter-%operations adapter))
     :key #'keyed-operation-%id :test #'string=)))

;;; A trial

(defconstant +start-ms+ 1767225600000
  "The time a trial starts at, in Unix milliseconds: 2026-01-01.")

(defstruct (trial (:copier nil) (:predicate nil)
                  (:constructor %make-trial (adapter operation path service clock subjects)))
  "One operation of a running service on a database of its own. CLOCK is a cell that holds
the time, which the suite alone moves."
  (adapter nil :read-only t)
  (operation nil :read-only t)
  (path "" :read-only t)
  (service nil :read-only t)
  (clock nil :read-only t)
  (subjects '() :read-only t))

(defun %id (trial)
  (keyed-operation-%id (trial-operation trial)))

(defun %set-time! (trial milliseconds)
  "Make the time of TRIAL that many MILLISECONDS after its start."
  (setf (car (trial-clock trial)) (+ +start-ms+ milliseconds)))

(defun %two-subjects? (value)
  (and (%list-of? value 'string)
       (= 2 (length value))
       (string/= (first value) (second value))))

(defun %try (adapter operation function)
  "The findings that FUNCTION answers for a new TRIAL of OPERATION."
  (%call-with-database
   (adapter-%registry adapter)
   (lambda (path)
     (if (not (%record-table? path))
         (%finding (keyed-operation-%id operation) :no-table
                   "the service's migrations make no table idempotency_records")
         (let ((clock (list +start-ms+)))
           (funcall (adapter-%call-with-service adapter) path (lambda () (car clock))
                    (lambda (service)
                      (let ((subjects (funcall (adapter-%subjects adapter) service)))
                        (if (%two-subjects? subjects)
                            (funcall function (%make-trial adapter operation path service
                                                           clock subjects))
                            (%finding (keyed-operation-%id operation) :not-two-subjects
                                      "the adapter's subjects are not a list of two ~
                                       different strings"))))))))))

(defun %each-operation (function &optional without)
  "A case: for its adapter, the findings of FUNCTION for a new TRIAL of each operation, but
one that is stated to have no request of the kind WITHOUT."
  (lambda (adapter)
    (check-type adapter idempotency-adapter)
    (mapcan (lambda (operation)
              (handler-case (%try adapter operation function)
                (error (condition)
                  (%finding (keyed-operation-%id operation) :signalled
                            "a function of the adapter signalled ~A"
                            (class-name (class-of condition))))))
            (remove-if (lambda (operation) (%without? operation without))
                       (%tested-operations adapter)))))

;;; One request

(defun %other-kind (trial)
  "The kind of the request that is sent where a new one is needed: the second, or the first
again for an operation that has no second."
  (if (%without? (trial-operation trial) :second) :first :second))

(defun %build (trial kind &optional (subject (first (trial-subjects trial))))
  "A request of KIND of SUBJECT."
  (funcall (adapter-%build-request (trial-adapter trial)) (trial-service trial) (%id trial)
           subject kind))

(defun %send (trial key request &key (subject (first (trial-subjects trial))) (wrap #'identity))
  "The answer to REQUEST, or (:SIGNALLED TYPE) for a condition, or (:UNRECOGNISED TYPE) for
an answer that is none."
  (handler-case
      (let ((answer (funcall (adapter-%send (trial-adapter trial)) (trial-service trial)
                             (%id trial) subject key request wrap)))
        (if (%answer? answer)
            answer
            (list :unrecognised (class-name (class-of answer)))))
    (error (condition)
      (list :signalled (class-name (class-of condition))))))

(defun %describe (answer)
  "ANSWER in words, for a finding: never a header or a body."
  (format nil "~(~A~) ~A" (first answer) (second answer)))

(defun %success? (answer)
  (eq :answered (first answer)))

(defun %same-answer? (left right)
  (and (eq (first left) (first right))
       (case (first left)
         (:refused (string= (second left) (second right)))
         (:answered (and (= (second left) (second right))
                         (equal (third left) (third right))
                         ;; octets, so EQUALP folds no letter
                         (equalp (fourth left) (fourth right))))
         (t nil))))

(defun %stated (trial statement first)
  "The answer that STATEMENT states, FIRST being the answer to the first use."
  (etypecase statement
    ((eql :first-answer) first)
    (function (funcall statement (trial-service trial) first))
    (list statement)))

(defun %as-stated? (trial answer statement first)
  "True when ANSWER is the one that STATEMENT states."
  (let ((stated (%stated trial statement first)))
    (and (%answer? stated) (%same-answer? answer stated))))

(defun %replay? (trial answer first)
  "True when ANSWER is what the service states that a retry gets."
  (%as-stated? trial answer (keyed-operation-%replay (trial-operation trial)) first))

(defun %first-use (trial key request
                   &key (subject (first (trial-subjects trial))) (wrap #'identity))
  "Send REQUEST with KEY, which no record of SUBJECT holds. Two values: the answer, and the
findings when it is no success, or no record of it is stored at the time of the clock."
  (let* ((answer (%send trial key request :subject subject :wrap wrap))
         (record (find key (%records (trial-path trial)) :key #'second :test #'equal)))
    (values answer
            (cond ((not (%success? answer))
                   (%finding (%id trial) :not-a-success "a first use came back ~A"
                             (%describe answer)))
                  ((null record)
                   (%finding (%id trial) :no-record
                             "a first use that succeeded stored no record"))
                  ((/= (car (trial-clock trial)) (third record))
                   (%finding (%id trial) :wrong-time
                             "a record was stored at another time than the clock's"))
                  (t '())))))

(defmacro with-first-use ((answer trial key request &rest options) &body body)
  "The findings of BODY, with ANSWER bound to the answer of a %FIRST-USE; or, when that has
findings, those alone, since the rest would test nothing."
  (let ((findings (gensym "FINDINGS")))
    `(multiple-value-bind (,answer ,findings) (%first-use ,trial ,key ,request ,@options)
       (declare (ignorable ,answer))
       (or ,findings (progn ,@body)))))
