(in-package #:konbini.service.fake-akaibu.tests)

;;;; The service as the deletion participant archives (Phase 3 plan, WP33; ADR 0012,
;;;; "Participant purge, receipt, and fence"): its three operations, and its fence at both
;;;; stages. Helpers of this file are prefixed DEL-.

(defparameter *del-operation* "0190f5a1-7c3e-7b21-9d44-00000000d001")

(defun del-call-with-connection (path function)
  "FUNCTION's values, given a connection of its own, as the application makes one."
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect (funcall function connection)
      (konbini.lib.sqlite:close-connection! connection))))

(defun del-purge! (path &key (subject *ada*) (operation *del-operation*))
  (del-call-with-connection
   path (lambda (connection) (purge-items! connection :subject subject :operation operation))))

(defun del-rows (path)
  "The number of rows of each table that holds a subject's data: items, item_revisions and
idempotency_records."
  (del-call-with-connection
   path
   (lambda (connection)
     (mapcar (lambda (table)
               (values (konbini.lib.sqlite:query-value
                        connection (format nil "SELECT count(*) FROM ~A" table))))
             '("items" "item_revisions" "idempotency_records")))))

(defun del-fill! (service subject id)
  "An item of SUBJECT that was written twice, made with an idempotency key."
  (is eq :created
      (save-item! service subject (key-keyed "k" "x" subject) 5
                  (lambda (item)
                    (konbini.lib.idempotency:make-stored-response
                     201 (list :location (item-id item))))
                  id "a" nil *at*))
  (is eq :replaced (replace-item! service subject id (constantly t) "b" nil)))

(define-test del-a-purge-removes-every-row-of-the-subject-and-of-no-other
  (with-temporary-directory (directory)
    (let ((path (migrated-database directory)))
      (with-started-service (service path)
        (del-fill! service *ada* *id-1*)
        (del-fill! service *bob* *id-2*)
        (is equal '(2 4 2) (del-rows path))
        (is equal (list :purged (cons *ada* *del-operation*))
            (multiple-value-list (del-purge! path)))
        (is equal '(1 2 1) (del-rows path))
        (is equal (list *id-2*) (mapcar #'item-id (list-items service *bob* nil 10)))
        ;; a second one answers the first receipt
        (is equal (list :already-purged (cons *ada* *del-operation*))
            (multiple-value-list (del-purge! path :operation "another")))
        (is equal (list (cons *ada* *del-operation*))
            (del-call-with-connection path #'item-receipts))))))

(define-test del-the-subjects-are-those-of-an-item-or-of-a-record
  (with-temporary-directory (directory)
    (let ((path (migrated-database directory)))
      (flet ((subjects () (del-call-with-connection path #'item-subjects)))
        (is equal '() (subjects))
        (with-started-service (service path)
          (create-item! service *bob* *id-1* "a" nil *at*)
          (is equal (list *bob*) (subjects))
          (del-fill! service *ada* *id-2*)
          (is equal (list *ada* *bob*) (subjects))
          ;; the record alone is data too
          (del-call-with-connection
           path (lambda (connection)
                  (konbini.lib.sqlite:execute!
                   connection "DELETE FROM item_revisions WHERE item_id = ?" *id-2*)
                  (konbini.lib.sqlite:execute!
                   connection "DELETE FROM items WHERE id = ?" *id-2*)))
          (is equal (list *ada* *bob*) (subjects))
          (del-purge! path)
          (is equal (list *bob*) (subjects) "a receipt is not data"))))))

(define-test del-no-transaction-of-the-store-writes-or-reads-for-a-purged-subject
  (with-temporary-directory (directory)
    (let ((path (migrated-database directory)))
      (with-started-service (service path)
        (del-fill! service *ada* *id-1*)
        (del-purge! path)
        (flet ((keyed () (key-keyed "k" "x")))
          (is eq :subject-deleted (create-item! service *ada* *id-2* "a" nil *at*))
          (is eq :subject-deleted (replace-item! service *ada* *id-1* (constantly t) "a" nil))
          (is eq :subject-deleted
              (save-item! service *ada* (keyed) 5 (constantly nil) *id-2* "a" nil *at*))
          (is eq :subject-deleted
              (konbini.service.fake-akaibu:look-up-save service *ada* (keyed) 5))
          (is eq :subject-deleted (list-items service *ada* nil 10))
          (is eq :subject-deleted (find-item service *ada* *id-1*)))
        (is equal '(0 0 0) (del-rows path))
        (is eq :created (create-item! service *bob* *id-2* "a" nil *at*))))))

;;; As a client sees it

(defun del-requests (id)
  "A good request of each operation, the item of which is ID: the arguments of REQUEST!."
  (let ((path (format nil "/items/~A" id)) (body "{\"title\":\"new\"}"))
    `((:get "/items") (:get ,path) (:get "/caller")
      (:post "/items" :body ,body)
      (:post "/saved-items" :body ,body :headers (("idempotency-key" . "k-2")))
      (:put ,path :body ,body :headers (("if-match" . "\"x\""))))))

(defun del-refusal (client request)
  (let ((answer (multiple-value-list (apply #'request! client request))))
    (subseq answer 0 (min 2 (length answer)))))

(define-test del-every-operation-refuses-a-purged-subject-at-its-entry
  ;; ADR 0012 AC 43: before the body, the validator and the key are looked at
  (key-with-client (client path)
    (key-save client "k" "{\"title\":\"a\"}")
    (let ((id (created-id client "b")))
      (del-purge! path)
      (dolist (request
               (append (del-requests id)
                       `((:post "/items" :body "{}")
                         (:post "/saved-items" :body "[]")
                         (:put ,(format nil "/items/~A" id) :body "{\"title\":\"c\"}")
                         ;; the same request, once answered and once another's
                         (:post "/saved-items" :body "{\"title\":\"a\"}"
                                :headers (("idempotency-key" . "k")))
                         (:post "/saved-items" :body "{\"title\":\"z\"}"
                                :headers (("idempotency-key" . "k")))
                         (:post "/saved-items" :body "{\"title\":\"a\"}"
                                :headers (("idempotency-key" . "a b")))
                         (:get "/items" :query (("limit" . "0"))))))
        (is equal '(:refused "unauthorized") (del-refusal client request) "~S" request))
      (is equal '(0 0 0) (del-rows path)))))

(define-test del-a-purge-between-the-entry-and-the-transaction-refuses-the-request
  ;; ADR 0012 AC 45: the entry has passed when the subject is purged
  (let ((purge nil))
    (key-with-client (client path :after-fence (lambda () (when purge (funcall purge))))
      (dolist (index '(0 1 3 4 5))
        ;; each request is of a subject that is not purged when it begins
        (let ((subject (format nil "0190f5a1-7c3e-7b21-9d44-00000000000~D" index)))
          (setf (client-subject client) subject)
          (let ((request (nth index (del-requests (created-id client "b")))))
            (setf purge (lambda () (del-purge! path :subject subject)))
            (is equal '(:refused "unauthorized") (del-refusal client request) "~S" request)
            (setf purge nil)
            (is equal '(0 0 0) (del-rows path) "~S" request)))))))
