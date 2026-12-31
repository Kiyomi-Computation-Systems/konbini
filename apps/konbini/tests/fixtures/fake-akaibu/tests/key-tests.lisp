(in-package #:konbini.service.fake-akaibu.tests)

;;;; Helpers of this file are prefixed KEY-.
;;;;
;;;; archives.saveItem, the creation that takes an idempotency key (Phase 3
;;;; plan, WP14), through the request stages and at its store.

(defun key-save (client key body &rest arguments)
  "The values of REQUEST! for a creation with the Idempotency-Key KEY, or none for NIL."
  (apply #'request! client :post "/saved-items" :body body
         :headers (and key (list (cons "idempotency-key" key))) arguments))

(defun key-titles (client)
  (titles (nth-value 2 (request! client :get "/items"))))

(defmacro key-with-client ((client path &rest options) &body body)
  "WITH-CLIENT, with PATH bound to the path of the database."
  (let ((directory (gensym "DIRECTORY")) (service (gensym "SERVICE")))
    `(with-temporary-directory (,directory)
       (let ((,path (migrated-database ,directory)))
         (with-started-service (,service ,path)
           (let ((,client (make-test-client ,service ,@options)))
             ,@body))))))

(defun key-record-count (path)
  "The number of idempotency records in the database at PATH."
  (let ((connection (konbini.lib.sqlite:open-connection! path :verifier)))
    (unwind-protect
         (values (konbini.lib.sqlite:query-value
                  connection "SELECT count(*) FROM idempotency_records"))
      (konbini.lib.sqlite:close-connection! connection))))

(defun key-keyed (key body &optional (subject *ada*))
  "The KEYED-REQUEST of a creation of SUBJECT with KEY and BODY, both strings."
  (konbini.lib.idempotency:make-keyed-request
   (konbini.lib.idempotency:make-record-name :subject subject :method :post :path "/p"
                                             :operation "o" :key key)
   :body (coerce (map 'vector #'char-code body) '(simple-array (unsigned-byte 8) (*)))))

(define-test key-a-first-use-creates-and-a-repeat-is-answered-with-the-first-answer
  (key-with-client (client path)
    (let ((body "{\"title\":\"a\",\"note\":\"é\"}"))
      (multiple-value-bind (status headers item) (key-save client "k" body)
        (is eql 201 status)
        (is = 1 (key-record-count path))
        (multiple-value-bind (again same-headers same-item) (key-save client "k" body)
          (is eql 201 again)
          (is equal headers same-headers)
          (is equal (write-json item) (write-json same-item)))
        (is equal '("a") (key-titles client))
        (is = 1 (key-record-count path))))))

(define-test key-a-key-used-for-another-request-is-refused
  (with-client (client)
    (key-save client "k" "{\"title\":\"a\"}")
    (is equal '(:refused "idempotency_key_reused" ())
        (multiple-value-list (key-save client "k" "{\"title\":\"b\"}")))
    ;; the octets are the request, not what they say
    (is equal "idempotency_key_reused"
        (nth-value 1 (key-save client "k" "{\"title\": \"a\"}")))
    (is equal '("a") (key-titles client))))

(define-test key-a-malformed-key-is-refused-and-stores-nothing
  (key-with-client (client path)
    (multiple-value-bind (outcome code issues) (key-save client "a b" "{\"title\":\"\"}")
      (is eq :refused outcome)
      (is equal "validation_error" code)
      (is equal '((:body "/title" nil) (:header nil "Idempotency-Key"))
          (mapcar (lambda (issue)
                    (list (konbini.lib.http:issue-location issue)
                          (konbini.lib.http:issue-pointer issue)
                          (konbini.lib.http:issue-parameter issue)))
                  issues)))
    (is equal "validation_error" (nth-value 1 (key-save client "" "{\"title\":\"a\"}")))
    (is equal '() (key-titles client))
    (is = 0 (key-record-count path))))

(define-test key-a-creation-without-one-runs-every-time-and-stores-no-record
  (key-with-client (client path)
    (is eql 201 (key-save client nil "{\"title\":\"a\"}"))
    ;; the second really ran: the title is taken
    (is equal "conflict" (nth-value 1 (key-save client nil "{\"title\":\"a\"}")))
    (is = 0 (key-record-count path))))

(define-test key-a-refused-creation-stores-no-record
  (key-with-client (client path)
    (create! client "a")
    (is equal "conflict" (nth-value 1 (key-save client "k" "{\"title\":\"a\"}")))
    (is = 0 (key-record-count path))
    ;; so the key is free for the request that succeeds
    (is eql 201 (key-save client "k" "{\"title\":\"b\"}"))))

(define-test key-a-keyed-creation-removes-the-expired-records
  (let ((now 1789309531482) (window konbini.lib.idempotency:+idempotency-window-ms+))
    (key-with-client (client path :wall-clock (lambda () now))
      (key-save client "k-1" "{\"title\":\"a\"}")
      ;; one millisecond short of 24 hours: it stays
      (setf now (+ now (1- window)))
      (key-save client "k-2" "{\"title\":\"b\"}")
      (is = 2 (key-record-count path))
      (setf now (1+ now))
      (key-save client "k-3" "{\"title\":\"c\"}")
      (is = 2 (key-record-count path))
      ;; the record that is gone is k-1's: the key is free, and k-2's still replays
      (is eql 201 (key-save client "k-1" "{\"title\":\"d\"}"))
      (is eql 201 (key-save client "k-2" "{\"title\":\"b\"}"))
      (is equal '("a" "b" "c" "d") (sort (key-titles client) #'string<)))))

(define-test key-an-operation-that-takes-none-ignores-the-header
  (key-with-client (client path)
    (dolist (row '(("k" "a") ("k" "b") ("a b" "c") ("" "d")))
      (destructuring-bind (key title) row
        (is eql 201 (request! client :post "/items"
                              :body (format nil "{\"title\":~S}" title)
                              :headers (list (cons "idempotency-key" key))))))
    (is = 0 (key-record-count path))))

(define-test key-the-second-look-inside-the-transaction-finds-the-first-use
  ;; two requests that both passed the gate, one after the other
  (with-temporary-directory (directory)
    (with-started-service (service (migrated-database directory))
      (flet ((save (id body)
               (save-item! service *ada* (key-keyed "k" body) 5
                           (lambda (item)
                             (konbini.lib.idempotency:make-stored-response
                              201 (list :location (item-id item))))
                           id id nil *at*)))
        (is eq :created (save *id-1* "one"))
        (multiple-value-bind (outcome stored) (save *id-2* "one")
          (is eq :replay outcome)
          (is equal (list :location *id-1*)
              (konbini.lib.idempotency:stored-response-headers stored)))
        (is eq :idempotency-key-reused (save *id-3* "two"))
        (is equal (list *id-1*) (mapcar #'item-id (list-items service *ada* nil 10)))))))

(define-test key-a-response-that-cannot-be-stored-takes-the-item-with-it
  (with-temporary-directory (directory)
    (with-started-service (service (migrated-database directory))
      (fail (save-item! service *ada* (key-keyed "k" "one") 5
                        (lambda (item)
                          (konbini.lib.idempotency:make-stored-response
                           201 (list :set-cookie (item-id item))))
                        *id-1* "a" nil *at*)
          'konbini.lib.idempotency:idempotency-value-invalid)
      (is equal '() (list-items service *ada* nil 10)))))
