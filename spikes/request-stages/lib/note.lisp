;;;; Spike 6, the worked example: an ordinary operation. Create a note:
;;;; authenticated, needs the :write permission, fenced, rate limited, takes
;;;; a body and an idempotency key, one transaction. It has no validator
;;;; (stages 4 and 9) and no lookup (stage 8).
;;;;
;;;; The other operation files follow this layout: a fixture that builds a
;;;; world, the operation, then one example for each adjacent pair of
;;;; stages the operation has.

(in-package #:request-stages)

(defun note-operation (world)
  (make-operation
   "create-note"
   (lambda (context)
     ;; The service owns the transaction. Inside it: 7, then 10, then the
     ;; handler's write.
     (with-transaction (world)
       (or (fence-check world (context-principal context))
           (idempotency-recheck world context)
           (let ((id (format nil "note-~D" (1+ (length (world-store world))))))
             (store-put! world id (member-value (context-members context) "title"))
             (idempotency-store! world context (make-response 201 :created id))))))
   :permission :write
   :validate (lambda (members request)
               (declare (ignore request))
               (unless (member-value members "title")
                 (make-response 422 :validation-failed)))
   :keyed? t))

(defun note-fixture ()
  "A world with subject a (may write) and subject r (may not)."
  (let ((world (make-world)))
    (add-principal! world "token-a" (make-principal "a" :permissions '(:write)))
    (add-principal! world "token-r" (make-principal "r"))
    world))

(defun note-request (&key (credential "token-a") (body "title=hello") (key "k1")
                          (media-type "text/members") length)
  (make-request :credential credential :body body
                :headers (append (and media-type (list (cons "content-type" media-type)))
                                 (and key (list (cons "idempotency-key" key)))
                                 (and length (list (cons "content-length" length))))))

(defun send-note (world request)
  (run-request world (make-fake-app world) (make-fake-service world) (note-operation world)
               request))

(define-example "note" "all" "a good request passes A, B, 1, 2, 3, 5, 6, then 7 and 10 in its transaction"
  (let* ((world (note-fixture))
         (response (send-note world (note-request))))
    (expect (answers? response 201 :created))
    (expect (equal (ran world) '(:a :b :1 :2 :3 :5 :6 :operation :7 :10)))
    (expect (= (world-transactions world) 1))))

(define-example "note" "A < B" "the in-flight limit answers before the framing check"
  (let ((world (note-fixture)))
    (setf (world-in-flight-full? world) t)
    (expect (answers? (send-note world (note-request :media-type "text/plain"))
                      503 :service-unavailable))
    (expect (not (ran? world :b)))))

(define-example "note" "B < 1" "a wrong media type answers before authentication"
  (let ((world (note-fixture)))
    (expect (answers? (send-note world (note-request :credential "nobody" :media-type "text/plain"))
                      415 :unsupported-media-type))
    (expect (not (ran? world :1)))))

(define-example "note" "B < 5" "a declared length over the limit is refused and no body is read"
  (let ((world (note-fixture)))
    (expect (answers? (send-note world (note-request :length "5000")) 413 :payload-too-large))
    (expect (zerop (world-body-reads world)))))

(define-example "note" "1 < 2" "a fenced subject without the permission gets 403, not subject-deleted"
  (let ((world (note-fixture)))
    (push "r" (world-receipts world))
    (expect (answers? (send-note world (note-request :credential "token-r")) 403 :forbidden))
    (expect (not (ran? world :2)))))

(define-example "note" "2 < 3" "a fenced subject over its limit gets subject-deleted and is not counted"
  (let ((world (note-fixture)))
    (push "a" (world-receipts world))
    (push "a" (world-limited world))
    (expect (answers? (send-note world (note-request)) 401 :subject-deleted))
    (expect (zerop (limiter-count world "a")))))

(define-example "note" "3 < 5" "a limited subject with a bad body gets 429 and no body is read"
  (let ((world (note-fixture)))
    (push "a" (world-limited world))
    (expect (answers? (send-note world (note-request :body "nonsense")) 429 :rate-limited))
    (expect (zerop (world-body-reads world)))))

(define-example "note" "5 < 6" "an invalid body with a key already used gets validation-failed, not the stored response"
  (let ((world (note-fixture)))
    (expect (answers? (send-note world (note-request)) 201 :created))
    (expect (answers? (send-note world (note-request :body "other=1")) 422 :validation-failed))))

(define-example "note" "6" "a repeat is replayed at the gate and the operation is not called"
  (let ((world (note-fixture)))
    (send-note world (note-request))
    (setf (world-trace world) '())
    (let ((response (send-note world (note-request))))
      (expect (answers? response 201 :created))
      (expect (equal (response-body response) "note-1"))
      (expect (not (ran? world :operation)))
      (expect (= (world-transactions world) 1)))))

(define-example "note" "6" "the same key with another body is idempotency-key-reused"
  (let ((world (note-fixture)))
    (send-note world (note-request))
    (expect (answers? (send-note world (note-request :body "title=other"))
                      409 :idempotency-key-reused))))

(define-example "note" "2, 7" "a receipt that appears between stage 2 and the transaction is found by stage 7"
  (let ((world (note-fixture)))
    (push (lambda (world) (push "a" (world-receipts world))) (world-before-transaction world))
    (expect (answers? (send-note world (note-request)) 401 :subject-deleted))
    (expect (ran? world :2))
    (expect (null (world-store world)))))

(define-example "note" "7 < 10" "a fenced subject whose key was stored meanwhile gets subject-deleted, not the stored response"
  (let ((world (note-fixture)))
    (push (lambda (world)
            (push "a" (world-receipts world))
            (push (cons (list "a" "k1")
                        (cons (list "create-note" "title=hello") (make-response 201 :created "note-9")))
                  (world-idempotency world)))
          (world-before-transaction world))
    (expect (answers? (send-note world (note-request)) 401 :subject-deleted))))

(define-example "note" "10" "of two first uses of one key the second finds the record in its transaction and replays it"
  (let ((world (note-fixture)))
    (push (lambda (world)
            (push (cons (list "a" "k1")
                        (cons (list "create-note" "title=hello") (make-response 201 :created "note-9")))
                  (world-idempotency world)))
          (world-before-transaction world))
    (let ((response (send-note world (note-request))))
      (expect (equal (response-body response) "note-9"))
      (expect (null (world-store world))))))

(define-example "note" "transaction" "a refusal after a write rolls the write back"
  ;; No operation in this spike writes before it refuses, so this calls the
  ;; transaction directly.
  (let ((world (note-fixture)))
    (with-transaction (world)
      (store-put! world "note-1" "kept?")
      (make-response 409 :conflict))
    (expect (null (world-store world)))))

(define-example "note" "B < 5" "a body over the limit with no declared length passes stage B and is 413 when it is read"
  (let* ((world (note-fixture))
         (long (format nil "title=~A" (make-string 2000 :initial-element #\x))))
    (expect (answers? (send-note world (note-request :body long)) 413 :payload-too-large))
    (expect (ran? world :5))
    (expect (not (ran? world :operation)))))

(define-example "note" "1 < 5" "that body with a bad credential is 401: stage B did not look at the body"
  (let* ((world (note-fixture))
         (long (format nil "title=~A" (make-string 2000 :initial-element #\x))))
    (expect (answers? (send-note world (note-request :credential "nobody" :body long))
                      401 :authentication-failed))
    (expect (zerop (world-body-reads world)))))
