;;;; Spike 6, an operation of two transactions and an outside call: create a
;;;; location by place name, modelled on Tenki's place-form create (ADR 0013).
;;;; Authenticated, needs the :write permission, fenced, rate limited, takes a
;;;; body (place=<name>) and an idempotency key. It has no validator.
;;;;
;;;; The handler makes a read (its own transaction), a provider call outside
;;;; every transaction, and a write transaction. Each transaction starts with
;;;; stage 7. The read then checks the limit only (the duplicate is by resolved
;;;; coordinates, known only after the provider call, ADR 0013). The write then
;;;; makes the stage 10 idempotency re-check, so the second of two concurrent
;;;; first uses of one key replays; then the handler's own guards (limit, then
;;;; duplicate); then it inserts. The re-check is only in the write: a retry
;;;; whose read refuses is not replayed (the MISFIT: record example).

(in-package #:request-stages)

(defparameter *location-limit* 2
  "How many locations one subject may hold.")

(defun location-owned-places (world subject)
  "The places of the locations SUBJECT holds. A store value is (subject . place)."
  (mapcar #'cdddr
          (remove-if-not (lambda (entry) (string= (caddr entry) subject))
                         (world-store world))))

(defun location-seed! (world subject place)
  "Another process's location, put straight into the store."
  (store-put! world (format nil "seed-~A-~A" subject place) (cons subject place)))

(defun location-limit-check (world subject)
  "The handler's limit guard: NIL, or the refusal."
  (note! world :limit)
  (when (>= (length (location-owned-places world subject)) *location-limit*)
    (make-response 409 :location-limit)))

(defun location-duplicate-check (world subject place)
  "The handler's duplicate guard, by resolved coordinates: NIL, or the refusal."
  (note! world :duplicate)
  (when (member place (location-owned-places world subject) :test #'string=)
    (make-response 409 :duplicate-location)))

(defun location-provider-call! (world place during-provider)
  "The outside call. Counts, notes, and records whether a transaction was open.
Returns the resolved place, or NIL when the provider does not know it.
DURING-PROVIDER stands for what happens in the world while the call is out."
  (incf (world-outside-calls world))
  (note! world :provider)
  (when (world-in-transaction? world)
    (note! world :provider-in-transaction))
  (when during-provider
    (funcall during-provider world))
  (unless (string= place "nowhere") place))

(defun location-insert! (world context subject place)
  (let ((id (format nil "loc-~D" (1+ (length (world-store world))))))
    (store-put! world id (cons subject place))
    (idempotency-store! world context (make-response 201 :created id))))

(defun location-operation (world &key during-provider (fence-in-write? t))
  "FENCE-IN-WRITE? NIL builds the operation that forgets stage 7 in its write
transaction; only the MISFIT example uses it."
  (make-operation
   "create-location"
   (lambda (context)
     (let* ((principal (context-principal context))
            (subject (principal-subject principal))
            (place (member-value (context-members context) "place"))
            ;; Transaction one: a read. 7, then the limit.
            (read (with-transaction (world)
                    (or (fence-check world principal)
                        (location-limit-check world subject)
                        (make-response 200 :ok)))))
       (if (refusal? read)
           read
           ;; Outside every transaction.
           (if (null (location-provider-call! world place during-provider))
               (make-response 404 :place-not-found)
               ;; Transaction two: 7, 10, then the guards, then the insert.
               (with-transaction (world)
                 (or (and fence-in-write? (fence-check world principal))
                     (idempotency-recheck world context)
                     (location-limit-check world subject)
                     (location-duplicate-check world subject place)
                     (location-insert! world context subject place)))))))
   :permission :write
   :keyed? t))

(defun location-fixture ()
  "A world with subject a (may write) and subject r (may not)."
  (let ((world (make-world)))
    (add-principal! world "token-a" (make-principal "a" :permissions '(:write)))
    (add-principal! world "token-r" (make-principal "r"))
    world))

(defun location-request (&key (credential "token-a") (body "place=paris") (key "k1")
                              (media-type "text/members") length)
  (make-request :credential credential :body body
                :headers (append (and media-type (list (cons "content-type" media-type)))
                                 (and key (list (cons "idempotency-key" key)))
                                 (and length (list (cons "content-length" length))))))

(defun location-send (world request &key during-provider (fence-in-write? t))
  (run-request world (make-fake-app world) (make-fake-service world)
               (location-operation world :during-provider during-provider
                                         :fence-in-write? fence-in-write?)
               request))

(defun location-before-second! (world function)
  "Make FUNCTION run before the write transaction and not before the read.
The hook list runs before the NEXT transaction, so this is called from the
provider call, which happens after the read and before the write."
  (push function (world-before-transaction world)))

(defun location-after-provider (world)
  "What ran after the provider call, oldest first."
  (cdr (member :provider (ran world))))

(defun location-before-provider (world)
  "What ran before the provider call, oldest first."
  (let ((trace (ran world)))
    (ldiff trace (member :provider trace))))

(defun location-stored-record (body)
  "The idempotency record another request left for key k1 of subject a."
  (cons (list "a" "k1")
        (cons (list "create-location" "place=paris") (make-response 201 :created body))))

;;; Pairs of stages before the operation.

(define-example "two-transactions" "all"
    "a good request runs the read, the provider call and the write, in two transactions, the call outside both"
  (let* ((world (location-fixture))
         (response (location-send world (location-request))))
    (expect (answers? response 201 :created))
    (expect (equal (ran world)
                   '(:a :b :1 :2 :3 :5 :6 :operation :7 :limit :provider :7 :10 :limit :duplicate)))
    (expect (= (world-transactions world) 2))
    (expect (= (world-outside-calls world) 1))
    (expect (not (ran? world :provider-in-transaction)))
    (expect (equal (location-owned-places world "a") '("paris")))))

(define-example "two-transactions" "A < B" "the in-flight limit answers before the framing check"
  (let ((world (location-fixture)))
    (setf (world-in-flight-full? world) t)
    (expect (answers? (location-send world (location-request :media-type "text/plain"))
                      503 :service-unavailable))
    (expect (not (ran? world :b)))))

(define-example "two-transactions" "B < 1" "a wrong media type answers before authentication"
  (let ((world (location-fixture)))
    (expect (answers? (location-send world (location-request :credential "nobody"
                                                             :media-type "text/plain"))
                      415 :unsupported-media-type))
    (expect (not (ran? world :1)))))

(define-example "two-transactions" "1 < 2" "a fenced subject without the permission gets 403, not subject-deleted"
  (let ((world (location-fixture)))
    (push "r" (world-receipts world))
    (expect (answers? (location-send world (location-request :credential "token-r"))
                      403 :forbidden))
    (expect (not (ran? world :2)))))

(define-example "two-transactions" "2 < 3" "a fenced subject over its rate limit gets subject-deleted and is not counted"
  (let ((world (location-fixture)))
    (push "a" (world-receipts world))
    (push "a" (world-limited world))
    (expect (answers? (location-send world (location-request)) 401 :subject-deleted))
    (expect (zerop (limiter-count world "a")))))

(define-example "two-transactions" "3 < 5" "a limited subject with a bad body gets 429 and no body is read"
  (let ((world (location-fixture)))
    (push "a" (world-limited world))
    (expect (answers? (location-send world (location-request :body "nonsense")) 429 :rate-limited))
    (expect (zerop (world-body-reads world)))))

(define-example "two-transactions" "5 < 6" "a malformed body with a key already used gets 400, not the stored response"
  (let ((world (location-fixture)))
    (expect (answers? (location-send world (location-request)) 201 :created))
    (expect (answers? (location-send world (location-request :body "nonsense"))
                      400 :malformed-request))))

;;; Rules special to this operation.

(define-example "two-transactions" "read: 7" "a receipt present before the read is found by the read; no provider call"
  (let ((world (location-fixture)))
    ;; Stage 2 does not see it: it appears in a hook, before the read.
    (push (lambda (world) (push "a" (world-receipts world))) (world-before-transaction world))
    (expect (answers? (location-send world (location-request)) 401 :subject-deleted))
    (expect (ran? world :2))
    (expect (= (world-transactions world) 1))
    (expect (zerop (world-outside-calls world)))
    (expect (not (ran? world :provider)))))

(define-example "two-transactions" "write: 7" "a receipt that appears after the provider call is found by the write and nothing is written"
  (let ((world (location-fixture)))
    (expect (answers? (location-send
                       world (location-request)
                       :during-provider
                       (lambda (world)
                         (location-before-second!
                          world (lambda (world) (push "a" (world-receipts world))))))
                      401 :subject-deleted))
    (expect (= (world-transactions world) 2))
    (expect (= (world-outside-calls world) 1))
    (expect (null (world-store world)))
    (expect (null (world-idempotency world)))))

(define-example "two-transactions" "write: guards" "a duplicate that appears between the read and the write is refused by the write"
  (let ((world (location-fixture)))
    (expect (answers? (location-send
                       world (location-request)
                       :during-provider
                       (lambda (world)
                         (location-before-second!
                          world (lambda (world) (location-seed! world "a" "paris")))))
                      409 :duplicate-location))
    (expect (= (world-transactions world) 2))
    (expect (equal (location-owned-places world "a") '("paris")))
    (expect (= (length (world-store world)) 1))))

(define-example "two-transactions" "write: guards" "a location that takes the subject to its limit between the read and the write is refused by the write"
  (let ((world (location-fixture)))
    (location-seed! world "a" "rome")
    (expect (answers? (location-send
                       world (location-request)
                       :during-provider
                       (lambda (world)
                         (location-before-second!
                          world (lambda (world) (location-seed! world "a" "oslo")))))
                      409 :location-limit))
    (expect (= (length (world-store world)) 2))))

(define-example "two-transactions" "write: 10" "of two first uses of one key the second finds the record in the write transaction and replays it, inserting nothing more"
  (let ((world (location-fixture)))
    (let ((response (location-send
                     world (location-request)
                     :during-provider
                     (lambda (world)
                       (location-before-second!
                        world (lambda (world)
                                ;; What a concurrent first use leaves: its location AND its record.
                                (store-put! world "loc-1" (cons "a" "paris"))
                                (push (location-stored-record "loc-1")
                                      (world-idempotency world))))))))
      (expect (answers? response 201 :created))
      (expect (equal (response-body response) "loc-1"))
      (expect (= (world-transactions world) 2))
      (expect (equal (location-after-provider world) '(:7 :10)))
      (expect (= (length (world-store world)) 1))
      (expect (equal (location-owned-places world "a") '("paris"))))))

(define-example "two-transactions" "6" "a replay at the gate makes no provider call and opens no transaction"
  (let ((world (location-fixture)))
    (location-send world (location-request))
    (setf (world-trace world) '())
    (let ((response (location-send world (location-request))))
      (expect (answers? response 201 :created))
      (expect (equal (response-body response) "loc-1"))
      (expect (not (ran? world :operation)))
      (expect (= (world-outside-calls world) 1))
      (expect (= (world-transactions world) 2)))))

(define-example "two-transactions" "read: refusal" "a request over the limit is refused by the read with no provider call"
  (let ((world (location-fixture)))
    (location-seed! world "a" "rome")
    (location-seed! world "a" "oslo")
    (expect (answers? (location-send world (location-request)) 409 :location-limit))
    (expect (zerop (world-outside-calls world)))
    (expect (= (world-transactions world) 1))))

(define-example "two-transactions" "read: refusal" "the read does not check for a duplicate: it is by resolved coordinates, known after the provider call"
  (let ((world (location-fixture)))
    (location-seed! world "a" "paris")
    (expect (answers? (location-send world (location-request)) 409 :duplicate-location))
    (expect (= (world-outside-calls world) 1))
    (expect (= (world-transactions world) 2))
    (expect (not (member :duplicate (location-before-provider world))))))

(define-example "two-transactions" "provider" "a place the provider does not know is 404 after the read, with nothing written"
  (let ((world (location-fixture)))
    (expect (answers? (location-send world (location-request :body "place=nowhere"))
                      404 :place-not-found))
    (expect (= (world-transactions world) 1))
    (expect (= (world-outside-calls world) 1))
    (expect (null (world-store world)))))

(define-example "two-transactions" "provider" "the provider call runs while no transaction is open"
  (let ((world (location-fixture))
        (open-during-call :unset))
    (location-send world (location-request)
                   :during-provider (lambda (world)
                                      (setf open-during-call (world-in-transaction? world))))
    (expect (null open-during-call))))

(define-example "two-transactions" "provider" "a provider call after a transaction is refused: the client gets the bare refusal and the call is not undone"
  (let ((world (location-fixture)))
    (let ((response (location-send
                     world (location-request)
                     :during-provider
                     (lambda (world)
                       (location-before-second!
                        world (lambda (world) (push "a" (world-receipts world))))))))
      (expect (answers? response 401 :subject-deleted))
      (expect (= (world-outside-calls world) 1)))))

;;; Order inside the write transaction.

(define-example "two-transactions" "write: 7 < 10" "a fenced subject whose limit is also reached gets subject-deleted, and neither the re-check nor the guards run"
  (let ((world (location-fixture)))
    (location-seed! world "a" "rome")
    (expect (answers? (location-send
                       world (location-request)
                       :during-provider
                       (lambda (world)
                         (location-before-second!
                          world (lambda (world)
                                  (push "a" (world-receipts world))
                                  (location-seed! world "a" "oslo")))))
                      401 :subject-deleted))
    (expect (equal (location-after-provider world) '(:7)))))

(define-example "two-transactions" "write: 10 < guards" "a request whose key was stored meanwhile and which would also meet a duplicate gets the stored response"
  (let ((world (location-fixture)))
    (let ((response (location-send
                     world (location-request)
                     :during-provider
                     (lambda (world)
                       (location-before-second!
                        world (lambda (world)
                                (location-seed! world "a" "paris")
                                (push (location-stored-record "loc-9")
                                      (world-idempotency world))))))))
      (expect (answers? response 201 :created))
      (expect (equal (response-body response) "loc-9"))
      (expect (equal (location-after-provider world) '(:7 :10)))
      (expect (= (length (world-store world)) 1)))))

;;; Limits and misfits.

(define-example "two-transactions" "LIMIT" "LIMIT: stages 7 to 10 are not ordered by the function: an operation that forgets stage 7 in its write is accepted and writes for a purged subject; only a behaviour test catches it"
  (let ((world (location-fixture)))
    (let ((response (location-send
                     world (location-request)
                     :fence-in-write? nil
                     :during-provider
                     (lambda (world)
                       (location-before-second!
                        world (lambda (world) (push "a" (world-receipts world))))))))
      (expect (answers? response 201 :created))
      (expect (equal (location-owned-places world "a") '("paris"))))))

(define-example "two-transactions" "write: 10" "two first uses of one key both call the provider; the second replays and one location exists (ADR 0013 accepts the second call)"
  (let* ((world (location-fixture))
         (sent-other? nil)
         (other nil))
    (let ((response (location-send
                     world (location-request)
                     :during-provider
                     (lambda (world)
                       (unless sent-other?
                         ;; The other request with the same key runs to the end while this
                         ;; one's call is out.
                         (setf sent-other? t
                               other (location-send world (location-request))))))))
      (expect (answers? other 201 :created))
      (expect (answers? response 201 :created))
      (expect (equal (response-body response) (response-body other)))
      (expect (= (world-outside-calls world) 2))
      (expect (= (length (world-store world)) 1)))))

(define-example "two-transactions" "MISFIT" "MISFIT: record: a retry whose read meets the limit its twin's insert reached gets location-limit, not the replay (ADR 0018 puts the re-check only in the write)"
  (let ((world (location-fixture))
        (first nil))
    ;; The subject holds limit minus one. Request A and its retry B both pass
    ;; stage 6 (no record yet). A runs to the end before B's read.
    (location-seed! world "a" "rome")
    (push (lambda (world)
            (setf first (location-send world (location-request))))
          (world-before-transaction world))
    (let ((second (location-send world (location-request))))
      (expect (answers? first 201 :created))
      (expect (= (length (location-owned-places world "a")) *location-limit*))
      (expect (answers? second 409 :location-limit))
      (expect (= (world-outside-calls world) 1))
      (expect (= (length (world-store world)) 2)))))
