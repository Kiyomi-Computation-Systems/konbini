;;;; Spike 6, an operation with a revision check. Update account: an
;;;; administrator changes another account's state or permissions. Modelled
;;;; on Koseki's KAC-03, with the deletion fence kept in (the real Koseki has
;;;; none) so that every stage is present.
;;;;
;;;; Stage 1: authenticated, needs :admin; a body rule: an :api-token
;;;; principal may not send a permissions member that contains admin.
;;;; Stage 4: If-Match required. Stage 5: target, and one of state or
;;;; permissions. Stage 6: idempotency key. In one transaction: 7 fence,
;;;; 8 lookup (404), 9 stored-state authorization (a protected target is 403)
;;;; then the revision comparison, 10 re-check then the write.

(in-package #:request-stages)

(defun revision-split (text)
  "The comma-separated parts of TEXT; NIL for NIL."
  (and text
       (nlet walk ((start 0) (parts '()))
         (let ((end (or (position #\, text :start start) (length text))))
           (let ((parts (cons (subseq text start end) parts)))
             (if (>= end (length text))
                 (nreverse parts)
                 (walk (1+ end) parts)))))))

(defun revision-operation (world)
  (make-operation
   "update-account"
   (lambda (context)
     (let ((target (member-value (context-members context) "target"))
           (state (member-value (context-members context) "state"))
           (permissions (member-value (context-members context) "permissions")))
       (with-transaction (world)
         (or (fence-check world (context-principal context))
             (multiple-value-bind (revision value) (lookup world target)
               (if (null revision)
                   (make-response 404 :not-found)
                   (or (progn
                         ;; Stage 9, first half: authorization from stored state.
                         (note! world :9-authorization)
                         (when (getf value :protected?)
                           (make-response 403 :forbidden)))
                       (revision-check world (context-validator context) revision)
                       (idempotency-recheck world context)
                       (let ((new (store-put! world target
                                              (list :state (or state (getf value :state))
                                                    :permissions (or permissions
                                                                     (getf value :permissions))
                                                    :protected? (getf value :protected?)))))
                         (idempotency-store! world context
                                             (make-response 200 :updated new))))))))))
   :permission :admin
   :body-rule (lambda (principal) (eq (principal-kind principal) :api-token))
   :authorize (lambda (principal request members)
                (declare (ignore request principal))
                (when (member "admin" (revision-split (member-value members "permissions"))
                              :test #'string=)
                  (make-response 403 :forbidden)))
   :validator-required? t
   :validate (lambda (members request)
               (declare (ignore request))
               (unless (and (member-value members "target")
                            (or (member-value members "state")
                                (member-value members "permissions")))
                 (make-response 422 :validation-failed)))
   :keyed? t))

(defun revision-fixture ()
  "Subject adm (session, admin), api (api token, admin), usr (no permission).
Target t1 is at revision 1; p1 is protected, at revision 1."
  (let ((world (make-world)))
    (add-principal! world "token-adm" (make-principal "adm" :permissions '(:admin)))
    (add-principal! world "token-api"
                    (make-principal "api" :kind :api-token :permissions '(:admin)))
    (add-principal! world "token-usr" (make-principal "usr"))
    (store-put! world "t1" (list :state "active"))
    (store-put! world "p1" (list :state "active" :protected? t))
    world))

(defun revision-request (&key (credential "token-adm") (body "target=t1;state=disabled")
                              (if-match "1") key (media-type "text/members") length)
  (make-request :credential credential :body body
                :headers (append (and media-type (list (cons "content-type" media-type)))
                                 (and if-match (list (cons "if-match" if-match)))
                                 (and key (list (cons "idempotency-key" key)))
                                 (and length (list (cons "content-length" length))))))

(defun revision-send (world request)
  (run-request world (make-fake-app world) (make-fake-service world) (revision-operation world)
               request))

(defun revision-stored (world id)
  (cdr (assoc id (world-store world) :test #'equal)))

;;; Whole request.

(define-example "revision" "all" "a good request passes A, B, 1, 2, 3, 4, 5, 6, then 7, 8, 9 and 10"
  (let* ((world (revision-fixture))
         (response (revision-send world (revision-request :key "k1"))))
    (expect (answers? response 200 :updated))
    (expect (equal (ran world)
                   '(:a :b :1 :2 :3 :4 :5 :6 :operation :7 :8 :9-authorization :9 :10)))
    (expect (= (world-transactions world) 1))
    (expect (= (world-body-reads world) 1))
    (expect (equal (revision-stored world "t1") '(2 :state "disabled" :permissions nil
                                                  :protected? nil)))))

;;; Adjacent pairs.

(define-example "revision" "A < B" "the in-flight limit answers before the framing check"
  (let ((world (revision-fixture)))
    (setf (world-in-flight-full? world) t)
    (expect (answers? (revision-send world (revision-request :media-type "text/plain"))
                      503 :service-unavailable))
    (expect (not (ran? world :b)))))

(define-example "revision" "B < 1" "a wrong media type answers before authentication"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :credential "nobody"
                                                             :media-type "text/plain"))
                      415 :unsupported-media-type))
    (expect (not (ran? world :1)))))

(define-example "revision" "1 < 2" "a fenced subject without the permission gets 403, not subject-deleted"
  (let ((world (revision-fixture)))
    (push "usr" (world-receipts world))
    (expect (answers? (revision-send world (revision-request :credential "token-usr"))
                      403 :forbidden))
    (expect (not (ran? world :2)))))

(define-example "revision" "2 < 3" "a fenced subject over its limit gets subject-deleted and is not counted"
  (let ((world (revision-fixture)))
    (push "adm" (world-receipts world))
    (push "adm" (world-limited world))
    (expect (answers? (revision-send world (revision-request)) 401 :subject-deleted))
    (expect (zerop (limiter-count world "adm")))))

(define-example "revision" "3 < 4" "a limited subject without a validator gets 429, not 428"
  (let ((world (revision-fixture)))
    (push "adm" (world-limited world))
    (expect (answers? (revision-send world (revision-request :if-match nil)) 429 :rate-limited))
    (expect (not (ran? world :4)))))

(define-example "revision" "4 < 5" "a missing validator with a bad body gets 428 and no body is read"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :if-match nil :body "nonsense"))
                      428 :precondition-required))
    (expect (zerop (world-body-reads world)))
    (expect (not (ran? world :5)))))

(define-example "revision" "5 < 6" "an invalid body with a key already used gets validation-failed, not a replay"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :key "k1")) 200 :updated))
    (expect (answers? (revision-send world (revision-request :key "k1" :body "state=x"))
                      422 :validation-failed))))

(define-example "revision" "6 < 7" "CANNOT BE TOLD APART: a replay at stage 6 opens no transaction, so no fence check runs"
  ;; The only way a receipt appears after stage 2 is a hook, and hooks run
  ;; after stage 6, just before the transaction. A receipt present at stage 2
  ;; is refused there. So no request is refused by both 6 and 7 with 6 first
  ;; being observable; this shows what can be shown: the replay does not
  ;; reach stage 7.
  (let ((world (revision-fixture)))
    (revision-send world (revision-request :key "k1"))
    (setf (world-trace world) '())
    (let ((response (revision-send world (revision-request :key "k1"))))
      (expect (answers? response 200 :updated))
      (expect (not (ran? world :7)))
      (expect (not (ran? world :operation)))
      (expect (= (world-transactions world) 1)))))

(define-example "revision" "7 < 8" "a fence receipt found in the transaction answers before the lookup"
  (let ((world (revision-fixture)))
    (push (lambda (world) (push "adm" (world-receipts world))) (world-before-transaction world))
    (expect (answers? (revision-send world (revision-request :body "target=nobody;state=x"))
                      401 :subject-deleted))
    (expect (ran? world :7))
    (expect (not (ran? world :8)))))

(define-example "revision" "8 < 9" "an absent target with a stale validator gets 404, not 412"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :body "target=nobody;state=x"
                                                             :if-match "9"))
                      404 :not-found))
    (expect (ran? world :8))
    (expect (not (ran? world :9-authorization)))
    (expect (not (ran? world :9)))))

(define-example "revision" "9" "stored-state authorization answers 403 before the revision comparison"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :body "target=p1;state=x"
                                                             :if-match "9"))
                      403 :forbidden))
    (expect (ran? world :9-authorization))
    (expect (not (ran? world :9)))
    (expect (not (ran? world :10)))))

(define-example "revision" "9 < 10" "a stale validator whose key was stored meanwhile gets 412, not the stored response"
  (let ((world (revision-fixture)))
    (push (lambda (world)
            (push (cons (list "adm" "k1")
                        (cons (list "update-account" "target=t1;state=disabled")
                              (make-response 200 :updated 2)))
                  (world-idempotency world)))
          (world-before-transaction world))
    (expect (answers? (revision-send world (revision-request :key "k1" :if-match "9"))
                      412 :revision-precondition-failed))
    (expect (ran? world :9))
    (expect (not (ran? world :10)))))

(define-example "revision" "10" "with a current validator a key stored meanwhile is replayed and nothing is written"
  (let ((world (revision-fixture)))
    (push (lambda (world)
            (push (cons (list "adm" "k1")
                        (cons (list "update-account" "target=t1;state=disabled")
                              (make-response 200 :updated 7)))
                  (world-idempotency world)))
          (world-before-transaction world))
    (let ((response (revision-send world (revision-request :key "k1"))))
      (expect (answers? response 200 :updated))
      (expect (eql (response-body response) 7))
      (expect (eql (car (revision-stored world "t1")) 1)))))

;;; Rules special to this operation.

(define-example "revision" "body rule" "a token granting admin gets 403 before 428 and before 422"
  (let ((world (revision-fixture)))
    ;; No validator, and no target: 428 and 422 would both refuse it.
    (expect (answers? (revision-send world (revision-request :credential "token-api"
                                                             :if-match nil
                                                             :body "permissions=read,admin"))
                      403 :forbidden))
    (expect (not (ran? world :2)))
    (expect (not (ran? world :4)))
    (expect (= (world-body-reads world) 1))))

(define-example "revision" "body rule" "a token whose body does not name admin passes stage 1 and the body is read once"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :credential "token-api"
                                                             :body "target=t1;permissions=read"))
                      200 :updated))
    (expect (= (world-body-reads world) 1))))

(define-example "revision" "body rule" "a session administrator may grant admin"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :body "target=t1;permissions=admin"))
                      200 :updated))))

(define-example "revision" "body rule" "a body that cannot be parsed is 400 at stage 1 for a token"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :credential "token-api"
                                                             :if-match nil :body "nonsense"))
                      400 :malformed-request))
    (expect (not (ran? world :2)))
    (expect (not (ran? world :4)))
    (expect (= (world-body-reads world) 1))))

(define-example "revision" "body rule" "a token without the permission gets 403 and its body is not read"
  (let ((world (revision-fixture)))
    (add-principal! world "token-weak" (make-principal "weak" :kind :api-token))
    (expect (answers? (revision-send world (revision-request :credential "token-weak"
                                                             :body "nonsense"))
                      403 :forbidden))
    (expect (zerop (world-body-reads world)))))

(define-example "revision" "body rule" "for a session principal no body is read before stage 5"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :if-match nil :body "nonsense"))
                      428 :precondition-required))
    (expect (zerop (world-body-reads world)))
    ;; With the validator, the malformed body is 400 at stage 5, not stage 1.
    (expect (answers? (revision-send world (revision-request :body "nonsense"))
                      400 :malformed-request))
    (expect (ran? world :5))
    (expect (= (world-body-reads world) 1))))

(define-example "revision" "428 < 422 < 412" "a missing validator beats an invalid body, which beats a stale validator"
  (let ((world (revision-fixture)))
    (expect (answers? (revision-send world (revision-request :if-match nil :body "state=x"))
                      428 :precondition-required))
    (expect (answers? (revision-send world (revision-request :if-match "9" :body "state=x"))
                      422 :validation-failed))
    (expect (zerop (world-transactions world)))
    (expect (answers? (revision-send world (revision-request :if-match "9"))
                      412 :revision-precondition-failed))
    (expect (= (world-transactions world) 1))))

(define-example "revision" "key and validator" "the second of two concurrent requests gets 412 and its retry is replayed at stage 6"
  (let ((world (revision-fixture)))
    ;; The first request commits between the second's stage 6 and its
    ;; transaction: it writes revision 2 and stores the record for key k1.
    (push (lambda (world) (revision-send world (revision-request :key "k1")))
          (world-before-transaction world))
    (expect (answers? (revision-send world (revision-request :key "k1"))
                      412 :revision-precondition-failed))
    (expect (eql (car (revision-stored world "t1")) 2))
    (setf (world-trace world) '())
    (let ((retry (revision-send world (revision-request :key "k1"))))
      (expect (answers? retry 200 :updated))
      (expect (eql (response-body retry) 2))
      (expect (ran? world :6))
      (expect (not (ran? world :operation)))
      (expect (eql (car (revision-stored world "t1")) 2)))))

(define-example "revision" "transaction" "a refusal inside the transaction leaves nothing written"
  (let ((world (revision-fixture)))
    (revision-send world (revision-request :key "k1" :if-match "9"))
    (expect (eql (car (revision-stored world "t1")) 1))
    (expect (null (world-idempotency world)))))

;;; Observations, not misfits of the stage function.

(define-example "revision" "MISFIT: fingerprint" "MISFIT: the idempotency fingerprint omits If-Match, so a retry with another validator is replayed"
  ;; ADR 0018 says only "a different request" is key-reused; ADR 0003 owns
  ;; what a request is. The core's fingerprint is (operation-name body). What
  ;; happens: the same key and body with another validator replays.
  (let ((world (revision-fixture)))
    (revision-send world (revision-request :key "k1"))
    (expect (answers? (revision-send world (revision-request :key "k1" :if-match "42"))
                      200 :updated))))
