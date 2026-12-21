;;;; Spike 6, an unauthenticated operation: Koseki's sign-in. No principal,
;;;; so no stages 1 to 3, no stage 7, and no idempotency key, so no stage 6
;;;; and no re-check. Stages A and B apply. Koseki has no fence.
;;;;
;;;; Body: login=<name>;password=<text>. A budget of three units for each login
;;;; name. Per ADR 0014 the budget is in-process state of the service
;;;; instance, not persisted: the fixture (a SIGN-IN-RIG) owns a hash table of
;;;; counts and three closures over it, RESERVE!, REFUND! and SETTLE!. The
;;;; world's store holds only accounts, under "sign-in-account:<login>", value
;;;; the password (no hashing is modelled).
;;;;
;;;; Where the budget sits: ADR 0018 puts it inside stage 5, after the parse
;;;; (400) and before other validation (422). The only hook the interface
;;;; gives for stage 5 is :VALIDATE, which closes over the rig. It reserves a
;;;; unit on admission and refunds it if the request then fails other
;;;; validation, since that attempt ends with no verification result (ADR
;;;; 0014, "Counting at admission"). The handler keeps the unit after a wrong
;;;; password or an unknown login, and settles (clears) it on success. See the
;;;; MISFIT example for what ties the reservation to the settlement.

(in-package #:request-stages)

(defparameter *sign-in-budget* 3
  "Units admitted for one login name. The fourth attempt is refused.")

(defstruct (sign-in-rig (:constructor %make-sign-in-rig (world counts reserve! refund! settle!)))
  "WORLD holds the accounts. COUNTS is the in-process budget: a mutable hash
table, login -> units, not part of WORLD."
  (world nil :read-only t)
  (counts nil :read-only t)
  (reserve! nil :read-only t)   ; (login) -> one more unit held
  (refund! nil :read-only t)    ; (login) -> one unit given back
  (settle! nil :read-only t))   ; (login) -> every unit of the login cleared

(defun sign-in-account-id (login)
  (format nil "sign-in-account:~A" login))

(defun sign-in-count (rig login)
  "The units held for LOGIN. No trace entry."
  (gethash login (sign-in-rig-counts rig) 0))

(defun sign-in-counted (rig)
  "How many logins hold any unit."
  (hash-table-count (sign-in-rig-counts rig)))

(defun sign-in-set-count! (rig login count)
  (if (zerop count)
      (remhash login (sign-in-rig-counts rig))
      (setf (gethash login (sign-in-rig-counts rig)) count))
  count)

(defun sign-in-validate (rig)
  "Stage 5 after the parse: the login name, then the budget, then the rest."
  (lambda (members request)
    (declare (ignore request))
    (let ((login (member-value members "login")))
      (cond ((or (null login) (string= login ""))
             ;; Names no login name: malformed, not counted.
             (make-response 400 :malformed-request))
            ((>= (sign-in-count rig login) *sign-in-budget*)
             (make-response 429 :rate-limited))
            (t
             ;; Admitted: one unit is reserved.
             (funcall (sign-in-rig-reserve! rig) login)
             (unless (member-value members "password")
               ;; No verification will run: the unit is refunded.
               (funcall (sign-in-rig-refund! rig) login)
               (make-response 422 :validation-failed)))))))

(defun sign-in-operation (rig &key (settle? t))
  "The operation. SETTLE? NIL is a handler that forgets to settle a success."
  (make-operation
   "sign-in"
   (lambda (context)
     (let ((login (member-value (context-members context) "login"))
           (password (member-value (context-members context) "password"))
           (world (sign-in-rig-world rig)))
       (with-transaction (world)
         (let ((stored (nth-value 1 (lookup world (sign-in-account-id login)))))
           (cond ((and stored (string= stored password))
                  ;; Success clears the unit.
                  (when settle?
                    (funcall (sign-in-rig-settle! rig) login))
                  (make-response 200 :signed-in login))
                 ;; A verification that did not match keeps its unit.
                 (t (make-response 401 :authentication-failed)))))))
   :authenticated? nil
   :validate (sign-in-validate rig)))

(defun sign-in-fixture ()
  "A rig: a world with accounts ann (password pw-ann) and bob (password
pw-bob), no fence and no principals, and an empty budget."
  (let* ((world (make-world))
         (counts (make-hash-table :test 'equal)))
    (store-put! world (sign-in-account-id "ann") "pw-ann")
    (store-put! world (sign-in-account-id "bob") "pw-bob")
    (%make-sign-in-rig
     world counts
     (lambda (login) (incf (gethash login counts 0)))
     (lambda (login)
       (if (<= (gethash login counts 0) 1)
           (remhash login counts)
           (decf (gethash login counts))))
     (lambda (login) (remhash login counts)))))

(defun sign-in-request (&key (body "login=ann;password=pw-ann") credential key
                             (media-type "text/members") length)
  (make-request :credential credential :body body
                :headers (append (and media-type (list (cons "content-type" media-type)))
                                 (and key (list (cons "idempotency-key" key)))
                                 (and length (list (cons "content-length" length))))))

(defun send-sign-in (rig request &key (operation (sign-in-operation rig)))
  (let ((world (sign-in-rig-world rig)))
    (run-request world (make-fake-app world) (make-fake-service world :fence? nil)
                 operation request)))

(defun sign-in-transactions (rig)
  (world-transactions (sign-in-rig-world rig)))

(defun sign-in-lookups (rig)
  "How many times a stored account was looked up."
  (count :8 (world-trace (sign-in-rig-world rig))))

(defun sign-in-attempt! (rig login password)
  (send-sign-in rig (sign-in-request :body (format nil "login=~A;password=~A" login password))))

;;; Pairs.

(define-example "unauthenticated" "all"
  "a good sign-in passes A, B, 5, then the operation; its transaction looks up the account"
  (let* ((rig (sign-in-fixture))
         (response (send-sign-in rig (sign-in-request))))
    (expect (answers? response 200 :signed-in))
    (expect (equal (ran (sign-in-rig-world rig)) '(:a :b :5 :operation :8)))
    (expect (= (sign-in-transactions rig) 1))))

(define-example "unauthenticated" "A < B"
  "the in-flight limit answers before the framing check"
  (let ((rig (sign-in-fixture)))
    (setf (world-in-flight-full? (sign-in-rig-world rig)) t)
    (expect (answers? (send-sign-in rig (sign-in-request :media-type "text/plain"))
                      503 :service-unavailable))
    (expect (not (ran? (sign-in-rig-world rig) :b)))))

(define-example "unauthenticated" "B < 5"
  "a declared length over the limit is refused and the body is not read, so nothing is counted"
  (let ((rig (sign-in-fixture)))
    (expect (answers? (send-sign-in rig (sign-in-request :length "5000")) 413 :payload-too-large))
    (expect (zerop (world-body-reads (sign-in-rig-world rig))))
    (expect (zerop (sign-in-count rig "ann")))))

(define-example "unauthenticated" "5: parse < budget"
  "an unparseable body is 400 even when every login is over budget, and counts nothing"
  (let ((rig (sign-in-fixture)))
    (sign-in-set-count! rig "ann" *sign-in-budget*)
    (expect (answers? (send-sign-in rig (sign-in-request :body "nonsense")) 400 :malformed-request))
    (expect (= (sign-in-count rig "ann") *sign-in-budget*))
    (expect (zerop (sign-in-transactions rig)))))

(define-example "unauthenticated" "5: budget < other validation"
  "a request over budget with no password is 429, not 422"
  (let ((rig (sign-in-fixture)))
    (sign-in-set-count! rig "ann" *sign-in-budget*)
    (expect (answers? (send-sign-in rig (sign-in-request :body "login=ann")) 429 :rate-limited))
    (expect (= (sign-in-count rig "ann") *sign-in-budget*))))

(define-example "unauthenticated" "5 < operation"
  "a request with no password under budget is 422 and no transaction runs"
  (let ((rig (sign-in-fixture)))
    (expect (answers? (send-sign-in rig (sign-in-request :body "login=ann")) 422 :validation-failed))
    (expect (zerop (sign-in-transactions rig)))
    (expect (not (ran? (sign-in-rig-world rig) :operation)))))

;;; Rules special to the operation.

(define-example "unauthenticated" "rule: malformed"
  "a body that cannot be parsed is not counted against any budget"
  (let ((rig (sign-in-fixture)))
    (expect (answers? (send-sign-in rig (sign-in-request :body "login")) 400 :malformed-request))
    (expect (answers? (send-sign-in rig (sign-in-request :body "login=ann;;")) 400 :malformed-request))
    (expect (answers? (send-sign-in rig (sign-in-request :body "")) 400 :malformed-request))
    (expect (zerop (sign-in-counted rig)))))

(define-example "unauthenticated" "rule: no login name"
  "a body with no login name, or an empty one, is 400 and not counted"
  (let ((rig (sign-in-fixture)))
    (expect (answers? (send-sign-in rig (sign-in-request :body "password=pw-ann")) 400 :malformed-request))
    (expect (answers? (send-sign-in rig (sign-in-request :body "login=;password=x")) 400 :malformed-request))
    (expect (zerop (sign-in-counted rig)))
    (expect (zerop (sign-in-transactions rig)))))

(define-example "unauthenticated" "rule: budget before password"
  "after three failures the right password is refused with 429, before any lookup, in no transaction"
  (let ((rig (sign-in-fixture)))
    (dolist (attempt '(1 2 3))
      (declare (ignore attempt))
      (expect (answers? (sign-in-attempt! rig "ann" "wrong") 401 :authentication-failed)))
    (expect (= (sign-in-count rig "ann") 3))
    (let ((transactions (sign-in-transactions rig))
          (lookups (sign-in-lookups rig)))
      (expect (answers? (sign-in-attempt! rig "ann" "pw-ann") 429 :rate-limited))
      (expect (= transactions (sign-in-transactions rig)))
      (expect (= lookups (sign-in-lookups rig)))
      (expect (= (sign-in-count rig "ann") 3)))))

(define-example "unauthenticated" "rule: budget is per login name"
  "one login over budget does not refuse another"
  (let ((rig (sign-in-fixture)))
    (sign-in-set-count! rig "ann" *sign-in-budget*)
    (expect (answers? (sign-in-attempt! rig "bob" "pw-bob") 200 :signed-in))))

(define-example "unauthenticated" "rule: outcomes"
  "wrong password and unknown login are the same 401 and keep their unit; success leaves none"
  (let ((rig (sign-in-fixture)))
    (expect (answers? (sign-in-attempt! rig "ann" "wrong") 401 :authentication-failed))
    (expect (answers? (sign-in-attempt! rig "nobody" "x") 401 :authentication-failed))
    (expect (= (sign-in-count rig "ann") 1))
    (expect (= (sign-in-count rig "nobody") 1))
    (expect (answers? (sign-in-attempt! rig "ann" "pw-ann") 200 :signed-in))
    (expect (zerop (sign-in-count rig "ann")))))

(define-example "unauthenticated" "rule: no principal"
  "stages 1, 2, 3, 6 and 7 do not run, and no rate limiter is touched"
  (let ((rig (sign-in-fixture)))
    (send-sign-in rig (sign-in-request))
    (expect (null (intersection (ran (sign-in-rig-world rig)) '(:1 :2 :3 :4 :6 :7))))
    (expect (null (world-limiter-counts (sign-in-rig-world rig))))))

(define-example "unauthenticated" "rule: credential header"
  "a request with a credential and an idempotency key is treated as one without"
  (let* ((plain-rig (sign-in-fixture))
         (headed-rig (sign-in-fixture))
         (plain (sign-in-rig-world plain-rig))
         (headed (sign-in-rig-world headed-rig)))
    (add-principal! headed "token-x" (make-principal "x"))
    (let ((a (send-sign-in plain-rig (sign-in-request)))
          (b (send-sign-in headed-rig (sign-in-request :credential "token-x" :key "k1")))
          (c (send-sign-in headed-rig (sign-in-request :credential "token-x" :key "k1"))))
      (expect (answers? a 200 :signed-in))
      (expect (answers? b 200 :signed-in))
      (expect (answers? c 200 :signed-in))
      (expect (equal (ran plain) (subseq (ran headed) 0 (length (ran plain)))))
      (expect (null (world-idempotency headed)))
      (expect (= (sign-in-transactions headed-rig) 2)))
    (let ((rig (sign-in-fixture)))
      (expect (answers? (send-sign-in rig (sign-in-request :credential "bad-token"))
                        200 :signed-in)))))

;;; Budget state and the refund.

(define-example "unauthenticated" "5: budget in stage 5, no transaction"
  "the budget is checked and reserved in stage 5 with no transaction open, and nothing is written to the world's store"
  (let* ((rig (sign-in-fixture))
         (store-before (world-store (sign-in-rig-world rig))))
    (expect (answers? (sign-in-attempt! rig "ann" "wrong") 401 :authentication-failed))
    (expect (= (sign-in-count rig "ann") 1))
    (expect (eq store-before (world-store (sign-in-rig-world rig))))
    (let ((rig (sign-in-fixture)))
      (sign-in-set-count! rig "ann" *sign-in-budget*)
      (expect (answers? (send-sign-in rig (sign-in-request)) 429 :rate-limited))
      (expect (zerop (sign-in-transactions rig)))
      (expect (not (world-in-transaction? (sign-in-rig-world rig))))
      (expect (null (remove-if-not (lambda (entry) (search "budget" (car entry)))
                                   (world-store (sign-in-rig-world rig))))))))

(define-example "unauthenticated" "rule: refund on no verification"
  "a request admitted by the budget and then refused 422 gives its unit back; three of them do not lock the login out"
  (let ((rig (sign-in-fixture)))
    (sign-in-set-count! rig "ann" 1)
    (expect (answers? (send-sign-in rig (sign-in-request :body "login=ann")) 422 :validation-failed))
    (expect (= (sign-in-count rig "ann") 1))
    (sign-in-set-count! rig "ann" 0)
    (dolist (attempt '(1 2 3))
      (declare (ignore attempt))
      (expect (answers? (send-sign-in rig (sign-in-request :body "login=ann")) 422 :validation-failed)))
    (expect (zerop (sign-in-count rig "ann")))
    (expect (answers? (sign-in-attempt! rig "ann" "pw-ann") 200 :signed-in))))

;;; Misfits. Each states what the record requires and asserts what happens.

(define-example "unauthenticated" "MISFIT: function: reservation and settlement are not tied"
  "MISFIT: a unit reserved in stage 5 must be settled by the operation, and nothing in run-request ties the two; a handler that forgets to settle keeps the unit after a successful sign-in"
  ;; The reservation is the :VALIDATE hook (the rig's RESERVE! closure) and
  ;; the settlement is a call the handler makes (the SETTLE! closure). The
  ;; function RUN-REQUEST calls the first and the handler the second; it
  ;; neither checks that every reservation was settled nor settles for the
  ;; handler.
  (let ((careful (sign-in-fixture))
        (forgetful (sign-in-fixture)))
    (expect (answers? (send-sign-in careful (sign-in-request)) 200 :signed-in))
    (expect (zerop (sign-in-count careful "ann")))
    (expect (answers? (send-sign-in forgetful (sign-in-request)
                                    :operation (sign-in-operation forgetful :settle? nil))
                      200 :signed-in))
    (expect (= (sign-in-count forgetful "ann") 1))))
