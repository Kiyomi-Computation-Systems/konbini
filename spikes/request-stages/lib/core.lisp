;;;; Spike 6, shared core: a request and a response, a fake world for the
;;;; stages to act on, the one stage function of ADR 0018 ("Request stages
;;;; in konbini.lib.http"), the helpers an operation calls inside its own
;;;; transaction, and the example harness.

(defpackage #:request-stages
  (:use #:common-lisp)
  (:import-from #:serapeum #:nlet))

(in-package #:request-stages)

(define-condition expectation-failed (error)
  ((what :initarg :what :reader expectation-what))
  (:report (lambda (condition stream)
             (format stream "expected ~S" (expectation-what condition)))))

(define-condition malformed-body (error) ()
  (:report "the body cannot be parsed"))

;;; Request and response.

(defstruct (request (:constructor make-request (&key credential headers body)))
  "HEADERS is an alist of (lower-case name . value). BODY is a string or NIL.
CREDENTIAL is what the client presents, or NIL."
  (credential nil :read-only t)
  (headers '() :read-only t)
  (body nil :read-only t))

(defun header (request name)
  (cdr (assoc name (request-headers request) :test #'string=)))

(defun declared-length (request)
  "The Content-Length the request declares, or NIL. Stage B reads headers
only, so it never looks at the body itself."
  (let ((declared (header request "content-length")))
    (and declared (parse-integer declared))))

(defstruct (response (:constructor make-response (status code &optional body)))
  (status 200 :read-only t)
  (code nil :read-only t)
  (body nil :read-only t))

(defun refusal? (response)
  (>= (response-status response) 400))

(defun parse-body (text)
  "The members of a body: an alist of (name . value) from \"name=value;...\".
Signals MALFORMED-BODY for anything else. The spike's stand-in for JSON."
  (when (or (null text) (string= text ""))
    (error 'malformed-body))
  (nlet walk ((start 0) (members '()))
    (let* ((end (or (position #\; text :start start) (length text)))
           (equals (position #\= text :start start :end end)))
      (unless (and equals (> equals start))
        (error 'malformed-body))
      (let ((members (acons (subseq text start equals) (subseq text (1+ equals) end) members)))
        (if (>= end (length text))
            (nreverse members)
            (walk (1+ end) members))))))

(defun member-value (members name)
  (cdr (assoc name members :test #'string=)))

;;; The fake world: everything the stages read or write. Mutable; it is the
;;; shell of this spike.

(defstruct (world (:constructor make-world ()))
  (trace '())                 ; what ran, newest first: stage names and notes
  (in-flight-full? nil)       ; stage A refuses
  (principals '())            ; alist credential -> principal
  (receipts '())              ; subjects with a deletion receipt (the fence)
  (limited '())               ; subjects over their rate limit
  (limiter-counts '())        ; alist subject -> requests counted
  (idempotency '())           ; alist (subject key) -> (fingerprint . response)
  (store '())                 ; alist id -> (revision . value)
  (before-transaction '())    ; functions of the world, run once each before the next transaction
  (transactions 0)
  (in-transaction? nil)
  (body-reads 0)
  (outside-calls 0))

(defstruct (principal (:constructor make-principal (subject &key (kind :session) permissions)))
  (subject nil :read-only t)
  (kind :session :read-only t)        ; :session or :api-token
  (permissions '() :read-only t))

(defun note! (world what)
  (push what (world-trace world))
  what)

(defun ran (world)
  "What ran, oldest first."
  (reverse (world-trace world)))

(defun ran? (world what)
  (and (member what (world-trace world) :test #'equal) t))

(defun add-principal! (world credential principal)
  (push (cons credential principal) (world-principals world))
  principal)

(defun limiter-count (world subject)
  (or (cdr (assoc subject (world-limiter-counts world) :test #'string=)) 0))

;;; The service's transaction. ADR 0001: the service operation owns it. The
;;; stage function below never calls this.

(defun call-in-transaction (world function)
  "Run FUNCTION in a transaction of the service's database. It returns a
response; a refusal rolls back what the transaction wrote, anything else
commits. Hooks in BEFORE-TRANSACTION run first, outside it: they stand for
what another process does between the stages and this transaction."
  (let ((hooks (reverse (world-before-transaction world))))
    (setf (world-before-transaction world) '())
    (dolist (hook hooks)
      (funcall hook world)))
  (let ((store (world-store world))
        (idempotency (world-idempotency world)))
    (incf (world-transactions world))
    (setf (world-in-transaction? world) t)
    (let ((response (unwind-protect (funcall function)
                      (setf (world-in-transaction? world) nil))))
      (when (refusal? response)
        (setf (world-store world) store
              (world-idempotency world) idempotency))
      response)))

(defmacro with-transaction ((world) &body body)
  `(call-in-transaction ,world (lambda () ,@body)))

;;; What the application supplies: stages A, B, authentication, 3.

(defstruct (app (:constructor %make-app))
  (in-flight nil :read-only t)        ; (request) -> NIL or a response
  (framing nil :read-only t)          ; (operation request) -> NIL or a response
  (authenticate nil :read-only t)     ; (request) -> principal or NIL
  (rate-limit nil :read-only t))      ; (principal) -> NIL or a response

;;; What a service supplies for all its operations.

(defstruct (service (:constructor %make-service))
  (fence-entry nil :read-only t)      ; (principal) -> NIL or a response; NIL slot: no fence
  (idempotency-gate nil :read-only t)) ; (principal key fingerprint) -> :first or a response

;;; What a service declares for one operation.

(defstruct (operation (:constructor make-operation
                          (name handler
                           &key (authenticated? t) permission principal-kind
                                body-rule authorize
                                (body-limit 1000) (media-type "text/members") (body? t)
                                validator-required? validate keyed?)))
  "HANDLER is the service operation: (context) -> response. It owns its
transactions and keeps stages 7 to 10.
AUTHENTICATED? NIL: no stages 1 to 3 (sign-in, setup-token redemption).
PERMISSION, PRINCIPAL-KIND: what stage 1 requires of the principal.
BODY-RULE: (principal) -> true when a rule about members of the body can
refuse this principal; stage 1 then reads the body. AUTHORIZE: (principal
request members) -> NIL or a response; MEMBERS is NIL unless BODY-RULE held.
VALIDATOR-REQUIRED?: stage 4. VALIDATE: (members request) -> NIL or a
response, stage 5. KEYED?: stage 6."
  (name nil :read-only t)
  (handler nil :read-only t)
  (authenticated? t :read-only t)
  (permission nil :read-only t)
  (principal-kind nil :read-only t)
  (body-rule nil :read-only t)
  (authorize nil :read-only t)
  (body-limit 1000 :read-only t)
  (media-type nil :read-only t)
  (body? t :read-only t)
  (validator-required? nil :read-only t)
  (validate nil :read-only t)
  (keyed? nil :read-only t))

(defstruct (context (:constructor make-context (&key principal request members validator key
                                                     fingerprint)))
  "What the stage function hands to the operation."
  (principal nil :read-only t)
  (request nil :read-only t)
  (members nil :read-only t)
  (validator nil :read-only t)
  (key nil :read-only t)
  (fingerprint nil :read-only t))

;;; The one function. Stages A to 6 in ADR 0018's order, then the operation.

(defun run-request (world app service operation request)
  "Run REQUEST through stages A to 6 and call the operation. Returns a
response. WORLD is passed only so the function can record what it ran and
count body reads; it opens no transaction."
  (let ((members :unread))
    (flet ((read-body! ()
             ;; The body is read at most once. Signals MALFORMED-BODY.
             (when (eq members :unread)
               (incf (world-body-reads world))
               (when (> (length (or (request-body request) "")) (operation-body-limit operation))
                 (return-from run-request (make-response 413 :payload-too-large)))
               (setf members (parse-body (request-body request))))
             members))
      (macrolet ((stage (name form)
                   `(progn (note! world ,name)
                           (let ((refusal ,form))
                             (when refusal (return-from run-request refusal))))))
        ;; A: in-flight limit.
        (stage :a (funcall (app-in-flight app) request))
        ;; B: framing, from the headers only.
        (stage :b (funcall (app-framing app) operation request))
        (let ((principal nil))
          (when (operation-authenticated? operation)
            ;; 1: authentication, then request-only authorization.
            (stage :1
                   (progn
                     (setf principal (funcall (app-authenticate app) request))
                     (cond ((null principal) (make-response 401 :authentication-failed))
                           ((and (operation-principal-kind operation)
                                 (not (eq (principal-kind principal)
                                          (operation-principal-kind operation))))
                            (make-response 403 :forbidden))
                           ((and (operation-permission operation)
                                 (not (member (operation-permission operation)
                                              (principal-permissions principal))))
                            (make-response 403 :forbidden))
                           ((operation-authorize operation)
                            (let ((named (and (operation-body-rule operation)
                                              (funcall (operation-body-rule operation) principal)
                                              (handler-case (read-body!)
                                                (malformed-body ()
                                                  (return-from run-request
                                                    (make-response 400 :malformed-request)))))))
                              (funcall (operation-authorize operation) principal request named))))))
            ;; 2: deletion fence, entry check.
            (when (service-fence-entry service)
              (stage :2 (funcall (service-fence-entry service) principal)))
            ;; 3: rate limit.
            (stage :3 (funcall (app-rate-limit app) principal)))
          ;; 4: required validator present.
          (when (operation-validator-required? operation)
            (stage :4 (unless (header request "if-match")
                        (make-response 428 :precondition-required))))
          ;; 5: body parse and request validation.
          (when (operation-body? operation)
            (stage :5 (handler-case
                          (let ((parsed (read-body!)))
                            (and (operation-validate operation)
                                 (funcall (operation-validate operation) parsed request)))
                        (malformed-body () (make-response 400 :malformed-request)))))
          (let* ((parsed (if (eq members :unread) nil members))
                 (key (header request "idempotency-key"))
                 (fingerprint (list (operation-name operation) (request-body request))))
            ;; 6: idempotency gate.
            (when (and (operation-keyed? operation) key)
              (stage :6 (let ((answer (funcall (service-idempotency-gate service)
                                               principal key fingerprint)))
                          (if (eq answer :first) nil answer))))
            (note! world :operation)
            (funcall (operation-handler operation)
                     (make-context :principal principal :request request :members parsed
                                   :validator (header request "if-match")
                                   :key (and (operation-keyed? operation) key)
                                   :fingerprint fingerprint))))))))

;;; The application and the service of the fake world.

(defun make-fake-app (world)
  (%make-app
   :in-flight (lambda (request)
                (declare (ignore request))
                (when (world-in-flight-full? world)
                  (make-response 503 :service-unavailable)))
   :framing (lambda (operation request)
              (cond ((not (operation-body? operation)) nil)
                    ((and (declared-length request)
                          (> (declared-length request) (operation-body-limit operation)))
                     (make-response 413 :payload-too-large))
                    ((not (equal (header request "content-type") (operation-media-type operation)))
                     (make-response 415 :unsupported-media-type))))
   :authenticate (lambda (request)
                   (cdr (assoc (request-credential request) (world-principals world)
                               :test #'equal)))
   :rate-limit (lambda (principal)
                 (let* ((subject (principal-subject principal))
                        (cell (assoc subject (world-limiter-counts world) :test #'string=)))
                   (if cell
                       (incf (cdr cell))
                       (push (cons subject 1) (world-limiter-counts world)))
                   (when (member subject (world-limited world) :test #'string=)
                     (make-response 429 :rate-limited))))))

(defun fenced? (world subject)
  (and (member subject (world-receipts world) :test #'string=) t))

(defun idempotency-lookup (world principal key fingerprint)
  "The lookup of konbini.lib.idempotency: :FIRST, the stored response, or
the idempotency-key-reused refusal."
  (let ((record (cdr (assoc (list (principal-subject principal) key) (world-idempotency world)
                            :test #'equal))))
    (cond ((null record) :first)
          ((equal (car record) fingerprint) (cdr record))
          (t (make-response 409 :idempotency-key-reused)))))

(defun make-fake-service (world &key (fence? t))
  (%make-service
   :fence-entry (and fence?
                     (lambda (principal)
                       (when (fenced? world (principal-subject principal))
                         (make-response 401 :subject-deleted))))
   :idempotency-gate (lambda (principal key fingerprint)
                       (idempotency-lookup world principal key fingerprint))))

;;; What an operation calls inside its own transaction (stages 7 to 10).
;;; Each notes its stage, so an example can see the order that was kept.

(defun fence-check (world principal)
  "Stage 7: NIL, or the subject-deleted refusal."
  (note! world :7)
  (when (fenced? world (principal-subject principal))
    (make-response 401 :subject-deleted)))

(defun lookup (world id)
  "Stage 8: (values revision value), or NIL when there is no such resource."
  (note! world :8)
  (let ((entry (cdr (assoc id (world-store world) :test #'equal))))
    (and entry (values (car entry) (cdr entry)))))

(defun revision-check (world validator revision)
  "Stage 9, second half: NIL, or revision-precondition-failed."
  (note! world :9)
  (unless (equal validator (format nil "~D" revision))
    (make-response 412 :revision-precondition-failed)))

(defun idempotency-recheck (world context)
  "Stage 10, first half: NIL for a first use, else the response to return."
  (note! world :10)
  (when (context-key context)
    (let ((answer (idempotency-lookup world (context-principal context) (context-key context)
                                      (context-fingerprint context))))
      (if (eq answer :first) nil answer))))

(defun idempotency-store! (world context response)
  "Store RESPONSE under the context's key, if it has one. Returns RESPONSE."
  (when (context-key context)
    (push (cons (list (principal-subject (context-principal context)) (context-key context))
                (cons (context-fingerprint context) response))
          (world-idempotency world)))
  response)

(defun store-put! (world id value)
  "Write VALUE under ID with the next revision. Returns the new revision."
  (let* ((entry (assoc id (world-store world) :test #'equal))
         (revision (if entry (1+ (cadr entry)) 1)))
    (setf (world-store world)
          (acons id (cons revision value)
                 (remove entry (world-store world))))
    revision))

;;; Examples.

(defvar *examples* '()
  "Entries (file pair title function), newest first.")

(defmacro define-example (file pair title &body body)
  "Define a check, listed under FILE. PAIR names the two stages whose order
the example tells apart, such as \"1 < 2\", or the rule it shows. It passes
when BODY returns without an error. Use EXPECT."
  `(push (list ,file ,pair ,title (lambda () ,@body t)) *examples*))

(defmacro expect (form)
  `(unless ,form (error 'expectation-failed :what ',form)))

(defun answers? (response status code)
  (and (eql (response-status response) status) (eq (response-code response) code)))
