(in-package #:konbini.lib.idempotency.conformance)

;;;; What a service supplies to run IDEMPOTENCY-GATE (ADR 0018, "Adapter
;;;; contracts", "Idempotency").

(define-symbol-macro +request-kinds+ '(:first :second :no-op :refused))

;;; An answer, in the form the adapter's :SEND gives it

(defun %header-list? (value)
  "True when VALUE is a proper property list of keywords and strings. A response has a
handful of headers, so plain recursion does."
  (or (null value)
      (and (consp value) (consp (rest value))
           (keywordp (first value)) (stringp (second value))
           (%header-list? (cddr value)))))

(defun %answer? (value)
  "True when VALUE is (:ANSWERED STATUS HEADERS BODY) or (:REFUSED CODE), as
MAKE-IDEMPOTENCY-ADAPTER describes them."
  (and (consp value)
       (listp (rest value))
       (case (first value)
         (:refused (and (eql 2 (list-length value)) (stringp (second value))))
         (:answered (and (eql 4 (list-length value))
                         (typep (second value) '(integer 200 299))
                         (%header-list? (third value))
                         (typep (fourth value) '(or null (vector (unsigned-byte 8))))))
         (t nil))))

(deftype statement ()
  "What an adapter states of an answer: :FIRST-ANSWER, an answer, or a function."
  '(or (eql :first-answer) function (satisfies %answer?)))

;;; A keyed operation

(defstruct (keyed-operation (:copier nil) (:predicate nil)
                            (:constructor %make-keyed-operation
                                (%id %replay %concurrent %outcome %without))
                            (:conc-name keyed-operation-))
  "What a service states of one operation that takes an idempotency key. Immutable."
  (%id "" :type string :read-only t)
  (%replay :first-answer :type statement :read-only t)
  (%concurrent :first-answer :type statement :read-only t)
  ;; the :CONCURRENT that was given, when it is an answer of its own, else NIL
  (%outcome nil :type (or null statement) :read-only t)
  (%without '() :type list :read-only t))

(defmethod print-object ((operation keyed-operation) stream)
  (print-unreadable-object (operation stream)
    (format stream "KEYED-OPERATION ~A" (keyed-operation-%id operation))))

(defun %waivable? (without)
  "True when WITHOUT is a list of :NO-OP and :SECOND, neither of them twice."
  (and (listp without) (list-length without)
       (null (set-difference without '(:no-op :second)))
       (= (length without) (length (remove-duplicates without)))))

(deftype waived ()
  "The kinds of request that an adapter may state an operation has none of."
  '(satisfies %waivable?))

(defun make-keyed-operation (id &key (replay nil replay?) (concurrent replay concurrent?)
                                  without)
  "What the service states of the operation ID, the :OPERATION-ID of its manifest,
which takes an idempotency key.

  REPLAY      what a retry of a request that succeeded gets. It is required, since
              not every operation answers what it answered first: :FIRST-ANSWER, the
              first answer again; an answer in the form that the adapter's :SEND
              gives, such as (:REFUSED \"credential_secret_not_replayable\"); or a
              function (SERVICE FIRST-ANSWER) that answers one, for an answer made
              of what is stored at the time of the retry.
  CONCURRENT  what the loser of two first uses at once gets, in the same three
              forms: REPLAY when it is not given, or the already-active outcome
              that the state model gives the operation. An outcome that is given
              and is not :FIRST-ANSWER is also allowed to a loser whose request
              was another than the winner's.
  WITHOUT     the kinds of request that the operation has none of: a list of :NO-OP,
              when it cannot succeed without changing anything, and :SECOND, when
              two valid requests on one path cannot differ. The suite takes :SECOND
              only for an operation whose manifest declares no body, no validator
              and no query name, which are what a record tells requests apart by.
              It believes :NO-OP. IDEMPOTENCY-WAIVERS lists both. :REFUSED cannot
              be left out.

Signals a TYPE-ERROR for an argument that is missing or is not as described."
  (check-type id string)
  (unless replay?
    (error 'type-error :datum nil :expected-type 'statement))
  (check-type replay statement)
  (check-type concurrent statement)
  (check-type without waived)
  (%make-keyed-operation (copy-seq id) replay concurrent
                         (and concurrent? (not (eq :first-answer concurrent)) concurrent)
                         ;; in one order, since a caller compares the list
                         (remove-if-not (lambda (kind) (member kind without :test #'eq))
                                        '(:no-op :second))))

;;; The adapter

(defstruct (idempotency-adapter (:copier nil) (:predicate idempotency-adapter?)
                                (:constructor %make-idempotency-adapter
                                    (%manifests %registry %operations %call-with-service
                                     %subjects %build-request %send %cleanup))
                                (:conc-name adapter-))
  "What a service supplies to run IDEMPOTENCY-GATE. Immutable."
  (%manifests '() :read-only t)
  (%registry nil :read-only t)
  (%operations '() :read-only t)
  (%call-with-service nil :read-only t)
  (%subjects nil :read-only t)
  (%build-request nil :read-only t)
  (%send nil :read-only t)
  (%cleanup nil :read-only t))

(defmethod print-object ((adapter idempotency-adapter) stream)
  (print-unreadable-object (adapter stream)
    (write-string "IDEMPOTENCY-ADAPTER" stream)))

(defun %list-of? (value type)
  "True when VALUE is a proper list of objects of TYPE."
  (and (listp value) (list-length value)
       (every (lambda (element) (typep element type)) value)))

(defun make-idempotency-adapter (&key manifests registry operations call-with-service
                                   subjects build-request send cleanup)
  "The adapter of a service for IDEMPOTENCY-GATE. Every argument is required.

  MANIFESTS          a list of the service's route manifests, each the plain list
                     (:OPERATIONS (...)) that its own manifest function answers. The
                     suite takes from them which operations declare
                     :IDEMPOTENCY-KEY :ACCEPTED.
  REGISTRY           the service's migration registry. The suite judges it against
                     the fragment of the library, and makes with it a new database
                     for each case of each operation.
  OPERATIONS         a list of KEYED-OPERATIONs, one for each operation that
                     declares a key.
  CALL-WITH-SERVICE  a function (PATH CLOCK FUNCTION) that starts the service on the
                     migrated database at PATH, calls FUNCTION with one value that
                     stands for the service in every function below, and stops it,
                     also when FUNCTION is left by a non-local exit. CLOCK, a
                     function of no argument, answers Unix milliseconds; the service
                     must read every time from it.
  SUBJECTS           a function (SERVICE) answering a list of two different
                     subjects, each the identifier its records hold. It may make
                     them.
  BUILD-REQUEST      a function (SERVICE OPERATION-ID SUBJECT KIND) answering a
                     request of SUBJECT, any value but the key; only SEND looks
                     into it, and it can be sent more than once. It may write to
                     the database what the request needs. KIND is one of
                     +REQUEST-KINDS+: :FIRST and :SECOND are valid, are for one
                     path, differ, change something, and succeed in either order,
                     also for two subjects; :NO-OP succeeds and changes nothing;
                     :REFUSED passes the gate, and the operation itself refuses it.
                     An operation stated to be without :SECOND is asked for none:
                     its :FIRST must succeed again with another key, and with the
                     same key after 24 hours, and also when built for the other
                     subject.
  SEND               a function (SERVICE OPERATION-ID SUBJECT KEY REQUEST WRAP) by
                     which the service takes the request, with the idempotency key
                     KEY, to its operation as the application does, through its own
                     stages, but for the gate: in its place stands what WRAP, a
                     function of the gate, answers for it. A gate is a function of
                     any arguments whose first value is :PASS, :REPLAY or :REFUSE.
                     It answers (:ANSWERED STATUS HEADERS BODY), STATUS 200 to 299,
                     HEADERS the property list and BODY the octets, or NIL, of a
                     success or a replay as a client would get them; or (:REFUSED
                     CODE), the problem code. It handles no condition: the suite
                     must see one.
  CLEANUP            a function (SERVICE) that runs the service's named cleanup
                     transition at the time of the clock until nothing is left for
                     it. For a service that removes expired records in its keyed
                     requests it sends one.

Signals a TYPE-ERROR for an argument that is missing or of the wrong type. The report
of a TYPE-ERROR prints the argument."
  (unless (%list-of? manifests 'list)
    (error 'type-error :datum manifests :expected-type 'list))
  (check-type registry registry)
  (unless (%list-of? operations 'keyed-operation)
    (error 'type-error :datum operations :expected-type 'list))
  (check-type call-with-service function)
  (check-type subjects function)
  (check-type build-request function)
  (check-type send function)
  (check-type cleanup function)
  (%make-idempotency-adapter (copy-list manifests) registry (copy-list operations)
                             call-with-service subjects build-request send cleanup))
