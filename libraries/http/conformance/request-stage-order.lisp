(in-package #:konbini.lib.http.conformance)

;;;; The group REQUEST-STAGE-ORDER (ADR 0018, "Request stages"; the Groups
;;;; table). For each mutating operation of a service's route manifest, and
;;;; for each pair of adjacent stages that the operation has, it sends a
;;;; request that both stages would refuse and asserts that the earlier
;;;; stage's refusal comes back.
;;;;
;;;; The suite does not call RUN-REQUEST-STAGES itself. It calls the
;;;; adapter's :RUN, by which the service takes a request to its operation:
;;;; the suite tests that the service follows the rule, not that the library
;;;; has one. It replaces the application's four stage functions with its
;;;; own, which it can make refuse.

(define-symbol-macro +request-defects+
    '(:no-validator :invalid-body :missing-target :stale-validator :handler-refuses
      :refused-by-rule :unparsable-body :budget-spent :unkeyed-body
      :key-reused :repeated :unknown-query))

(defconstant +max-body-bytes+ 65536
  "The body limit the suite gives every request.")

;;; The adapter

(defstruct (request-stage-adapter (:constructor %make-request-stage-adapter
                                      (%manifest %run %build-request %defects %make-context
                                       %result-code %make-token-context %budget-units
                                       %run-with-gate %replay-code %overtaken-code
                                       %record-count))
                                  (:copier nil)
                                  (:predicate request-stage-adapter?))
  "What a service supplies to run REQUEST-STAGE-ORDER. Immutable."
  (%manifest nil :read-only t)
  (%run nil :read-only t)
  (%build-request nil :read-only t)
  (%defects nil :read-only t)
  (%make-context nil :read-only t)
  (%result-code nil :read-only t)
  (%make-token-context nil :read-only t)
  (%budget-units nil :read-only t)
  (%run-with-gate nil :read-only t)
  (%replay-code nil :read-only t)
  (%overtaken-code nil :read-only t)
  (%record-count nil :read-only t))

(defmethod print-object ((adapter request-stage-adapter) stream)
  (print-unreadable-object (adapter stream)
    (write-string "REQUEST-STAGE-ADAPTER" stream)))

(defun make-request-stage-adapter (&key manifest run build-request defects make-context
                                     result-code make-token-context budget-units
                                     run-with-gate replay-code overtaken-code record-count)
  "The adapter of a service for REQUEST-STAGE-ORDER. The first six arguments are
required. MAKE-TOKEN-CONTEXT is needed for an operation with rules for a token,
BUDGET-UNITS for one with a budget, and RUN-WITH-GATE, REPLAY-CODE and RECORD-COUNT for
one that takes an idempotency key: the builders case reports one that is missing.

  MANIFEST       the service's ROUTE-MANIFEST (as READ-ROUTE-MANIFEST
                 answers).
  RUN            a function (OPERATION-ID APPLICATION-STAGES HEAD REQUEST
                 READ-CHUNK MAX-BODY-BYTES) by which the service takes one
                 request to its operation through RUN-REQUEST-STAGES, with
                 its own operation stages, and answers that function's two
                 values. A conforming service calls RUN-REQUEST-STAGES: the
                 suite calls this function, not the library's, because it
                 tests that the service follows the rule.
  BUILD-REQUEST  a function (OPERATION-ID DEFECTS) answering (values REQUEST
                 HEAD READ-CHUNK) for a request to that operation that is
                 valid except for DEFECTS, a list, possibly empty, of
                 members of +REQUEST-DEFECTS+. READ-CHUNK is NIL for an
                 operation with no body. The body of :INVALID-BODY is
                 well formed and breaks the operation's rules. For an
                 operation that declares :TOKEN-REFUSED-WHEN,
                 :REFUSED-BY-RULE is a request that a rule refuses to the
                 subject of MAKE-TOKEN-CONTEXT and that a session may make;
                 without it no rule refuses that subject. For one that
                 declares a :BUDGET, :BUDGET-SPENT is a request whose key has
                 no unit left, and the body of :UNKEYED-BODY is an object
                 without the member the budget is keyed by. The body of
                 :UNPARSABLE-BODY is not JSON. For an operation that takes an
                 idempotency key every request carries one, which no other request
                 has. With :KEY-REUSED its key was used, inside the window, for
                 another request of the subject that succeeded. With :REPEATED the
                 request itself succeeded before, so its response is stored; with
                 :MISSING-TARGET besides, its target has gone since. An
                 operation with no body, no validator and no query name needs no
                 :KEY-REUSED, since two valid requests on one path cannot differ.
                 For one with no body, :UNKNOWN-QUERY is a query name that it does
                 not declare, which stage 5 refuses; without it nothing tries stage
                 5 before the gate. REQUEST-STAGE-ORDER-WAIVERS lists what is left
                 out.
  DEFECTS        a function (OPERATION-ID) answering the defects its
                 builder can make for that operation.
  MAKE-CONTEXT   a function of no argument answering a request context for
                 the subject the requests are built for, whose principal is
                 a session. The suite cannot make one: it may not use the
                 identity library.
  RESULT-CODE    a function (RESULT) answering the problem code, a string,
                 that the service's HTTP facet gives for RESULT, the
                 handler's result, or NIL for a success.
  MAKE-TOKEN-CONTEXT  as MAKE-CONTEXT, and the principal is an API token.
  BUDGET-UNITS   a function (OPERATION-ID) answering the units that the
                 operation's budget now holds reserved, over all keys, an
                 integer.
  RUN-WITH-GATE  a function (WRAP OPERATION-ID APPLICATION-STAGES HEAD REQUEST
                 READ-CHUNK MAX-BODY-BYTES): as RUN, but in the place of the
                 operation's idempotency gate stands what WRAP, a function of the
                 gate, answers for it. It is called twice with one REQUEST.
  REPLAY-CODE    a function (OPERATION-ID) answering what a retry of a request
                 that succeeded gets: NIL when the gate replays a response, or the
                 problem code when it refuses, as for an operation whose answer held
                 a secret.
  OVERTAKEN-CODE  a function (OPERATION-ID) answering the problem code, or NIL for a
                 success, that a first use gets when another with its key ran to its
                 end after it had passed the gate. Without it, REPLAY-CODE's.
  RECORD-COUNT   a function of no argument answering the number of idempotency
                 records the service holds.

Signals a TYPE-ERROR for an argument that is missing or of the wrong type."
  (check-type manifest route-manifest)
  (check-type run function)
  (check-type build-request function)
  (check-type defects function)
  (check-type make-context function)
  (check-type result-code function)
  (check-type make-token-context (or null function))
  (check-type budget-units (or null function))
  (check-type run-with-gate (or null function))
  (check-type replay-code (or null function))
  (check-type overtaken-code (or null function))
  (check-type record-count (or null function))
  (%make-request-stage-adapter manifest run build-request defects make-context result-code
                               make-token-context budget-units run-with-gate replay-code
                               (or overtaken-code replay-code) record-count))

;;; The stages and what a request needs to reach them

(defun %stage-order ()
  "The stages of the group, in the order a request meets them. Admission,
transport and framing are stages A and B; the others are stages 1 and 3 to
5, and the checks inside the service's operation."
  '(:admission :transport :framing :authentication :rate-limit :validator :body :lookup
    :revision :handler))

(defun %always-present? (stage)
  (member stage '(:admission :transport :framing) :test #'eq))

(defun %application-stage? (stage)
  "True for a stage whose function the suite supplies and can make refuse."
  (member stage '(:admission :transport :authentication :rate-limit) :test #'eq))

(defun %stage-defect (stage)
  "The defect that makes STAGE refuse, or NIL for a stage the suite makes
refuse some other way."
  (ecase stage
    ((:admission :transport :framing :authentication :rate-limit) nil)
    (:validator :no-validator)
    (:body :invalid-body)
    (:lookup :missing-target)
    (:revision :stale-validator)
    (:handler :handler-refuses)))

(defun %stage-present? (stage operation defects)
  "True when OPERATION has STAGE: it declares what the stage needs and, for a
stage made by a defect, its builder has the defect (DEFECTS)."
  (flet ((defect? () (member (%stage-defect stage) defects :test #'eq)))
    (ecase stage
      ((:admission :transport :framing) t)
      ((:authentication :rate-limit) (eq :required (operation-authentication operation)))
      (:validator (and (eq :required (operation-validator operation)) (defect?)))
      (:body (and (not (eq :none (operation-body operation))) (defect?)))
      (:lookup (defect?))
      (:revision (and (eq :required (operation-validator operation)) (defect?)))
      (:handler (defect?)))))

(defun %operation-stages (operation defects)
  "The stages OPERATION has, in order, for a builder that makes DEFECTS."
  (remove-if-not (lambda (stage) (%stage-present? stage operation defects))
                 (%stage-order)))

(defun %refusal-code (stage)
  "The code the suite's function of the application stage STAGE refuses with,
and the code the library gives for the stage it runs itself."
  (ecase stage
    (:admission "service_unavailable")
    (:transport "malformed_request")
    (:framing "payload_too_large")
    (:authentication "unauthorized")
    (:rate-limit "rate_limited")
    (:validator "precondition_required")
    (:body (outcome-problem-code :validation-failed))))

(defun %handled-code (stage)
  "The problem code the handler's result has when STAGE, a check of the
service's operation, refuses."
  (ecase stage
    (:lookup (route-answer-problem-code :not-found))
    (:revision (outcome-problem-code :revision-precondition-failed))))

(defun %expected (stage)
  "What comes back when STAGE, the earlier of two, refuses alone: three values,
the kind, the stage and the code. For the lookup and the revision it is the
handler's result. The handler's own refusal is never the earlier of two."
  (ecase stage
    ((:admission :transport :framing :authentication :rate-limit :validator :body)
     (values :refused stage (%refusal-code stage)))
    ((:lookup :revision) (values :handled nil (%handled-code stage)))))

(defun %precedes? (stage other)
  (< (position stage (%stage-order)) (position other (%stage-order))))

(defun %possible-pair? (earlier later)
  "True when EARLIER and LATER can be adjacent stages of some operation whose
builder has every defect its declaration calls for. No stage that every
operation has lies between them. The authentication and the rate limit, which
an authenticated operation has together, are not separated. The revision
comparison needs the validator stage before it, and the validator stage needs
the revision after it, so no pair has one of them between its stages."
  (let* ((order (%stage-order))
         (between (subseq order (1+ (position earlier order)) (position later order))))
    (and (notany #'%always-present? between)
         (eq (eq earlier :authentication) (eq later :rate-limit))
         (not (and (eq later :revision) (%precedes? earlier :validator)))
         (not (and (eq earlier :validator) (eq later :handler))))))

(defun %all-pairs ()
  "Every pair (EARLIER . LATER) of stages that some operation can have
adjacent, in order of EARLIER and then LATER. The handler is never the earlier
one."
  (labels ((from (stages pairs)
             (if (endp stages)
                 (nreverse pairs)
                 (from (rest stages)
                       (reduce (lambda (pairs later)
                                 (if (and (not (eq (first stages) :handler))
                                          (%possible-pair? (first stages) later))
                                     (cons (cons (first stages) later) pairs)
                                     pairs))
                               (rest stages)
                               :initial-value pairs)))))
    (from (%stage-order) '())))

(defun %adjacent? (stages earlier later)
  "True when LATER follows EARLIER directly in STAGES."
  (let ((tail (member earlier stages :test #'eq)))
    (and tail (eq later (second tail)))))

;;; Running one request

(defstruct (observation (:constructor %make-observation (kind stage code reads note))
                        (:copier nil))
  "What came back for one request: the kind (:HANDLED, :REFUSED, :REPLAYED, or
:UNRECOGNISED for an answer outside the protocol), the stage and the problem
code, how often the body was read, and, for an unrecognised answer, a NOTE
that names the type of what came back and never the value."
  (kind nil :read-only t)
  (stage nil :read-only t)
  (code nil :read-only t)
  (reads 0 :read-only t)
  (note nil :read-only t))

(defun %type-name (value)
  "The name of the class of VALUE: all a finding says of a value."
  (class-name (class-of value)))

(defun %application-stages (refusing make-context)
  "The APPLICATION-STAGES of the suite: each function passes unless its stage
is in REFUSING. The authentication passes the context MAKE-CONTEXT makes."
  (flet ((answer (stage)
           (if (member stage refusing :test #'eq)
               (values :refuse (make-refusal (%refusal-code stage)))
               (values :pass nil))))
    (make-application-stages
     :admit (lambda () (answer :admission))
     :transport (lambda () (answer :transport))
     :authenticate (lambda (route head connection)
                     (declare (ignore route head connection))
                     (if (member :authentication refusing :test #'eq)
                         (answer :authentication)
                         (values :pass (funcall make-context))))
     :rate-limit (lambda (context)
                   (declare (ignore context))
                   (answer :rate-limit)))))

(defun %oversize-head (head)
  "A head like HEAD with a declared length one over the limit."
  (make-request-head :content-length (1+ +max-body-bytes+)
                     :content-type (head-content-type head)
                     :accept (head-accept head)
                     :if-match (head-if-match head)
                     :idempotency-key (head-idempotency-key head)))

(defun %observe (adapter kind value reads)
  "The OBSERVATION of an answer of the adapter's :RUN: KIND and VALUE are its
two values."
  (case kind
    (:handled (let ((code (funcall (request-stage-adapter-%result-code adapter) value)))
                (if (or (null code) (stringp code))
                    (%make-observation kind nil code reads nil)
                    (%make-observation :unrecognised nil nil reads
                                       (format nil "a result code of type ~A"
                                               (%type-name code))))))
    (:refused (if (refusal? value)
                  (%make-observation kind (refusal-stage value) (refusal-code value) reads nil)
                  (%make-observation :unrecognised nil nil reads
                                     (format nil "a refusal of type ~A" (%type-name value)))))
    (:replayed (%make-observation kind nil nil reads nil))
    (t (%make-observation :unrecognised nil nil reads
                          (format nil "an answer of type ~A" (%type-name kind))))))

(defun %execute (adapter operation-id stages
                 &key defects (make-context (request-stage-adapter-%make-context adapter)))
  "Send one request to OPERATION-ID through the adapter's :RUN that only the
refusals of STAGES, a list of stages, would refuse: the defect of each stage
that has one, the suite's own function refusing for each application stage, and
a declared length over the limit for framing. No stage is the valid request.
DEFECTS are defects of the request besides, and MAKE-CONTEXT makes the context
that the authentication passes. Answers an OBSERVATION."
  (multiple-value-bind (request head read-chunk)
      (funcall (request-stage-adapter-%build-request adapter) operation-id
               (append defects (remove nil (mapcar #'%stage-defect stages))))
    (let* ((reads (list 0))
           (counting (and read-chunk
                          (lambda ()
                            (incf (car reads))
                            (funcall read-chunk)))))
      (multiple-value-bind (kind value)
          (funcall (request-stage-adapter-%run adapter) operation-id
                   (%application-stages (remove-if-not #'%application-stage? stages) make-context)
                   (if (member :framing stages :test #'eq) (%oversize-head head) head)
                   request counting +max-body-bytes+)
        (%observe adapter kind value (car reads))))))

(defun %describe (kind stage code)
  "KIND, STAGE and CODE in words, for a finding."
  (cond ((and (eq kind :handled) (null code)) "handled with no problem code")
        (t (format nil "~(~A~)~@[ at ~(~A~)~]~@[ with ~A~]" kind stage code))))

(defun %describe-observation (observation)
  (or (observation-note observation)
      (%describe (observation-kind observation) (observation-stage observation)
                 (observation-code observation))))

(defun %matches? (observation kind stage code)
  (and (eq kind (observation-kind observation))
       (eq stage (observation-stage observation))
       (equal code (observation-code observation))))

(defun %refused-before-body? (observation)
  "True when OBSERVATION is a refusal by a stage that the library runs before it
reads the body."
  (and (eq :refused (observation-kind observation))
       (let ((place (position (observation-stage observation) +request-stages+ :test #'eq)))
         (and place (< place (position :body +request-stages+ :test #'eq))))))

;;; The operations

(defun %mutating-operations (adapter)
  "The operations of the adapter's manifest whose method is not :GET or :HEAD."
  (remove-if (lambda (operation) (member (operation-method operation) '(:get :head) :test #'eq))
             (manifest-operations (request-stage-adapter-%manifest adapter))))

(defun %operation-defects (adapter operation)
  (funcall (request-stage-adapter-%defects adapter) (operation-id operation)))

;;; The probes: every request that the cases send

(defun %pair-probes (adapter earlier later)
  "For each mutating operation that has EARLIER and LATER as adjacent stages,
the request that both would refuse sent to it: a list of (LABEL . OBSERVATION)
for a LABEL that names the operation and the pair."
  (mapcan (lambda (operation)
            (when (%adjacent? (%operation-stages operation (%operation-defects adapter operation))
                              earlier later)
              (list (cons (format nil "~A: ~(~A~) before ~(~A~)" (operation-id operation)
                                  earlier later)
                          (%execute adapter (operation-id operation) (list earlier later))))))
          (%mutating-operations adapter)))

(defun %alone-probes (adapter stage)
  "For each mutating operation that has STAGE, the request that only STAGE would
refuse sent to it: a list of (LABEL . OBSERVATION)."
  (mapcan (lambda (operation)
            (when (member stage (%operation-stages operation (%operation-defects adapter operation))
                          :test #'eq)
              (list (cons (format nil "~A: ~(~A~) alone" (operation-id operation) stage)
                          (%execute adapter (operation-id operation) (list stage))))))
          (%mutating-operations adapter)))

;;; The cases

(defun %operations-case (adapter)
  "A finding when the manifest has no mutating operation: a run that checks
nothing is a failure."
  (check-type adapter request-stage-adapter)
  (unless (%mutating-operations adapter)
    (list "the manifest has no mutating operation, so the run checks nothing")))

(defun %budgeted? (operation)
  (not (eq :none (operation-budget operation))))

(defun %keyed? (operation)
  "True when OPERATION takes an idempotency key."
  (eq :accepted (operation-idempotency-key operation)))

(defun %one-request? (operation)
  "True when OPERATION declares nothing that two valid requests on one path can differ in, of
what the digest of an idempotency record holds: the body, the validator and the query."
  (and (eq :none (operation-body operation))
       (eq :none (operation-validator operation))
       (null (operation-query operation))))

(defun %keyed-by-body? (operation)
  "True when the budget of OPERATION can be keyed by the body alone: it has no
subject to be keyed by, and its budget comes right after the parse."
  (and (%budgeted? operation) (eq :none (operation-authentication operation))))

(defun %reads-for-token? (operation)
  "True when a rule of OPERATION for a token looks at the body whatever the path
names."
  (some (lambda (rule) (notany (lambda (clause) (eq :own-subject (first clause))) rule))
        (operation-token-rules operation)))

(defun %builder-needs (operation)
  "The defects an operation's declaration calls for from its builder."
  (append (when (eq :required (operation-validator operation))
            '(:no-validator :stale-validator))
          (unless (eq :none (operation-body operation))
            '(:invalid-body))
          (when (template-parameter-names (operation-template operation))
            '(:missing-target))
          (when (operation-token-rules operation)
            '(:refused-by-rule))
          (when (or (%reads-for-token? operation) (%budgeted? operation))
            '(:unparsable-body))
          (when (%budgeted? operation)
            '(:budget-spent))
          (when (%keyed-by-body? operation)
            '(:unkeyed-body))
          (when (and (%keyed? operation) (not (%one-request? operation)))
            '(:key-reused))
          (when (%keyed? operation)
            '(:repeated))))

(defun %adapter-needs (adapter operation)
  "The names of the optional functions of ADAPTER that OPERATION's declaration
calls for and that it lacks."
  (append (when (and (operation-token-rules operation)
                     (null (request-stage-adapter-%make-token-context adapter)))
            '(:make-token-context))
          (when (and (%budgeted? operation)
                     (null (request-stage-adapter-%budget-units adapter)))
            '(:budget-units))
          (when (%keyed? operation)
            (append (unless (request-stage-adapter-%run-with-gate adapter) '(:run-with-gate))
                    (unless (request-stage-adapter-%replay-code adapter) '(:replay-code))
                    (unless (request-stage-adapter-%record-count adapter) '(:record-count))))))

(defun %builders-case (adapter)
  "A finding for each defect that an operation's declaration calls for and its
builder lacks, and for each function that it calls for and the adapter lacks."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (operation)
            (let ((have (%operation-defects adapter operation)))
              (nconc
               (mapcar (lambda (defect)
                         (format nil "~A: its builder cannot make the defect ~(~S~) that its ~
                                      declaration calls for"
                                 (operation-id operation) defect))
                       (remove-if (lambda (defect) (member defect have :test #'eq))
                                  (%builder-needs operation)))
               (mapcar (lambda (name)
                         (format nil "~A: the adapter has no ~(~S~), which its declaration ~
                                      calls for"
                                 (operation-id operation) name))
                       (%adapter-needs adapter operation)))))
          (%mutating-operations adapter)))

(defun %valid-case (adapter)
  "A finding for each operation whose valid request is not handled with a
success."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (operation)
            (let ((observation (%execute adapter (operation-id operation) '())))
              (unless (%matches? observation :handled nil nil)
                (list (format nil "~A: the valid request came back ~A" (operation-id operation)
                              (%describe-observation observation))))))
          (%mutating-operations adapter)))

(defun %alone-matches? (observation stage)
  "True when OBSERVATION is what the request that only STAGE refuses must get."
  (ecase stage
    ((:admission :transport :framing :authentication :rate-limit :validator :body)
     (%matches? observation :refused stage (%refusal-code stage)))
    ((:lookup :revision)
     (%matches? observation :handled nil (%handled-code stage)))
    (:handler
     (and (eq :handled (observation-kind observation))
          (stringp (observation-code observation))
          (notany (lambda (code) (string= code (observation-code observation)))
                  (list (%handled-code :lookup) (%handled-code :revision)))))))

(defun %describe-alone (stage)
  (if (eq stage :handler)
      "handled with a problem code that is neither the lookup's nor the revision's"
      (multiple-value-bind (kind at code) (%expected stage)
        (%describe kind at code))))

(defun %alone-case (adapter stage)
  "A finding for each operation that has STAGE and whose request with only
STAGE's refusal does not get it."
  (mapcan (lambda (probe)
            (unless (%alone-matches? (cdr probe) stage)
              (list (format nil "~A: expected ~A, came back ~A" (car probe)
                            (%describe-alone stage) (%describe-observation (cdr probe))))))
          (%alone-probes adapter stage)))

(defun %each-refusal-alone-case (adapter)
  "A finding for each stage of each mutating operation that its request with only
that refusal does not get: a defect that has no effect is a finding."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (stage) (%alone-case adapter stage)) (%stage-order)))

(defun %pair-case (adapter earlier later)
  "A finding for each operation where EARLIER and LATER are adjacent and the
request that both refuse does not get the refusal of EARLIER."
  (check-type adapter request-stage-adapter)
  (multiple-value-bind (kind stage code) (%expected earlier)
    (mapcan (lambda (probe)
              (unless (%matches? (cdr probe) kind stage code)
                (list (format nil "~A: expected ~A, came back ~A" (car probe)
                              (%describe kind stage code)
                              (%describe-observation (cdr probe))))))
            (%pair-probes adapter earlier later))))

(defun %no-body-read-case (adapter)
  "A finding for each request of any other case that a stage before the body
refused and that had its body read. Where the request was refused, not which
stages were meant to refuse it, decides."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (probe)
            (when (and (%refused-before-body? (cdr probe)) (plusp (observation-reads (cdr probe))))
              (list (format nil "~A: refused at ~(~A~), and the body was read ~D time~:P"
                            (car probe) (observation-stage (cdr probe))
                            (observation-reads (cdr probe))))))
          (append (mapcan (lambda (stage) (%alone-probes adapter stage)) (%stage-order))
                  (mapcan (lambda (pair) (%pair-probes adapter (car pair) (cdr pair)))
                          (%all-pairs)))))

;;; The rules for a token, and the budget
;;;
;;; Neither is a stage of its own: a rule belongs to stage 1 and a budget to stage
;;; 5. Their requests are written out here, in place of pairs.

(defun %expect (adapter operation label expected stages &rest keys)
  "A list of the finding, if there is one, of a request sent as %EXECUTE sends it
for STAGES and KEYS that must come back as EXPECTED, a list (KIND STAGE CODE), and,
when a fourth element is there, with the body read that many times."
  (destructuring-bind (kind stage code &optional reads) expected
    (let ((observation (apply #'%execute adapter (operation-id operation) stages keys)))
      (cond ((not (%matches? observation kind stage code))
             (list (format nil "~A: ~A: expected ~A, came back ~A" (operation-id operation) label
                           (%describe kind stage code) (%describe-observation observation))))
            ((and reads (/= reads (observation-reads observation)))
             (list (format nil "~A: ~A: the body was read ~D time~:P" (operation-id operation)
                           label (observation-reads observation))))
            (t '())))))

(defun %rule-findings (adapter operation)
  "The findings of the rules of OPERATION for a token."
  (let ((forbidden '(:refused :authentication "forbidden"))
        (body? (not (eq :none (operation-body operation))))
        (validator? (eq :required (operation-validator operation))))
    (flet ((token (label expected stages &rest defects)
             (%expect adapter operation label expected stages
                      :defects defects
                      :make-context (request-stage-adapter-%make-token-context adapter)))
           (session (label expected stages)
             (%expect adapter operation label expected stages :defects '(:refused-by-rule))))
      (append
       (token "a token that no rule refuses" '(:handled nil nil) '())
       (token "a rule for a token alone" forbidden '() :refused-by-rule)
       (token "framing before a rule for a token" '(:refused :framing "payload_too_large" 0)
              '(:framing) :refused-by-rule)
       (token "authentication before a rule for a token"
              '(:refused :authentication "unauthorized" 0) '(:authentication) :refused-by-rule)
       (token "a rule for a token before rate-limit" forbidden '(:rate-limit) :refused-by-rule)
       (when validator?
         (token "a rule for a token before validator" forbidden '(:validator) :refused-by-rule))
       (when body?
         (token "a rule for a token before body" forbidden '(:body) :refused-by-rule))
       (when (%reads-for-token? operation)
         (token "a body that a rule needs and that cannot be parsed, before rate-limit"
                '(:refused :authentication "malformed_request") '(:rate-limit) :unparsable-body))
       (session "a session that asks what a token may not" '(:handled nil nil) '())
       (when validator?
         (session "validator for a session that asks what a token may not"
                  '(:refused :validator "precondition_required" 0) '(:validator)))))))

(defun %token-rules-case (adapter)
  "The findings of each operation with rules for a token."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (operation)
            (when (and (operation-token-rules operation)
                       (request-stage-adapter-%make-token-context adapter))
              (%rule-findings adapter operation)))
          (%mutating-operations adapter)))

(defun %budget-findings (adapter operation)
  "The findings of the budget of OPERATION: its place, and what it counts."
  (let ((spent '(:refused :body "rate_limited"))
        (malformed '(:refused :body "malformed_request"))
        (invalid (list :refused :body (%refusal-code :body)))
        (units (request-stage-adapter-%budget-units adapter))
        (have (%operation-defects adapter operation)))
    (labels ((sent (label expected stages &rest defects)
               (%expect adapter operation label expected stages :defects defects))
             (uncounted (label expected stages &rest defects)
               (let* ((before (funcall units (operation-id operation)))
                      (findings (apply #'sent label expected stages defects))
                      (after (funcall units (operation-id operation))))
                 (if (eql before after)
                     findings
                     (append findings
                             (list (format nil "~A: ~A: the budget counted it"
                                           (operation-id operation) label)))))))
      (append
       (sent "a spent budget alone" spent '() :budget-spent)
       (when (eq :required (operation-validator operation))
         (sent "validator before a spent budget" '(:refused :validator "precondition_required" 0)
               '(:validator) :budget-spent))
       (if (eq :after-parse (operation-budget operation))
           (sent "a spent budget before the validation" spent '(:body) :budget-spent)
           (sent "the validation before a spent budget" invalid '(:body) :budget-spent))
       (when (member :handler-refuses have :test #'eq)
         (sent "a spent budget before handler" spent '(:handler) :budget-spent))
       (uncounted "a body that cannot be parsed" malformed '() :unparsable-body)
       (when (%keyed-by-body? operation)
         (uncounted "a body without the budget's key" malformed '() :unkeyed-body))
       (uncounted "a body that is not valid" invalid '(:body))))))

(defun %budget-case (adapter)
  "The findings of each operation with a budget."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (operation)
            (when (and (%budgeted? operation) (request-stage-adapter-%budget-units adapter))
              (%budget-findings adapter operation)))
          (%mutating-operations adapter)))

;;; The idempotency gate
;;;
;;; The gate can answer in three ways, so its pairs are written out here too: stage 5
;;; before 6, 6 before 8, and 6 with the second look of stage 10.

(defun %drained (read-chunk)
  "The chunks that READ-CHUNK, a function, has, as a list."
  (labels ((next (chunks)
             (let ((chunk (funcall read-chunk)))
               (if chunk (next (cons chunk chunks)) (nreverse chunks)))))
    (next '())))

(defun %overtaken-findings (adapter operation)
  "The findings of a first use of OPERATION that has passed the gate when the same request
with the same key runs to its end, on the same thread. The suite comes between the two by
wrapping the gate; the library and the service have no place for it."
  (multiple-value-bind (request head read-chunk)
      (funcall (request-stage-adapter-%build-request adapter) (operation-id operation) '())
    (let* ((id (operation-id operation))
           (chunks (and read-chunk (%drained read-chunk)))
           (records (request-stage-adapter-%record-count adapter))
           (before (funcall records))
           (passes 0) (winner nil))
      (labels ((send (wrap)
                 (let ((chunks (copy-list chunks)))
                   (multiple-value-bind (kind value)
                       (funcall (request-stage-adapter-%run-with-gate adapter) wrap id
                                (%application-stages
                                 '() (request-stage-adapter-%make-context adapter))
                                head request (and read-chunk (lambda () (pop chunks)))
                                +max-body-bytes+)
                     (%observe adapter kind value 0))))
               (overtaking (gate)
                 (lambda (&rest arguments)
                   (let ((values (multiple-value-list (apply gate arguments))))
                     (incf passes)
                     (when (and (= 1 passes) (eq :pass (first values)))
                       (setf winner (send #'identity)))
                     (values-list values))))
               (finding (control &rest arguments)
                 (list (format nil "~A: a request that is overtaken after the gate: ~?" id
                               control arguments))))
        (let* ((observation (send #'overtaking))
               (code (funcall (request-stage-adapter-%overtaken-code adapter) id))
               (stored (- (funcall records) before)))
          (cond ((/= 1 passes)
                 (finding "it did not pass the gate that the suite handed back once"))
                ((null winner)
                 (finding "the gate did not pass a first use"))
                ((not (%matches? winner :handled nil nil))
                 (finding "the one that overtook it came back ~A"
                          (%describe-observation winner)))
                (t (append
                    (unless (%matches? observation :handled nil code)
                      (finding "expected ~A, came back ~A" (%describe :handled nil code)
                               (%describe-observation observation)))
                    (unless (= 1 stored)
                      (finding "~D records were stored for one key" stored))))))))))

(defun %gate-findings (adapter operation)
  "The findings of the idempotency gate of OPERATION: its answers, and its place."
  (let* ((replay-code (funcall (request-stage-adapter-%replay-code adapter)
                               (operation-id operation)))
         (replay (if replay-code
                     (list :refused :idempotency replay-code)
                     '(:replayed nil nil))))
    (labels ((sent (label expected stages &rest defects)
               (%expect adapter operation label expected stages :defects defects))
             (makes? (defect)
               (member defect (%operation-defects adapter operation) :test #'eq))
             (invalid (label stages &rest defects)
               (apply #'sent label (list :refused :body (%refusal-code :body)) stages defects)))
      (append
       (when (makes? :key-reused)
         (sent "a reused key alone"
               (list :refused :idempotency (outcome-problem-code :idempotency-key-reused))
               '() :key-reused))
       (sent "a repeat alone" replay '() :repeated)
       (cond ((not (eq :none (operation-body operation)))
              (invalid "body before idempotency" '(:body) :key-reused))
             ((makes? :unknown-query)
              (invalid "body before idempotency" '() :unknown-query :repeated)))
       (when (makes? :missing-target)
         (sent "idempotency before lookup" replay '(:lookup) :repeated))
       (%overtaken-findings adapter operation)))))

(defun %gate-case (adapter)
  "The findings of each operation that takes an idempotency key and for which the builders
case finds nothing missing."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (operation)
            (when (and (%keyed? operation)
                       (null (%adapter-needs adapter operation))
                       (subsetp (%builder-needs operation)
                                (%operation-defects adapter operation)))
              (%gate-findings adapter operation)))
          (%mutating-operations adapter)))

(defun request-stage-order-waivers (adapter)
  "What the run of ADAPTER does not try of the idempotency gate, though no finding says so: a
list of (OPERATION-ID DEFECT ...), in the order of the manifest, for each keyed operation with
no body whose builder makes no :KEY-REUSED or no :UNKNOWN-QUERY. A :KEY-REUSED that the
declaration calls for is a finding, and is not listed. A service's own suite must hold this
list to the one that is meant."
  (check-type adapter request-stage-adapter)
  (mapcan (lambda (operation)
            (let ((missing (set-difference '(:key-reused :unknown-query)
                                           (append (%operation-defects adapter operation)
                                                   (%builder-needs operation)))))
              (when (and missing (%keyed? operation) (eq :none (operation-body operation)))
                (list (cons (operation-id operation)
                            ;; in one order, since a caller compares the list
                            (sort (copy-list missing) #'string<))))))
          (%mutating-operations adapter)))

;;; The group

(defparameter *request-stage-order-documentation*
  "For each mutating operation of the service's route manifest (every
operation whose method is not GET or HEAD), and for each pair of stages that
the operation has and that follow each other, a request that both stages
would refuse gets the refusal of the earlier one. The order is: the in-flight
limit, the transport refusals, request framing, authentication, the rate
limit, the required validator, the body, the lookup, the revision comparison
and the handler's own refusal. The suite takes the stages an operation has
from its declaration and from the defects its builder can make, replaces the
application's functions with its own, and fails when a builder lacks a
defect that the declaration calls for (the lookup defect where the template
has a path parameter) or when the manifest has no mutating operation. Each
stage's refusal alone must also come back from that stage, so a defect that
has no effect is a finding. And no body may be read for a request that a
stage before the body refused.

Two checks that are no stage of their own have a case each. For an operation
with :TOKEN-REFUSED-WHEN, a request that a rule refuses to an API token is
forbidden after framing and authentication and before the rate limit, the
validator and the body; a body that a rule needs and that cannot be parsed is
malformed there; and a session is asked nothing, nor has its body read early.
For an operation with a :BUDGET, a spent budget refuses where the declaration
places it, before or after the validation, after the validator and before the
handler; and a body that cannot be parsed, one without the budget's key and one
that is not valid leave the budget as it was.

An operation that takes an idempotency key has a case for its gate. A key that was used
for another request is refused at the gate, and a request that succeeded before gets
there what the adapter states of a retry. A body that is not valid is refused before a
key that was used for another request. A repeat whose operation looks for a target that
is no longer there still gets the stored response. And a first use that has passed the
gate when another with its key runs to its end gets what the adapter states, and leaves
one record. An operation with no body has no body that is not valid: a query name that it does
not declare takes that place, when its builder makes one. Where two valid requests cannot
differ, no key is reused. What a run leaves out by this is data, not a finding, and a service's
suite must state it beside its run:

  (is equal '((\"archives.refresh\" :key-reused)) (request-stage-order-waivers adapter))

What the records hold, and one effect for one key, are asserted by the group
idempotency-gate of konbini.lib.idempotency/conformance.

What this group cannot prove (ADR 0018, \"Request stages\" and the Groups
table):
- the order of the application's real functions for stage A, stage B,
  authentication and stage 3: the suite replaces them with its own, and the
  application's own tests prove their order once;
- the order of two checks inside the transaction for an operation where no
  request fails both;
- that a second or later transaction of an operation makes the stage 7
  check: a request can reach only the first;
- more than one request per defect: it tests one request per defect, not
  every invalid request;
- the pairs with no case, because no request fails both stages: stages 1 and 2
  for a request by API token to an operation with no request-only
  authorization, and stages 7 and 10 for a fenced create with no lookup;
- of request-only authorization, the part that needs only the principal has no
  case: the library decides whether a principal may call an operation
  (KONBINI.LIB.HTTP:OPERATION-ALLOWS?, held by that library's tests), but stage
  1, which calls it, is the application's function. The suite replaces that
  function with one that refuses only with unauthorized and never calls
  OPERATION-ALLOWS?. That a refused principal is forbidden before the later
  stages is held by the application's own tests;
- it tries one rule for a token, the one its builder breaks, and not each rule
  or clause of the declaration, nor that the declaration is the one ADR 0014
  asks for: the service's own tests hold those;
- that a budget is given back after the idempotency gate refused or replayed: the
  library's own tests hold it;
- how many units a budget has, what it is keyed by, when a unit is given back
  after the handler was called, and that two requests at once cannot both take
  the last one: the service's own tests hold those. What a budget holds is read
  through the adapter's :budget-units, which the suite must trust;
- how many records there are is read through the adapter's :record-count, which the suite
  must trust, and so is the stage at which it has the gate that it hands over;
- a status is never compared, only a problem code, and the refusals inside
  the transaction are judged through the adapter's :result-code, which the
  suite must trust;
- stored-state authorization inside stage 9 has no case;
- framing is tested by the declared length only (413), not by a media type
  (415) or Accept (406);
- the adapter's :run is the service's own entry: the application's real
  wiring is tested by the application.
The fence stages (2 and 7) are not in this group: they belong to the group
request-stage-fence."
  "What the group states about itself and its limits (ADR 0018).")

(defun request-stage-order ()
  "The conformance group REQUEST-STAGE-ORDER: a fresh group, to be run with
an adapter made by MAKE-REQUEST-STAGE-ADAPTER."
  (make-conformance-group
   "request-stage-order"
   *request-stage-order-documentation*
   (append
    (list (cons "operations" #'%operations-case)
          (cons "builders" #'%builders-case)
          (cons "valid" #'%valid-case)
          (cons "each refusal alone" #'%each-refusal-alone-case))
    (mapcar (lambda (pair)
              (let ((earlier (car pair))
                    (later (cdr pair)))
                (cons (format nil "~(~A~) before ~(~A~)" earlier later)
                      (lambda (adapter) (%pair-case adapter earlier later)))))
            (%all-pairs))
    (list (cons "the rules for a token" #'%token-rules-case)
          (cons "the budget" #'%budget-case)
          (cons "the idempotency gate" #'%gate-case)
          (cons "no body read before the body stage" #'%no-body-read-case)))))

(defun conformance-groups ()
  "The groups of this suite: a fresh list, which the conformance lint reads
with SUITE-GROUP-NAMES of konbini.lib.test-support. A group added to the
suite is added here."
  (list (request-stage-order)))
