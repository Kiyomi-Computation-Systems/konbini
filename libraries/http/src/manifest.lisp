(in-package #:konbini.lib.http)

;;;; The route manifest (ADR 0003, "Provider route validation"; the
;;;; descriptor fields of ADR 0008). A provider writes plain data; this
;;;; reads it into an immutable value. The data form is provisional until
;;;; Phase 4 (decision 8 of the Phase 2 plan).

(alexandria:define-constant +route-methods+ '(:get :head :post :put :patch :delete)
  :test #'equal
  :documentation "The methods an operation may declare, in the order every
list of methods here is given. OPTIONS is the application's.")

(alexandria:define-constant +route-kinds+ '(:normal :administration :non-json)
  :test #'equal
  :documentation "The kinds of operation (ADR 0003: \"a normal,
administration, or non-JSON operation\").")

(defstruct (operation (:constructor %make-operation
                          (%method %template %id %kind %policy %contract %handler-factory
                           %authentication %validator %body %idempotency-key %query
                           %principal %token-rules %budget))
                      (:copier nil)
                      (:predicate operation?)
                      (:conc-name %operation-))
  "One operation of a route manifest. Immutable. Made only by
READ-ROUTE-MANIFEST."
  (%method nil :read-only t)
  (%template nil :read-only t)
  (%id "" :type string :read-only t)
  (%kind nil :read-only t)
  (%policy nil :read-only t)
  (%contract "" :type string :read-only t)
  (%handler-factory nil :read-only t)
  (%authentication :required :read-only t)
  (%validator :none :read-only t)
  (%body :none :read-only t)
  (%idempotency-key :none :read-only t)
  (%query '() :type list :read-only t)
  (%principal :any :read-only t)
  (%token-rules '() :type list :read-only t)
  (%budget :none :read-only t))

(defstruct (route-manifest (:constructor %make-route-manifest (%operations))
                           (:copier nil)
                           (:predicate route-manifest?))
  "A provider's route manifest. Immutable. Made only by READ-ROUTE-MANIFEST."
  (%operations '() :type list :read-only t))

(alexandria:define-constant +operation-keys+
    '(:method :template :operation-id :kind :policy :contract :handler-factory)
  :test #'equal
  :documentation "The seven keys of an operation, in the order they are checked.")

(defun %manifest-pairs (value position)
  "A fresh list of conses (KEY . VALUE), in order, for VALUE, a property
list. Signals MANIFEST-INVALID :NOT-A-PLIST at POSITION when VALUE is not a
proper list of an even number of items whose keys are keywords."
  (flet ((refuse ()
           (error 'manifest-invalid :reason :not-a-plist :position position)))
    (unless (%proper-list? value)
      (refuse))
    (labels ((walk (rest pairs)
               (cond ((null rest) (nreverse pairs))
                     ((or (not (keywordp (car rest))) (null (cdr rest)))
                      (refuse))
                     (t (walk (cddr rest)
                              (cons (cons (car rest) (cadr rest)) pairs))))))
      (walk value '()))))

(defun %check-keys (pairs allowed position &optional optional)
  "Signals MANIFEST-INVALID at POSITION: :UNKNOWN-KEY for a key outside
ALLOWED and OPTIONAL, then :MISSING-KEY for a key of ALLOWED that is absent,
then :DUPLICATE-KEY for a key of either given twice."
  (dolist (pair pairs)
    (unless (or (member (car pair) allowed :test #'eq)
                (member (car pair) optional :test #'eq))
      (error 'manifest-invalid :reason :unknown-key :position position)))
  (dolist (key allowed)
    (unless (assoc key pairs :test #'eq)
      (error 'manifest-invalid :reason :missing-key :position position)))
  (dolist (key (append allowed optional))
    (when (rest (remove-if-not (lambda (pair) (eq key (car pair))) pairs))
      (error 'manifest-invalid :reason :duplicate-key :position position))))

(alexandria:define-constant +request-keys+
    '((:authentication :required :none)
      (:principal :any :session)
      (:validator :none :required)
      (:body :none :json :merge-patch)
      (:idempotency-key :none :accepted)
      (:budget :none :after-parse :after-validation))
  :test #'equal
  :documentation "The keys of an operation's :REQUEST declaration that take
one of a set of values, each with those values; the first is the default. The
declaration has two keys more, +REQUEST-LIST-KEYS+.")

(alexandria:define-constant +request-list-keys+ '(:query :token-refused-when)
  :test #'equal
  :documentation "The keys of an operation's :REQUEST declaration that take a
list: see %QUERY-DECLARATION? and %TOKEN-RULES?.")

(defun %query-declaration? (value)
  "True when VALUE is a proper list of distinct strings, each a snake_case name
by SNAKE-CASE-NAME?: the query names an operation takes (ADR 0003, \"Query
parameter names and values\")."
  (and (%proper-list? value)
       (every #'snake-case-name? value)
       (let ((seen (make-hash-table :test 'equal)))
         (every (lambda (name)
                  (unless (gethash name seen)
                    (setf (gethash name seen) t)))
                value))))

(defun %clause-text? (value)
  "True when VALUE is a string that is not empty."
  (and (stringp value) (plusp (length value))))

(defun %member-clause? (clause)
  "True when CLAUSE, one of a rule of :TOKEN-REFUSED-WHEN, looks at the body."
  (not (eq :own-subject (first clause))))

(defun %token-clause? (value parameters)
  "True when VALUE is a clause of a rule of :TOKEN-REFUSED-WHEN as
READ-ROUTE-MANIFEST describes it, for a template whose parameters are named
PARAMETERS."
  (and (%proper-list? value)
       (case (first value)
         (:own-subject (and (= 2 (length value))
                            (stringp (second value))
                            (member (second value) parameters :test #'string=)
                            t))
         (:member-present (and (= 2 (length value)) (%clause-text? (second value))))
         ((:member-contains :member-equals)
          (and (= 3 (length value)) (every #'%clause-text? (rest value))))
         (t nil))))

(defun %token-rules? (value parameters body)
  "True when VALUE is a proper list of rules, each a proper list of one or more
%TOKEN-CLAUSE?, for a template of PARAMETERS and an operation of BODY: with no
body no clause looks at one. A caller has one subject, so a rule names it once
at most."
  (and (%proper-list? value)
       (every (lambda (rule)
                (and (consp rule)
                     (%proper-list? rule)
                     (every (lambda (clause)
                              (and (%token-clause? clause parameters)
                                   (not (and (eq body :none) (%member-clause? clause)))))
                            rule)
                     (>= 1 (count :own-subject rule :key #'first))))
              value)))

(defun %copy-token-rules (rules)
  "A copy of RULES that shares no list and no string with it."
  (labels ((copy (value)
             (typecase value
               (cons (mapcar #'copy value))
               (string (copy-seq value))
               (t value))))
    (copy rules)))

(defun %request-declaration (value method template position)
  "Eight values, the authentication, the validator, the body, the idempotency
key, the query names, the principal, the rules for a token and the budget of the
:REQUEST declaration VALUE of the operation of METHOD and TEMPLATE at POSITION.
Signals MANIFEST-INVALID :BAD-REQUEST-DECLARATION at POSITION for any fault of
VALUE."
  (flet ((refuse ()
           (error 'manifest-invalid :reason :bad-request-declaration :position position)))
    (unless (%proper-list? value)
      (refuse))
    (let ((pairs (labels ((walk (rest pairs)
                            (cond ((null rest) (nreverse pairs))
                                  ((null (cdr rest)) (refuse))
                                  ((or (member (car rest) +request-list-keys+ :test #'eq)
                                       (assoc (car rest) +request-keys+ :test #'eq))
                                   (when (assoc (car rest) pairs :test #'eq)
                                     (refuse))
                                   (walk (cddr rest) (acons (car rest) (cadr rest) pairs)))
                                  (t (refuse)))))
                   (walk value '()))))
      (flet ((value-of (key)
               (let ((given (assoc key pairs :test #'eq))
                     (allowed (cdr (assoc key +request-keys+ :test #'eq))))
                 (cond ((null given) (first allowed))
                       ((member (cdr given) allowed :test #'eq) (cdr given))
                       (t (refuse))))))
        (let ((authentication (value-of :authentication))
              (validator (value-of :validator))
              (body (value-of :body))
              (key (value-of :idempotency-key))
              (principal (value-of :principal))
              (budget (value-of :budget))
              (query (cdr (assoc :query pairs :test #'eq)))
              (rules (cdr (assoc :token-refused-when pairs :test #'eq))))
          (unless (and (%query-declaration? query)
                       (%token-rules? rules (template-parameter-names template) body))
            (refuse))
          ;; the body fits the method (a PATCH has the merge-patch body, declared or
          ;; not: ADR 0003, "Merge Patch"); an unauthenticated operation takes no
          ;; idempotency key (ADR 0003) and has no principal; a rule for a token
          ;; stands only where a token can come; a budget is checked against a
          ;; parsed body, and without authentication before any other validation (ADR
          ;; 0018, "Unauthenticated mutating operations")
          (when (or (and (member method '(:get :head)) (not (eq body :none)))
                    (and (eq method :patch) (not (eq body :merge-patch)))
                    (and (eq body :merge-patch) (not (eq method :patch)))
                    (and (eq authentication :none)
                         (or (eq key :accepted) (eq principal :session)
                             (eq budget :after-validation)))
                    (and rules
                         (or (eq authentication :none) (eq principal :session)))
                    (and (eq body :none) (not (eq budget :none))))
            (refuse))
          (values authentication validator body key (mapcar #'copy-seq query)
                  principal (%copy-token-rules rules) budget))))))

(defun %ascii-lower? (char)
  (char<= #\a char #\z))

(defun %ascii-digit? (char)
  (char<= #\0 char #\9))

(defun %operation-id? (value)
  "True when VALUE is a string that is a capability prefix (one or more of a
to z, 0 to 9 and the hyphen, neither beginning nor ending with a hyphen), one
dot, and a lower-camel name (a to z, then ASCII letters and digits)."
  (and (stringp value)
       (let ((dot (position #\. value)))
         (and dot
              (plusp dot)
              (< (1+ dot) (length value))
              (%kebab-segment? (subseq value 0 dot))
              (%ascii-lower? (char value (1+ dot)))
              (every (lambda (char)
                       (or (%ascii-lower? char) (char<= #\A char #\Z) (%ascii-digit? char)))
                     (subseq value (1+ dot)))))))

(defun %read-policy (value)
  "The policy that VALUE, the value of :POLICY, says: :PUBLIC, the POLICY of a
form of KONBINI.LIB.IDENTITY:POLICY-FORM, or NIL for anything else."
  (if (eq value :public)
      :public
      (form-policy value)))

(defun %session-form? (form)
  "True when FORM, a policy form, refuses every API-token principal because it
requires a session principal."
  (case (first form)
    (:session-principal t)
    (:all-of (some #'%session-form? (rest form)))
    (:any-of (every #'%session-form? (rest form)))
    (t nil)))

(defun %policy-fits? (policy authentication principal)
  "True when POLICY, of %READ-POLICY, is one for an operation that declares
AUTHENTICATION and PRINCIPAL: :PUBLIC exactly when there is no authentication,
and no policy that requires a session where the operation takes any principal,
since the document would then offer a token that is never taken."
  (if (eq authentication :none)
      (eq policy :public)
      (and (policy? policy)
           (or (eq principal :session)
               (not (%session-form? (policy-form policy)))))))

(defun %refuse-operation! (reason position)
  (error 'manifest-invalid :reason reason :position position))

(defun %parse-operation-template (text position)
  "The ROUTE-TEMPLATE of TEXT, the template of the operation at POSITION. A
template that PARSE-ROUTE-TEMPLATE refuses is signalled again as the same
reason, with POSITION."
  (handler-case (parse-route-template text)
    (template-invalid (condition)
      (error 'template-invalid :reason (template-invalid-reason condition)
                               :position position))))

(defun %read-operation (item position)
  "The OPERATION that ITEM, one element of the :OPERATIONS list, describes.
POSITION is its index."
  (let ((pairs (%manifest-pairs item position)))
    (%check-keys pairs +operation-keys+ position '(:request))
    (flet ((value (key) (cdr (assoc key pairs :test #'eq))))
      (let ((method (value :method)))
        (cond ((eq method :options) (%refuse-operation! :options-not-allowed position))
              ((not (member method +route-methods+ :test #'eq))
               (%refuse-operation! :bad-method position)))
        (let ((template (value :template)))
          (unless (stringp template) (%refuse-operation! :bad-template position))
          (let ((template (%parse-operation-template template position))
                (id (value :operation-id)))
            (unless (%operation-id? id) (%refuse-operation! :bad-operation-id position))
            (let ((kind (value :kind)))
              (unless (member kind +route-kinds+ :test #'eq)
                (%refuse-operation! :bad-kind position))
              (let ((policy (%read-policy (value :policy))))
                (unless policy
                  (%refuse-operation! :bad-policy position))
                (let ((contract (value :contract)))
                  (unless (and (stringp contract) (plusp (length contract)))
                    (%refuse-operation! :bad-contract position))
                  (let ((factory (value :handler-factory)))
                    (unless (functionp factory)
                      (%refuse-operation! :bad-handler-factory position))
                    (multiple-value-bind (authentication validator body key query principal
                                          rules budget)
                        (%request-declaration (if (assoc :request pairs :test #'eq)
                                                  (value :request)
                                                  '())
                                              method template position)
                      (unless (%policy-fits? policy authentication principal)
                        (%refuse-operation! :bad-policy position))
                      (%make-operation method template (copy-seq id) kind policy
                                       (copy-seq contract) factory
                                       authentication validator body key query
                                       principal rules budget))))))))))))

(defun read-route-manifest (data)
  "The ROUTE-MANIFEST that DATA describes. DATA is plain data that a provider
can write with no symbol of this package:

  (:operations (OPERATION ...))

where :OPERATIONS is the only key and its value is a proper list, which may
be empty, of operations, each a property list with exactly these seven keys,
in any order, and one optional eighth, :REQUEST:

  :METHOD           one of +ROUTE-METHODS+.
  :TEMPLATE         a string that PARSE-ROUTE-TEMPLATE accepts.
  :OPERATION-ID     the public operation identifier (ADR 0008): a string
                    that is a capability prefix, one dot, and a lower-camel
                    name. The prefix is one or more of a to z, 0 to 9 and
                    the hyphen, and neither begins nor ends with a hyphen.
                    The name begins with one of a to z and goes on with
                    ASCII letters and digits. \"archives.listBookmarks\"
                    and \"reader.markArticleRead\" are identifiers;
                    \"listBookmarks\", \"archives.ListBookmarks\",
                    \"archives.list_bookmarks\", \"Archives.list\",
                    \"archives.list.all\", \"-.a\" and \"a-.b\" are not.
  :KIND             one of +ROUTE-KINDS+.
  :POLICY           who may call the operation, as plain data: :PUBLIC for
                    an operation with :AUTHENTICATION :NONE and for no other;
                    else a form that KONBINI.LIB.IDENTITY:FORM-POLICY reads:
                      (:authentication)      any principal
                      (:permission :admin)   one that holds the permission
                      (:session-principal)   a session, not an API token
                      (:subject ID)          that subject
                      (:all-of FORM ...)  (:any-of FORM ...)
                    A request whose context the policy does not allow is
                    refused in stage 1 (OPERATION-ALLOWS?). A form that
                    refuses every API token, by a :SESSION-PRINCIPAL that is
                    the form, a part of an :ALL-OF or in every part of an
                    :ANY-OF, needs :PRINCIPAL :SESSION beside it.
  :CONTRACT         the reference to the operation's request and response
                    contract: a string that is not empty.
  :HANDLER-FACTORY  a function. It is kept and never called here: the
                    application calls it when handlers are made, after the
                    manifest has been read and compared (decision 7 of the
                    Phase 2 plan).
  :REQUEST          optional: a property list of at most these keys, each
                    at most once and each optional, with the first value of
                    each as its default. Absent is the same as empty.
                      :AUTHENTICATION  :REQUIRED or :NONE
                      :PRINCIPAL       :ANY or :SESSION: :SESSION is for an
                                       operation that refuses an API-token
                                       principal whatever the request (ADR
                                       0014, \"Operations that require a
                                       session\")
                      :VALIDATOR       :NONE or :REQUIRED: whether the
                                       request needs an If-Match
                      :BODY            :NONE, :JSON or :MERGE-PATCH
                      :IDEMPOTENCY-KEY :NONE or :ACCEPTED
                      :QUERY           a proper list of distinct snake_case
                                       names (SNAKE-CASE-NAME?): the query
                                       parameters the operation takes. None by
                                       default. RUN-REQUEST-STAGES refuses any
                                       other name; limit and cursor are
                                       declared like any other.
                      :TOKEN-REFUSED-WHEN  a proper list of rules: the requests
                                       that are refused for an API-token
                                       principal, and not for a session (ADR
                                       0014, \"Operations that require a
                                       session\"). None by default. See below.
                      :BUDGET          :NONE, :AFTER-PARSE or
                                       :AFTER-VALIDATION: whether the service
                                       holds a request to a budget of its own,
                                       and where (MAKE-OPERATION-STAGES).
                    A :GET or :HEAD operation has body :NONE. A :PATCH
                    operation has body :MERGE-PATCH (ADR 0003, \"Merge
                    Patch\"), so it must say so: it is refused when
                    :REQUEST, or its :BODY, is absent or gives another
                    body. :MERGE-PATCH is for :PATCH only. An operation
                    with :AUTHENTICATION :NONE does not give
                    :IDEMPOTENCY-KEY :ACCEPTED (ADR 0003: an
                    unauthenticated operation takes no idempotency key) nor
                    :PRINCIPAL :SESSION, nor :BUDGET :AFTER-VALIDATION (ADR
                    0018: its budget is checked before any other validation). A
                    :BUDGET other than :NONE needs a body.

A rule of :TOKEN-REFUSED-WHEN is a proper list of one or more clauses, and
refuses a request for which every one of them holds; a request that any rule
refuses is refused. The clauses, and there are no others:

  (:own-subject PARAMETER)      the path parameter PARAMETER, one of the
                                template's, is the caller's own subject.
  (:member-present NAME)        the body has the top-level member NAME, whatever
                                its value, null included.
  (:member-contains NAME VALUE) that member is an array that holds the string
                                VALUE.
  (:member-equals NAME VALUE)   that member is the string VALUE.

NAME and VALUE are strings that are not empty. A clause that names a member
needs a body. A rule has one :OWN-SUBJECT clause at most. Rules stand on no operation with :AUTHENTICATION :NONE or
:PRINCIPAL :SESSION, where they could never refuse. RUN-REQUEST-STAGES
evaluates them, in stage 1. For example, ADR 0014's row for the PATCH of a
subject:

  (((:member-contains \"permissions\" \"admin\"))
   ((:own-subject \"subject_id\") (:member-present \"login_name\"))
   ((:own-subject \"subject_id\") (:member-present \"permissions\")))

Signals a MANIFEST-INVALID with one of these reasons. POSITION is NIL for a
fault of the top-level list (DATA, its keys, the value of :OPERATIONS) and
the zero-based index of the operation for a fault inside an operation:

  :NOT-A-PLIST          DATA is not a proper list of an even number of
                        items whose keys are keywords. A dotted and a
                        circular list are this, and so is an operation that
                        is not such a list (with its POSITION).
  :UNKNOWN-KEY          a key other than those named above.
  :MISSING-KEY          a named key that is absent.
  :DUPLICATE-KEY        a key given twice in one property list.
  :OPERATIONS-NOT-A-LIST  the value of :OPERATIONS is not a proper list.
  :OPTIONS-NOT-ALLOWED  the method is :OPTIONS (ADR 0003: no
                        provider-defined OPTIONS handler).
  :BAD-METHOD           any other method outside +ROUTE-METHODS+.
  :BAD-OPERATION-ID  :BAD-KIND  :BAD-POLICY  :BAD-CONTRACT
  :BAD-HANDLER-FACTORY  the value under that key is not as described. A
                        :POLICY that is well formed and does not fit the
                        :REQUEST declaration is :BAD-POLICY too, looked for
                        after it.
  :BAD-REQUEST-DECLARATION  the value of :REQUEST is not a proper list of an
                        even number of items; has a key outside the eight
                        above, or one twice; has a value outside its set, or
                        a :QUERY or a :TOKEN-REFUSED-WHEN that is not as
                        described; a
                        body that does not fit the method (above); an
                        idempotency key, a session principal or a rule for a
                        token on an unauthenticated operation, or a budget
                        after its validation; such a rule on a session-only
                        one; or a budget with no body.

A template that PARSE-ROUTE-TEMPLATE refuses signals a TEMPLATE-INVALID
with its reason and with TEMPLATE-INVALID-POSITION the zero-based index of
the operation, and a :TEMPLATE that is not a string a MANIFEST-INVALID with
reason :BAD-TEMPLATE. Operations are looked at from the first; within one
operation the structure is looked at before any value, and the values in
the order of the list above, :REQUEST last. No other condition is signalled, whatever DATA
is.

Faults between operations (two with one identifier, one method and template
twice) are COMPOSE-ROUTE-TABLE's. The manifest copies every string: changing
DATA afterwards changes nothing. The provider's mount is no part of DATA and
is never given to the provider."
  (let ((pairs (%manifest-pairs data nil)))
    (declare (type list pairs))
    (%check-keys pairs '(:operations) nil)
    (let ((operations (cdr (assoc :operations pairs))))
      (unless (%proper-list? operations)
        (error 'manifest-invalid :reason :operations-not-a-list :position nil))
      (%make-route-manifest
       (labels ((walk (remaining position items)
                  (if (endp remaining)
                      (nreverse items)
                      (walk (rest remaining) (1+ position)
                            (cons (%read-operation (first remaining) position) items)))))
         (walk operations 0 '()))))))

(defun manifest-operations (manifest)
  "A fresh list of the operations of MANIFEST, in the order of its data.
Signals a TYPE-ERROR for anything but a ROUTE-MANIFEST."
  (check-type manifest route-manifest)
  (copy-list (route-manifest-%operations manifest)))

(defun operation-method (operation)
  "The method of OPERATION, one of +ROUTE-METHODS+. This and the six readers
after it signal a TYPE-ERROR for anything but an OPERATION."
  (check-type operation operation)
  (%operation-%method operation))

(defun operation-template (operation)
  "The ROUTE-TEMPLATE of OPERATION, mount-relative."
  (check-type operation operation)
  (%operation-%template operation))

(defun operation-id (operation)
  "The public operation identifier of OPERATION, as a fresh string."
  (check-type operation operation)
  (copy-seq (%operation-%id operation)))

(defun operation-kind (operation)
  "The kind of OPERATION, one of +ROUTE-KINDS+."
  (check-type operation operation)
  (%operation-%kind operation))

(defun operation-policy (operation)
  "The policy of OPERATION: a KONBINI.LIB.IDENTITY policy, or :PUBLIC for an
operation that declares no authentication."
  (check-type operation operation)
  (%operation-%policy operation))

(defun operation-contract (operation)
  "The contract reference of OPERATION, as a fresh string."
  (check-type operation operation)
  (copy-seq (%operation-%contract operation)))

(defun operation-handler-factory (operation)
  "The handler factory of OPERATION: the function its data gave."
  (check-type operation operation)
  (%operation-%handler-factory operation))

(defun operation-authentication (operation)
  "Whether OPERATION needs authentication: :REQUIRED (the default) or :NONE.
Signals a TYPE-ERROR for anything but an OPERATION."
  (check-type operation operation)
  (%operation-%authentication operation))

(defun operation-principal (operation)
  "The kind of principal OPERATION takes: :ANY (the default), or :SESSION for one
that refuses every API-token principal. Signals a TYPE-ERROR for anything but an
OPERATION."
  (check-type operation operation)
  (%operation-%principal operation))

(defun operation-allows? (operation context)
  "T when OPERATION, one that declares authentication, takes a request of
CONTEXT, a KONBINI.LIB.IDENTITY request context: its principal kind is one
OPERATION-PRINCIPAL takes, and OPERATION-POLICY allows it; else NIL. This is
the request-only authorization of stage 1 that needs the principal alone (ADR
0018). Signals a TYPE-ERROR for any other argument, an operation without
authentication included."
  (check-type operation operation)
  (let ((policy (%operation-%policy operation)))
    (check-type policy (satisfies policy?))
    (let ((allowed? (allows? policy context)))
      (and allowed?
           (or (eq :any (%operation-%principal operation))
               (eq :session (context-principal-kind context)))))))

(defun operation-token-rules (operation)
  "The rules of :TOKEN-REFUSED-WHEN of OPERATION, as a fresh copy of the data
READ-ROUTE-MANIFEST describes; the empty list when it declares none. Signals a
TYPE-ERROR for anything but an OPERATION."
  (check-type operation operation)
  (%copy-token-rules (%operation-%token-rules operation)))

(defun operation-budget (operation)
  "Where OPERATION holds a request to its service's budget: :NONE (the default),
:AFTER-PARSE or :AFTER-VALIDATION. Signals a TYPE-ERROR for anything but an
OPERATION."
  (check-type operation operation)
  (%operation-%budget operation))

(defun operation-validator (operation)
  "Whether OPERATION needs an If-Match validator: :NONE (the default) or
:REQUIRED. Signals a TYPE-ERROR for anything but an OPERATION."
  (check-type operation operation)
  (%operation-%validator operation))

(defun operation-body (operation)
  "The body OPERATION declares: :NONE (the default), :JSON or :MERGE-PATCH.
Signals a TYPE-ERROR for anything but an OPERATION."
  (check-type operation operation)
  (%operation-%body operation))

(defun operation-query (operation)
  "The query names OPERATION takes: a fresh list of fresh strings, in the order
declared; the empty list by default. Signals a TYPE-ERROR for anything but an
OPERATION."
  (check-type operation operation)
  (mapcar #'copy-seq (%operation-%query operation)))

(defun operation-idempotency-key (operation)
  "Whether OPERATION takes an idempotency key: :NONE (the default) or
:ACCEPTED. Signals a TYPE-ERROR for anything but an OPERATION."
  (check-type operation operation)
  (%operation-%idempotency-key operation))
