(in-package #:konbini.lib.http)

;;;; The request stages before the transaction (ADR 0018, "Request stages in
;;;; konbini.lib.http"; ADR 0003, "Request limits"). One function,
;;;; RUN-REQUEST-STAGES, takes a request from the in-flight limit to the
;;;; service operation, in one fixed order. The application and the service
;;;; give it functions; neither can reorder them.
;;;;
;;;; The order, with the name each stage has here (decision 10 of the Phase 2
;;;; plan puts the route's answer between the two halves of stage B, and 406
;;;; at the end of the framing checks):
;;;;
;;;;   A  :admission        the application's in-flight limit
;;;;   B  :transport        the application's two refusals of ADR 0014
;;;;      :routing          404 or 405, from FIND-ROUTE's answer
;;;;   B  :framing          413, 415 and 406, from the headers alone
;;;;   1  :authentication   the application's authentication and request-only
;;;;                        authorization, then the operation's rules for an
;;;;                        API token, which may read the body early
;;;;   2  :fence-entry      the service's deletion fence, entry check
;;;;   3  :rate-limit       the application's rate limit
;;;;   4  :validator        428, from the headers alone
;;;;   5  :body             the body read under the limit, parsed, the declared
;;;;                        query names and the patch object checked, the
;;;;                        service's validation, and the form of the idempotency
;;;;                        key; the service's budget, when the operation
;;;;                        declares one, right after the parse or after the
;;;;                        validation
;;;;   6  :idempotency      the service's idempotency gate
;;;;      then the service's handler
;;;;
;;;; Nothing here opens a socket or a transaction, reads a clock or keeps
;;;; state. The interface is provisional until Phase 4 (ADR 0018, "Order of
;;;; work").

(alexandria:define-constant +request-stages+
    '(:admission :transport :routing :framing :authentication :fence-entry
      :rate-limit :validator :body :idempotency)
  :test #'equal
  :documentation "The names of the stages RUN-REQUEST-STAGES runs before the
handler, in the order it runs them.")

(define-condition stage-protocol-violated (error)
  ((stage :initarg :stage :initform nil :reader stage-protocol-violated-stage))
  (:report (lambda (condition stream)
             (format stream "A function of stage ~(~A~) answered outside the stage protocol."
                     (stage-protocol-violated-stage condition))))
  (:documentation "A function given to RUN-REQUEST-STAGES answered something
the stage protocol does not allow. It is a fault of the application's or the
service's code. STAGE is one of +REQUEST-STAGES+. The report
prints the stage and nothing of the answer."))

;;; The head of a request

(defstruct (request-head (:constructor %make-request-head
                             (%content-length %content-type %accept %if-match %idempotency-key))
                         (:copier nil)
                         (:predicate request-head?)
                         (:conc-name %head-))
  "The headers of a request that the stages read. Immutable. Made only by
MAKE-REQUEST-HEAD."
  (%content-length nil :read-only t)
  (%content-type nil :read-only t)
  (%accept nil :read-only t)
  (%if-match nil :read-only t)
  (%idempotency-key nil :read-only t))

(defmethod print-object ((head request-head) stream)
  "Print the type only: every slot is text of a request."
  (print-unreadable-object (head stream)
    (write-string "REQUEST-HEAD" stream)))

(defun make-request-head (&key content-length content-type accept if-match idempotency-key)
  "A REQUEST-HEAD. CONTENT-LENGTH is the declared length of the body, a
non-negative integer, or NIL when the request declares none; the caller has
already refused a length that is not a number. CONTENT-TYPE, ACCEPT, IF-MATCH and
IDEMPOTENCY-KEY are the values of those headers, strings, or NIL for a header that
is absent; an empty string is a header that is there. A header sent in several lines
is one value, the lines joined by a comma. The strings are copied. Signals a
TYPE-ERROR for anything else; the
report of a TYPE-ERROR prints the offending argument: never show or log it."
  (check-type content-length (or null (integer 0)))
  (check-type content-type (or null string))
  (check-type accept (or null string))
  (check-type if-match (or null string))
  (check-type idempotency-key (or null string))
  (%make-request-head content-length
                      (and content-type (copy-seq content-type))
                      (and accept (copy-seq accept))
                      (and if-match (copy-seq if-match))
                      (and idempotency-key (copy-seq idempotency-key))))

(defun head-content-length (head)
  "The declared length of the body of HEAD, a REQUEST-HEAD, or NIL."
  (check-type head request-head)
  (%head-%content-length head))

(defun head-content-type (head)
  "The Content-Type of HEAD, a REQUEST-HEAD: a fresh string, or NIL."
  (check-type head request-head)
  (let ((value (%head-%content-type head)))
    (and value (copy-seq value))))

(defun head-accept (head)
  "The Accept of HEAD, a REQUEST-HEAD: a fresh string, or NIL."
  (check-type head request-head)
  (let ((value (%head-%accept head)))
    (and value (copy-seq value))))

(defun head-if-match (head)
  "The If-Match of HEAD, a REQUEST-HEAD: a fresh string, or NIL."
  (check-type head request-head)
  (let ((value (%head-%if-match head)))
    (and value (copy-seq value))))

(defun head-idempotency-key (head)
  "The Idempotency-Key of HEAD, a REQUEST-HEAD: a fresh string, whatever its form,
or NIL. Never show or log it."
  (check-type head request-head)
  (let ((value (%head-%idempotency-key head)))
    (and value (copy-seq value))))

;;; A refusal

(defstruct (refusal (:constructor %make-refusal
                        (%code %issues %retry-after %allow %members %stage))
                    (:copier nil)
                    (:predicate refusal?))
  "Why a request was refused, by a stage or by a handler. Immutable. Made by
MAKE-REFUSAL and OUTCOME-REFUSAL, and by RUN-REQUEST-STAGES for the refusals it
makes itself. A handler's refusal is the RESULT of :HANDLED, with no stage."
  (%code "" :type string :read-only t)
  (%issues '() :type list :read-only t)
  (%retry-after nil :read-only t)
  (%allow '() :type list :read-only t)
  (%members '() :type list :read-only t)
  (%stage nil :read-only t))

(defmethod print-object ((refusal refusal) stream)
  "Print the code and the stage, never an issue or a member."
  (print-unreadable-object (refusal stream)
    (format stream "REFUSAL ~A~@[ at ~(~A~)~]" (refusal-%code refusal)
            (refusal-%stage refusal))))

(defun %allow-list? (value)
  "True when VALUE is a proper list of members of +ROUTE-METHODS+."
  (and (%proper-list? value)
       (every (lambda (method) (member method +route-methods+ :test #'eq)) value)))

(defun %allow-set? (value)
  "True when VALUE is a non-empty proper list of distinct members of
+ROUTE-METHODS+: the Allow of a 405."
  (and (%allow-list? value)
       (consp value)
       (= (length value) (length (remove-duplicates value :test #'eq)))))

(defun make-refusal (code &key issues retry-after allow members)
  "A REFUSAL with no stage. CODE is the problem code, a string that is a
lowercase snake_case name; whether a catalog has it is REFUSAL-PROBLEM's
question. ISSUES is a proper list of VALIDATION-ISSUEs. RETRY-AFTER is NIL or
a non-negative integer of seconds, for the Retry-After of a 429 or a 503.
ALLOW is a proper list of methods of +ROUTE-METHODS+, for the Allow of a
405. CODE and the lists are copied.

MEMBERS is the extension members of the Problem (RFC 9457, section 3.2), for a code
that the service owns and whose declaration shows them: a proper list of conses
\(NAME . VALUE), NAME a lowercase snake_case name and VALUE a JSON value. They are
kept as data, so that a refusal can be stored and answered again. A VALUE is not
copied: do not change it afterwards. Whether the code declares them is
REFUSAL-MEMBER-FAULT's question.

Signals a TYPE-ERROR when CODE is no string, ISSUES no proper list of
VALIDATION-ISSUEs, RETRY-AFTER neither NIL nor a non-negative integer, or
ALLOW no proper list of methods; and PROBLEM-INVALID, :BAD-REFUSAL-CODE when
CODE is a string and no lowercase snake_case name, and for MEMBERS the first that
holds of :BAD-MEMBERS, no such list; :STANDARD-MEMBER, a NAME of +PROBLEM-MEMBERS+,
which no refusal may set; :DUPLICATE-MEMBER; and :BAD-MEMBER-VALUE, a VALUE that
WRITE-JSON refuses. The report of a TYPE-ERROR
prints the offending argument: never show or log it."
  (check-type code string)
  (check-type issues (satisfies %issue-list?))
  (check-type retry-after (or null (integer 0)))
  (check-type allow (satisfies %allow-list?))
  (unless (snake-case-name? code)
    (error 'problem-invalid :reason :bad-refusal-code))
  (%make-refusal (copy-seq code) (copy-list issues) retry-after (copy-list allow)
                 (%checked-members members) nil))

(defun outcome-refusal (outcome &key issues)
  "The REFUSAL, with no stage, of OUTCOME, one of +SHARED-OUTCOMES+, with the
code OUTCOME-PROBLEM-CODE gives and ISSUES as MAKE-REFUSAL takes them. Signals
a TYPE-ERROR when OUTCOME is no shared outcome, and PROBLEM-INVALID
:OUTCOME-WITHOUT-PROBLEM for :UNCHANGED."
  (let ((code (outcome-problem-code outcome)))
    (unless code
      (error 'problem-invalid :reason :outcome-without-problem))
    (make-refusal code :issues issues)))

(defun refusal-code (refusal)
  "The problem code of REFUSAL: a fresh string."
  (check-type refusal refusal)
  (copy-seq (refusal-%code refusal)))

(defun refusal-issues (refusal)
  "The validation issues of REFUSAL, as a fresh list in the order given."
  (check-type refusal refusal)
  (copy-list (refusal-%issues refusal)))

(defun refusal-retry-after (refusal)
  "The seconds a client should wait, of REFUSAL: a non-negative integer, or
NIL."
  (check-type refusal refusal)
  (refusal-%retry-after refusal))

(defun refusal-allow (refusal)
  "The methods of the Allow header of REFUSAL, as a fresh list; the empty
list when none was given."
  (check-type refusal refusal)
  (copy-list (refusal-%allow refusal)))

(defun refusal-members (refusal)
  "The extension members of REFUSAL, a fresh alist of names and JSON values in the
order given; the empty list when it has none."
  (check-type refusal refusal)
  (mapcar (lambda (member) (cons (copy-seq (car member)) (cdr member)))
          (refusal-%members refusal)))

(defun refusal-member-fault (entry refusal)
  "What is wrong with the extension members of REFUSAL for ENTRY, the CATALOG-ENTRY
of its code: :UNDECLARED-MEMBER when it has one that ENTRY-MEMBERS lacks, else
:MISSING-MEMBER when it lacks one of those, else NIL. A shared entry declares none."
  (check-type entry catalog-entry)
  (check-type refusal refusal)
  (%member-fault entry (refusal-%members refusal)))

(defun refusal-stage (refusal)
  "The stage that refused, of REFUSAL: one of +REQUEST-STAGES+, or NIL for a
refusal that RUN-REQUEST-STAGES has not returned."
  (check-type refusal refusal)
  (refusal-%stage refusal))

(defun refusal-problem (catalog refusal request-id)
  "The PROBLEM of REFUSAL in CATALOG for the request REQUEST-ID, by
MAKE-PROBLEM with the refusal's code, issues and members and the catalog's detail.
Signals as MAKE-PROBLEM does, so PROBLEM-INVALID :UNKNOWN-CODE for a code
the catalog lacks and the faults of REFUSAL-MEMBER-FAULT, and a TYPE-ERROR when
REFUSAL is no REFUSAL. The
Retry-After and the Allow of the refusal are not in the Problem: the
application sends them as headers."
  (check-type refusal refusal)
  (make-problem catalog (refusal-%code refusal) request-id
                :issues (refusal-%issues refusal)
                :members (refusal-%members refusal)))

;;; The functions of the application and of the service

(defstruct (application-stages (:constructor %make-application-stages
                                   (%admit %transport %authenticate %rate-limit))
                               (:copier nil)
                               (:predicate application-stages?))
  "The application's stage functions, the same for every service. Immutable."
  (%admit nil :read-only t)
  (%transport nil :read-only t)
  (%authenticate nil :read-only t)
  (%rate-limit nil :read-only t))

(defun make-application-stages (&key admit transport authenticate rate-limit)
  "The APPLICATION-STAGES of four functions, each required. Each answers by
the stage protocol: (values :pass VALUE) to let the request go on, or
\(values :refuse REFUSAL) with a REFUSAL of MAKE-REFUSAL or OUTCOME-REFUSAL.

  ADMIT         stage A. Called with no argument. Its VALUE is not used.
                Whatever it counts, the application releases when the
                request ends, however it ends; this function is told
                nothing more.
  TRANSPORT     the first half of stage B (ADR 0014). Called with no
                argument. Its VALUE is what it learned of the connection that
                stage 1 and a budget need, such as the client address: any
                value, NIL included, which the library hands to AUTHENTICATE
                and to an operation's BUDGET-ADMISSION, to no other function,
                and looks at nowhere.
  AUTHENTICATE  stage 1. Called with the ROUTE, the REQUEST-HEAD and the VALUE
                of TRANSPORT. It makes the decisions that need only the principal and the
                request's head, in its own order. Its VALUE is the request
                context, which the later stages and the handler are given; it
                is not NIL, and for an operation that declares
                :TOKEN-REFUSED-WHEN it is a KONBINI.LIB.IDENTITY request
                context. Holding the context to the operation is part of it:
                the library offers OPERATION-ALLOWS? and does not call it. The
                rules of :TOKEN-REFUSED-WHEN are not: the library evaluates
                them after this function has passed. It may answer a third
                value, (values :pass CONTEXT PRIVATE): any value, which the
                library looks at nowhere and hands to the HANDLER of an
                operation whose stages ask for it (:PRIVATE-VALUE? of
                MAKE-OPERATION-STAGES), and to no other function. Which
                service may have it is the application's to decide: it answers
                NIL here for every other.
  RATE-LIMIT    stage 3. Called with the request context. Its VALUE is not
                used.

Signals a TYPE-ERROR when one is missing or is no function."
  (check-type admit function)
  (check-type transport function)
  (check-type authenticate function)
  (check-type rate-limit function)
  (%make-application-stages admit transport authenticate rate-limit))

(defstruct (operation-stages (:constructor %make-operation-stages
                                 (%fence-entry %validate %idempotency-gate %handler
                                  %budget-admission %budget-release %private-value?))
                             (:copier nil)
                             (:predicate operation-stages?))
  "A service's stage functions for one operation. Immutable."
  (%fence-entry nil :read-only t)
  (%validate nil :read-only t)
  (%idempotency-gate nil :read-only t)
  (%handler nil :read-only t)
  (%budget-admission nil :read-only t)
  (%budget-release nil :read-only t)
  (%private-value? nil :read-only t))

(defun make-operation-stages (&key fence-entry validate idempotency-gate handler
                                budget-admission budget-release private-value?)
  "The OPERATION-STAGES of one operation. HANDLER is required; the others
are a function or NIL, for a stage the operation does not have. All but
BUDGET-RELEASE and HANDLER answer by the stage protocol of
MAKE-APPLICATION-STAGES.

  FENCE-ENTRY       stage 2. Called with the request context and the
                    request. Its VALUE is not used. A service with no
                    fence gives NIL.
  VALIDATE          the service's half of stage 5. Called with the request
                    context, the request and the parsed body. The body is
                    a transport value of KONBINI.LIB.JSON, or NIL for an
                    operation that declares no body. Its VALUE is the
                    operation's input. With NIL the input is the parsed
                    body.
  IDEMPOTENCY-GATE  stage 6, for an operation whose manifest declares
                    :IDEMPOTENCY-KEY :ACCEPTED, and for no other. Called for a
                    request that carries a key, and for no other, with
                    (CONTEXT REQUEST INPUT OCTETS KEY). OCTETS is the body as
                    the client sent it, a (simple-array (unsigned-byte 8) (*))
                    that is empty for an operation that declares no body. It is
                    for the digest of the request and goes to no other function;
                    do not change it, and do not pass it on. KEY is the key, a
                    fresh string and an IDEMPOTENCY-KEY?: the one place a
                    service is given it, since the application withholds the
                    header from REQUEST. Never log it. The gate may also answer
                    (values :replay RESPONSE), for a stored response. Its VALUE
                    is any value but NIL, which the library hands to the
                    handler: what the operation's second look for the record,
                    inside its transaction, needs of the request.
  HANDLER           the service operation. Called with the request context,
                    the request and the input. It answers anything: its
                    first value is the result. It is called last and at
                    most once. With a budget it is given one argument more,
                    the ticket (below); for an operation that takes a key, what
                    the gate passed, or NIL for a request with no key, which is
                    done with no record (ADR 0003); and with
                    PRIVATE-VALUE? true the private value, always the last:
                    (CONTEXT REQUEST INPUT [TICKET] [GATE-VALUE] [PRIVATE]).
  PRIVATE-VALUE?    true when HANDLER takes what the authenticator passed
                    beside the context (see AUTHENTICATE of
                    MAKE-APPLICATION-STAGES). It is NIL when the authenticator
                    passed none, when the application withholds it from the
                    service, and for an operation without authentication.
  BUDGET-ADMISSION  the service's own budget (ADR 0014, \"Authentication
                    budget\"; ADR 0018, \"Unauthenticated mutating
                    operations\"), for an operation whose manifest declares
                    :BUDGET, and for no other. Called with the request
                    context, the request, the parsed body and the client
                    address, the VALUE of the application's TRANSPORT: at
                    :AFTER-PARSE right after the body is parsed and before
                    any other check of the request, at :AFTER-VALIDATION after
                    VALIDATE. It is the one function of an operation that is
                    given that address. Its VALUE is the ticket: any value, NIL
                    included, which the library looks at nowhere and hands to
                    the handler. The address is withheld from every handler, so
                    a ticket never holds it where the handler can read it nor reveals it
                    another way: an opaque number or function does not, and the
                    budget's key as a list does. Its refusal
                    is one of two: rate_limited with a RETRY-AFTER, or
                    malformed_request for a body that lacks what the budget is
                    keyed by, for which it counts nothing. A body that cannot
                    be parsed never reaches it. When it refuses, or signals, it
                    has reserved nothing: there is no ticket then, and
                    BUDGET-RELEASE is not called. It runs with interrupts
                    held off, so that nothing ends the thread between its
                    reservation and the release: it must not wait for long.
  BUDGET-RELEASE    given with BUDGET-ADMISSION and never alone. Called with
                    the ticket, once, when the request ends after its
                    admission without the handler being called: a later check
                    refused it, the gate replayed or refused, or a condition
                    unwound it. What the admission reserved is given back
                    here. Once the handler is called the ticket is the
                    handler's to settle, however it ends, on an error of its own
                    too, and this function is not called. Its answer is not
                    used. A condition it signals is not handled here and takes
                    the place of the refusal: a unit that cannot be given back
                    is a fault of the service. An admission that reserves
                    nothing gives a function that does nothing.

The REQUEST is the one object that RUN-REQUEST-STAGES was given as its
:REQUEST, the application's own value for this request, passed on as it is.
An operation's functions get everything of the request from it: the If-Match
value that the operation compares in its transaction, the query, the path
parameters. Only the octets of the body and the idempotency key are not in it: the
gate is given both.

For an operation that declares no authentication the request context given
to VALIDATE, IDEMPOTENCY-GATE and HANDLER is NIL, and FENCE-ENTRY is not
called. Signals a TYPE-ERROR when HANDLER is missing, one given is no
function, or one of the two of the budget is given without the other."
  (check-type fence-entry (or null function))
  (check-type validate (or null function))
  (check-type idempotency-gate (or null function))
  (check-type handler function)
  (check-type budget-admission (or null function))
  (if budget-admission
      (check-type budget-release function)
      (check-type budget-release null))
  (%make-operation-stages fence-entry validate idempotency-gate handler
                          budget-admission budget-release (and private-value? t)))

(defun operation-stages-private-value? (stages)
  "True when the handler of STAGES, an OPERATION-STAGES, asks for the private value of
the authenticator (:PRIVATE-VALUE? of MAKE-OPERATION-STAGES)."
  (check-type stages operation-stages)
  (operation-stages-%private-value? stages))

(defun operation-stages-fault (operation stages)
  "How STAGES, an OPERATION-STAGES, differs from what OPERATION declares, or NIL when
it does not. The first that holds of:

  :BUDGET-MISMATCH   it has the functions of a budget and OPERATION declares none,
                     or the other way round
  :KEY-WITHOUT-GATE  OPERATION declares :IDEMPOTENCY-KEY :ACCEPTED and it has no
                     IDEMPOTENCY-GATE: a key would be taken and not honoured
  :GATE-WITHOUT-KEY  it has an IDEMPOTENCY-GATE and OPERATION declares no key: the
                     gate would never be called

Signals a TYPE-ERROR for any other argument."
  (check-type operation operation)
  (check-type stages operation-stages)
  (let ((key? (eq :accepted (operation-idempotency-key operation)))
        (gate? (and (operation-stages-%idempotency-gate stages) t)))
    (cond ((not (eq (eq :none (operation-budget operation))
                    (null (operation-stages-%budget-admission stages))))
           :budget-mismatch)
          ((and key? (not gate?)) :key-without-gate)
          ((and gate? (not key?)) :gate-without-key)
          (t nil))))

(defun operation-stages-fit? (operation stages)
  "T when OPERATION-STAGES-FAULT finds nothing, else NIL: RUN-REQUEST-STAGES takes no
stages that do not fit. Signals as OPERATION-STAGES-FAULT does."
  (null (operation-stages-fault operation stages)))

;;; The body

(deftype %octets ()
  '(simple-array (unsigned-byte 8) (*)))

(defun %no-octets ()
  "A fresh empty octet vector."
  (make-array 0 :element-type '(unsigned-byte 8)))

(defun %join-chunks (chunks total)
  "A fresh octet vector of TOTAL octets, the concatenation of CHUNKS, a list of
octet vectors in reverse order whose lengths add up to TOTAL. Copies each
chunk once."
  (let ((octets (make-array total :element-type '(unsigned-byte 8))))
    (labels ((fill-from (rest end)
               (unless (endp rest)
                 (let ((start (- end (length (first rest)))))
                   (replace octets (first rest) :start1 start)
                   (fill-from (rest rest) start)))))
      (fill-from chunks total))
    octets))

(defun read-body-within (read-chunk limit)
  "The body of a request, read under LIMIT, a non-negative integer of
octets. READ-CHUNK is a function of no argument that answers the next octets
of the body, a (simple-array (unsigned-byte 8) (*)) that may be empty, or NIL
at the end.

Answers (values OCTETS :complete), OCTETS a fresh
\(simple-array (unsigned-byte 8) (*)) of the whole body, when the body ends
within LIMIT; and (values NIL :too-large) as soon as the octets read pass
LIMIT. READ-CHUNK is then not called again: no more than one chunk past the
limit is ever read, and nothing is kept of what was.

Each chunk is copied as it is taken, so READ-CHUNK may refill and answer one
vector again. The memory held is at most about twice LIMIT plus one chunk:
the copies and the joined body.

Signals a TYPE-ERROR when READ-CHUNK is no function or LIMIT no non-negative
integer, and STAGE-PROTOCOL-VIOLATED, of stage :BODY, when READ-CHUNK answers
anything else."
  (check-type read-chunk function)
  (check-type limit (integer 0))
  (labels ((next (chunks total)
             (let ((chunk (funcall read-chunk)))
               (cond ((null chunk)
                      (values (%join-chunks chunks total) :complete))
                     ((not (typep chunk '%octets))
                      (error 'stage-protocol-violated :stage :body))
                     (t
                      (let ((total (+ total (length chunk))))
                        (if (> total limit)
                            (values nil :too-large)
                            (next (if (zerop (length chunk)) chunks (cons (copy-seq chunk) chunks))
                                  total))))))))
    (next '() 0)))

;;; Reading the three headers

(defun %white-space? (char)
  (or (char= char #\Space) (char= char #\Tab)))

(defun %trim (text)
  "TEXT without the spaces and tabs at either end."
  (string-trim '(#\Space #\Tab) text))

(defun %blank? (text)
  "True when TEXT is NIL, empty, or only spaces and tabs."
  (or (null text) (every #'%white-space? text)))

(defun %split (text separator)
  "A fresh list of the parts of TEXT between the characters SEPARATOR; one
part, TEXT, when it has none."
  (labels ((walk (start parts)
             (let ((end (position separator text :start start)))
               (if end
                   (walk (1+ end) (cons (subseq text start end) parts))
                   (nreverse (cons (subseq text start) parts))))))
    (walk 0 '())))

(defun %ascii-equal? (left right)
  "True when the strings LEFT and RIGHT are equal when the ASCII letters A to Z
are taken as a to z. Any other character is itself."
  (flet ((fold (char)
           (if (char<= #\A char #\Z)
               (code-char (+ (char-code char) 32))
               char)))
    (and (= (length left) (length right))
         (every (lambda (one other) (char= (fold one) (fold other))) left right))))

(defun %parameter (text)
  "The parameter that TEXT, the part of a header after a semicolon, spells:
two values, its name and its value, each without the spaces and tabs around
it, or NIL when TEXT has no equals sign."
  (let ((equals (position #\= text)))
    (if equals
        (values (%trim (subseq text 0 equals)) (%trim (subseq text (1+ equals))))
        nil)))

(defun %utf-8-charset? (value)
  "True when VALUE, the value of a charset parameter, is utf-8 in any case,
or utf-8 in any case between a pair of double quotes. No white space is
allowed inside the quotes."
  (let ((end (length value)))
    (or (%ascii-equal? value "utf-8")
        (and (>= end 2)
             (char= #\" (char value 0))
             (char= #\" (char value (1- end)))
             (%ascii-equal? (subseq value 1 (1- end)) "utf-8")))))

(defun %charset-utf-8-parameter? (text)
  "True when TEXT, the part of a Content-Type after a semicolon, is the
parameter charset=utf-8: the whole name charset in any case, the equals sign
with no white space on either side, and the value of %UTF-8-CHARSET?. White
space around the whole of TEXT is allowed."
  (let* ((text (%trim text))
         (equals (position #\= text)))
    (and equals
         (%ascii-equal? (subseq text 0 equals) "charset")
         (%utf-8-charset? (subseq text (1+ equals))))))

(defun %media-type? (content-type body)
  "True when CONTENT-TYPE, a string or NIL, is the media type of BODY, :JSON or
:MERGE-PATCH, by the rule of RUN-REQUEST-STAGES."
  (and content-type
       (let ((parts (%split content-type #\;)))
         (and (%ascii-equal? (%trim (first parts))
                             (ecase body
                               (:json "application/json")
                               (:merge-patch "application/merge-patch+json")))
              (or (endp (rest parts))
                  (and (endp (cddr parts))
                       (%charset-utf-8-parameter? (second parts))))))))

(defun %positive-weight? (text)
  "True when TEXT, the value of a q parameter, is one or more ASCII digits 0 to
9 with at most one point, and at least one digit 1 to 9."
  (let ((point (position #\. text)))
    (and (plusp (length text))
         (or (null point) (not (position #\. text :start (1+ point))))
         (every (lambda (char) (or (char<= #\0 char #\9) (char= char #\.))) text)
         (find-if (lambda (char) (char<= #\1 char #\9)) text)
         t)))

(defun %parameters-positive? (parameters)
  "True when PARAMETERS, the texts after the first semicolon of one element of
an Accept header, give no q, or give a first q whose weight is positive. The
name q is compared without regard to case."
  (let ((weight (find-if (lambda (part)
                           (let ((name (%parameter part)))
                             (and name (%ascii-equal? name "q"))))
                         parameters)))
    (or (null weight)
        (%positive-weight? (nth-value 1 (%parameter weight))))))

(defun %accept-admits? (accept)
  "True when ACCEPT, a string or NIL, admits application/json by the rule of
RUN-REQUEST-STAGES."
  (let ((elements (remove-if #'%blank? (%split (or accept "") #\,))))
    (or (endp elements)
        (let ((ranges (mapcar (lambda (element)
                                (let ((parts (%split element #\;)))
                                  (cons (%trim (first parts))
                                        (%parameters-positive? (rest parts)))))
                              elements)))
          (labels ((decide (names)
                     (if (endp names)
                         nil
                         (let ((deciding (remove-if-not
                                          (lambda (range)
                                            (%ascii-equal? (car range) (first names)))
                                          ranges)))
                           (if deciding
                               (and (some #'cdr deciding) t)
                               (decide (rest names)))))))
            (decide '("application/json" "application/*" "*/*")))))))

(defun %stamp-refusal (refusal stage)
  "A fresh REFUSAL like REFUSAL, with STAGE; REFUSAL is not changed."
  (%make-refusal (copy-seq (refusal-%code refusal)) (copy-list (refusal-%issues refusal))
                 (refusal-%retry-after refusal) (copy-list (refusal-%allow refusal))
                 (refusal-%members refusal) stage))

;;; The request's own parts of stage 5

(defconstant +unknown-parameter-issue-limit+ 16
  "The most issues for unknown query names that stage 5 reports, so that a
request of many names is not answered with a Problem of their size. No record
sets the number.")

(defun %request-member (request key)
  "The value of KEY in REQUEST, the application's value for a request, when it is
a property list; else NIL, since any other object holds none."
  (and (%proper-list? request)
       (evenp (length request))
       (getf request key)))

(defun %request-query (request)
  "The :QUERY of REQUEST: its (NAME . VALUE) strings, or none."
  (%request-member request :query))

(defun %query-issues (request operation)
  "The issues of UNKNOWN-PARAMETER-ISSUES for the query of REQUEST and the names
OPERATION declares: the first +UNKNOWN-PARAMETER-ISSUE-LIMIT+ of them."
  (let ((issues (unknown-parameter-issues (%request-query request)
                                          (operation-query operation))))
    (subseq issues 0 (min +unknown-parameter-issue-limit+ (length issues)))))

(defun %patch-issues (body parsed)
  "The validation issues of PARSED, the parsed body of an operation that
declares the body BODY: one when BODY is :MERGE-PATCH and PARSED is no JSON
object (ADR 0003, \"Merge Patch\": the patch is an object)."
  (if (and (eq body :merge-patch) (not (json-object? parsed)))
      (list (make-validation-issue :body "not_an_object" "The patch must be a JSON object."))
      '()))

;;; The form of the idempotency key, in stage 5

(defun %key-issues (key)
  "The validation issues of KEY, the Idempotency-Key of a request whose operation
takes one, or NIL for none: one issue when it is there and is no IDEMPOTENCY-KEY?.
The issue says what a key is and nothing of KEY."
  (if (or (null key) (idempotency-key? key))
      '()
      (list (make-validation-issue
             :header "invalid_idempotency_key"
             "An idempotency key is 1 to 128 visible ASCII characters, with no space."
             :parameter "Idempotency-Key"))))

(defun %with-more-issues (refusal issues)
  "A fresh REFUSAL like REFUSAL, with ISSUES after its own."
  (%make-refusal (refusal-%code refusal) (append (refusal-%issues refusal) issues)
                 (refusal-%retry-after refusal) (refusal-%allow refusal)
                 (refusal-%members refusal) (refusal-%stage refusal)))

(defun %validate-with-key (validate key-issues context request parsed)
  "What VALIDATE, a service's function of stage 5, answers for a request whose key has
KEY-ISSUES: a validation_error gets them after its own issues, and a pass becomes a
validation_error of them alone. A refusal of another code is answered as it is, and so
is an answer outside the protocol, which the caller judges."
  (multiple-value-bind (kind value) (funcall validate context request parsed)
    (cond ((endp key-issues) (values kind value))
          ((eq kind :pass)
           (values :refuse (make-refusal "validation_error" :issues key-issues)))
          ((and (eq kind :refuse) (refusal? value)
                (string= "validation_error" (refusal-%code value)))
           (values :refuse (%with-more-issues value key-issues)))
          (t (values kind value)))))

;;; The rules of :TOKEN-REFUSED-WHEN, in stage 1

(defun %path-parameter (request name)
  "The value of the path parameter NAME in REQUEST, the application's value for a
request, or NIL when its :PATH-PARAMETERS are no alist that gives NAME a
string."
  (let ((parameters (%request-member request :path-parameters)))
    (and (%proper-list? parameters)
         (every #'consp parameters)
         (let ((value (cdr (assoc name parameters :test #'equal))))
           (and (stringp value) value)))))

(defun %subject-parameters-given? (operation request)
  "True when REQUEST holds each path parameter that a rule of OPERATION compares
with the caller's subject."
  (every (lambda (rule)
           (every (lambda (clause)
                    (or (%member-clause? clause)
                        (%path-parameter request (second clause))))
                  rule))
         (%operation-%token-rules operation)))

(defun %member-clause-holds? (clause body)
  "True when CLAUSE, one that names a member, holds of BODY, a transport value. A
value that is no object has no member."
  (and (json-object? body)
       (destructuring-bind (kind name &optional value) clause
         (multiple-value-bind (member present?) (json-object-get body name)
           (flet ((value? (item) (and (stringp item) (string= item value))))
             (ecase kind
               (:member-present present?)
               (:member-contains (and (json-array? member) (some #'value? member)))
               (:member-equals (value? member))))))))

(defun %token-verdict (rules subject request read-body)
  "Two values: whether a rule of RULES refuses REQUEST for SUBJECT, a subject
identifier; and a list of the parsed body when it was read, else the empty list.
READ-BODY, a function of no argument that answers the parsed body, is called at
most once, and only when the path clauses alone do not decide: not when a rule
of path clauses alone holds, nor when no rule is left whose path clauses hold.
The subject is compared without regard to the case of the ASCII letters: an
identifier is lowercase, and one spelled otherwise is still the caller's."
  (flet ((own? (clause)
           (%ascii-equal? subject (%path-parameter request (second clause)))))
    (let ((open (mapcar (lambda (rule) (remove-if-not #'%member-clause? rule))
                        (remove-if-not (lambda (rule)
                                         (every #'own? (remove-if #'%member-clause? rule)))
                                       rules))))
      (cond ((endp open) (values nil '()))
            ((some #'endp open) (values t '()))
            (t (let ((body (funcall read-body)))
                 (values (some (lambda (clauses)
                                 (every (lambda (clause) (%member-clause-holds? clause body))
                                        clauses))
                               open)
                         (list body))))))))

;;; The service's budget

(defun %budget-refusal? (refusal)
  "True when REFUSAL is one a budget may answer: rate_limited that says how long
to wait (ADR 0003, \"Client and server errors\"; ADR 0014), or malformed_request."
  (or (string= "malformed_request" (refusal-%code refusal))
      (and (string= "rate_limited" (refusal-%code refusal))
           (refusal-%retry-after refusal)
           t)))

;;; The stages

(defun run-request-stages (application-stages head answer
                           &key route allow request operation-stages
                             max-body-bytes read-chunk)
  "Take one request through the stages, in the order of +REQUEST-STAGES+, and
end by calling the service operation. Answers one of:

  (values :handled RESULT)     every stage passed; RESULT is the first value
                               of the handler
  (values :replayed RESPONSE)  the idempotency gate answered a stored response
  (values :refused REFUSAL)    a stage refused; REFUSAL-STAGE names it

After a refusal or a replay no later stage function is called, but the
BUDGET-RELEASE of an operation whose budget had admitted the request. The body
is read at most once, and only in stage :BODY, so that a request refused earlier
has had none of its body read, with one exception: stage :AUTHENTICATION reads it
when a rule of the operation's :TOKEN-REFUSED-WHEN needs it.

APPLICATION-STAGES is an APPLICATION-STAGES and HEAD a REQUEST-HEAD. ANSWER
is the first value of FIND-ROUTE. For :FOUND, ROUTE is the ROUTE, REQUEST the
application's own value for this request (it holds the path parameters, the
query and the headers; any object, NIL included. The library reads two things
of it, the :QUERY and the :PATH-PARAMETERS of a property list, (NAME . VALUE)
strings, and never prints it; for an operation with an :OWN-SUBJECT clause it
must hold the parameter the clause names) and OPERATION-STAGES the
OPERATION-STAGES of its operation, which must fit it (OPERATION-STAGES-FIT?).
REQUEST is handed as it is to the functions of the service
that take it: FENCE-ENTRY, VALIDATE, BUDGET-ADMISSION, IDEMPOTENCY-GATE and
HANDLER. For
:METHOD-NOT-ALLOWED, ALLOW is the list of methods: a non-empty proper list of
distinct members of +ROUTE-METHODS+; the refusal holds a copy. MAX-BODY-BYTES
is the body limit of the request, a non-negative integer, required for
:FOUND, whatever the operation declares. READ-CHUNK is as READ-BODY-WITHIN
takes it, required for an operation that declares a body.

The stages, each skipped when the operation does not have it:

  :admission       ADMIT.
  :transport       TRANSPORT.
  :routing         for :NOT-FOUND, refuses with not_found; for
                   :METHOD-NOT-ALLOWED, with method_not_allowed and ALLOW.
  :framing         from HEAD alone, in this order:
                   - payload_too_large when the declared length is over
                     MAX-BODY-BYTES, for every operation. The body of an
                     operation that declares none is never read here,
                     whatever its length: discarding it is the
                     application's.
                   - unsupported_media_type when the operation declares a
                     body and the Content-Type is absent or is not its media
                     type, whatever the declared length (a length of 0
                     changes nothing): application/json for :JSON and
                     application/merge-patch+json for :MERGE-PATCH, compared
                     without regard to case (of the ASCII letters only),
                     with white space allowed around it. One parameter is
                     allowed, charset=utf-8: the name is the whole word
                     charset, in any case; there is no white space around
                     the equals sign; the value is utf-8 in any case, or the
                     same between a pair of double quotes with no white
                     space inside them. Any other parameter, a second one,
                     or another charset is refused (ADR 0003, \"JSON\").
                   - not_acceptable when the operation's kind is :NORMAL or
                     :ADMINISTRATION and the Accept header is present and
                     does not admit application/json, by the precedence of
                     RFC 9110. The header is split at commas; an element
                     that is empty or all white space is ignored, so a
                     header of only such elements admits everything, like
                     an empty header. Each other element has a media range
                     (before the first semicolon, without the white space
                     around it, compared without regard to case) and a
                     weight: the value of its q parameter (the name q
                     compared without regard to case; when q is given more
                     than once, the first decides, whichever parameter it
                     is among the others), or 1 when there is none. A
                     weight is positive when it is one or more ASCII
                     digits 0 to 9 with at most one point and at least one
                     digit 1 to 9; anything else is not positive. The most
                     specific range that matches decides: application/json
                     if any element has it, else application/*, else */*;
                     with none of them the request is not acceptable. When
                     several elements have the deciding range, the request
                     is acceptable when any of them has a positive weight.
                     So \"application/json;q=0, */*\" is not acceptable and
                     \"*/*;q=0, application/json\" is. An operation of kind
                     :NON-JSON is not judged here.
  :authentication  AUTHENTICATE, given what TRANSPORT passed, for an
                   operation that declares authentication :REQUIRED. Then,
                   for an operation that declares :TOKEN-REFUSED-WHEN and a
                   principal of any kind but :SESSION, its rules (ADR 0018,
                   \"Request-only authorization\"): forbidden when one refuses
                   the request. The rules that need the path alone are looked
                   at first. Only when one is left that names a member of the
                   body is the body read and parsed here, as stage :BODY
                   describes: payload_too_large or malformed_request then, of
                   this stage. No other fault of the body is looked for.
  :fence-entry     FENCE-ENTRY, when the operation has one and is
                   authenticated.
  :rate-limit      RATE-LIMIT, for an authenticated operation.
  :validator       precondition_required when the operation declares its
                   validator :REQUIRED and If-Match is absent, empty or all
                   white space. Its value is not looked at: comparing it is
                   the operation's, in its transaction.
  :body            for an operation that declares a body, unless stage
                   :AUTHENTICATION has read it, whose value is then used:
                   READ-BODY-WITHIN
                   under MAX-BODY-BYTES, payload_too_large when it passes
                   the limit; then PARSE-JSON, malformed_request when it
                   refuses the octets. Then BUDGET-ADMISSION, for a budget
                   :AFTER-PARSE. Then, for every operation,
                   validation_error with an issue for each query name the
                   operation does not declare (OPERATION-QUERY,
                   UNKNOWN-PARAMETER-ISSUES), for the first 16 such names at
                   most, and, for a :MERGE-PATCH body
                   that is no object, an issue of the body. Then VALIDATE,
                   with a body of NIL for an operation that declares none.
                   For an operation that takes an idempotency key, a request
                   whose Idempotency-Key is no key (it is empty, over 128
                   characters, or has one outside 0x21 to 0x7E) is refused with
                   validation_error: one issue of that header, after the issues
                   above or VALIDATE's, in the same refusal. The issue does not
                   show the value. An operation that takes no key ignores the
                   header, whatever it holds.
                   Then BUDGET-ADMISSION, for a budget :AFTER-VALIDATION.
  :idempotency     IDEMPOTENCY-GATE, when the operation takes an idempotency
                   key and the request carries one. It is given the octets of
                   the body, whichever stage read them; for any other request
                   they are dropped once they are parsed. A request without a
                   key goes on to the handler, which is given NIL in the place
                   of what the gate passes.

A refusal a stage function made is returned as a fresh REFUSAL with its
stage set to the stage that returned it now, whatever stage it carried; the
function's own is not changed.

Signals a TYPE-ERROR for an argument that is not as described, before any
stage function is called (the report of a TYPE-ERROR prints the offending
argument: never show or log it); and STAGE-PROTOCOL-VIOLATED, naming the stage, when
a stage function answers neither (values :pass VALUE) nor
\(values :refuse REFUSAL) (nor, for the gate, (values :replay RESPONSE)),
when AUTHENTICATE passes a context of NIL, when IDEMPOTENCY-GATE passes NIL, or
when BUDGET-ADMISSION refuses with
another refusal than MAKE-OPERATION-STAGES names. A condition a stage function
or the handler signals is not handled here."
  (check-type application-stages application-stages)
  (check-type head request-head)
  (check-type answer (member :found :not-found :method-not-allowed))
  (when (eq answer :found)
    (check-type route route)
    (check-type operation-stages operation-stages)
    (check-type max-body-bytes (integer 0))
    (check-type read-chunk (or null function))
    (when (and (not (eq :none (operation-body (route-operation route))))
               (null read-chunk))
      (error 'type-error :datum read-chunk :expected-type 'function))
    (unless (operation-stages-fit? (route-operation route) operation-stages)
      (error 'type-error :datum operation-stages :expected-type 'operation-stages))
    ;; the report of a TYPE-ERROR prints its datum: not the request
    (unless (%subject-parameters-given? (route-operation route) request)
      (error 'type-error :datum nil :expected-type 'list)))
  (when (eq answer :method-not-allowed)
    (check-type allow (satisfies %allow-set?)))
  (block run
    (flet ((run-stage (stage function &rest arguments)
             ;; the value a stage passes, and as a second value what it passes
             ;; beside it; a refusal or a replay ends the run
             (multiple-value-bind (kind value beside) (apply function arguments)
               (flet ((violated ()
                        (error 'stage-protocol-violated :stage stage)))
                 (case kind
                   (:pass (values value beside))
                   (:refuse (if (refusal? value)
                                (return-from run (values :refused (%stamp-refusal value stage)))
                                (violated)))
                   (:replay (if (eq stage :idempotency)
                                (return-from run (values :replayed value))
                                (violated)))
                   (t (violated))))))
           (refuse (stage code &key allow issues)
             (return-from run
               (values :refused (%make-refusal code issues nil allow '() stage)))))
      (run-stage :admission (application-stages-%admit application-stages))
      (let ((connection (run-stage :transport
                                   (application-stages-%transport application-stages))))
        (ecase answer
          (:found nil)
          (:not-found (refuse :routing (route-answer-problem-code answer)))
          (:method-not-allowed
           (refuse :routing (route-answer-problem-code answer) :allow (copy-list allow))))
        (let* ((operation (route-operation route))
               (body (operation-body operation))
               (body? (not (eq :none body)))
               (authenticated? (eq :required (operation-authentication operation)))
               (keyed? (eq :accepted (operation-idempotency-key operation)))
               ;; NIL when there is none, and for an operation that takes none
               (key (and keyed? (%head-%idempotency-key head)))
               ;; the body as it was sent, kept for the gate alone
               (sent (%no-octets)))
          ;; framing: from the head alone
          (let ((length (%head-%content-length head)))
            (when (and length (> length max-body-bytes))
              (refuse :framing "payload_too_large")))
          (when (and body? (not (%media-type? (%head-%content-type head) body)))
            (refuse :framing "unsupported_media_type"))
          (when (and (member (operation-kind operation) '(:normal :administration))
                     (not (%accept-admits? (%head-%accept head))))
            (refuse :framing "not_acceptable"))
          (labels
              ((read-body! (stage)
                 ;; the parsed body; a refusal is of STAGE
                 (multiple-value-bind (octets status)
                     (read-body-within read-chunk max-body-bytes)
                   (when (eq status :too-large)
                     (refuse stage "payload_too_large"))
                   (when key
                     (setf sent octets))
                   (multiple-value-bind (value parsed?)
                       (handler-case (values (parse-json octets) t)
                         (json-malformed () (values nil nil)))
                     (unless parsed?
                       (refuse stage "malformed_request"))
                     value)))
               (judge-token! (context)
                 ;; a list of the parsed body when a rule had it read
                 (let ((rules (%operation-%token-rules operation)))
                   (if (or (endp rules) (eq :session (context-principal-kind context)))
                       '()
                       (multiple-value-bind (refused? read)
                           (%token-verdict rules (context-subject-id context) request
                                           (lambda () (read-body! :authentication)))
                         (when refused?
                           (refuse :authentication "forbidden"))
                         read))))
               (validated (context parsed)
                 ;; the input of the operation
                 (let ((issues (append (%query-issues request operation)
                                       (%patch-issues body parsed)))
                       (key-issues (%key-issues key)))
                   (when issues
                     (refuse :body "validation_error" :issues (append issues key-issues)))
                   (run-stage :body #'%validate-with-key
                              (or (operation-stages-%validate operation-stages)
                                  (lambda (context request parsed)
                                    (declare (ignore context request))
                                    (values :pass parsed)))
                              key-issues context request parsed)))
               (gate-value (context input)
                 ;; what the gate passes, or NIL for a request with no key
                 (and key
                      (or (run-stage :idempotency
                                     (operation-stages-%idempotency-gate operation-stages)
                                     context request input sent (copy-seq key))
                          (error 'stage-protocol-violated :stage :idempotency))))
               (admission (context parsed)
                 (multiple-value-bind (kind value)
                     (funcall (operation-stages-%budget-admission operation-stages)
                              context request parsed connection)
                   (when (and (eq kind :refuse) (refusal? value) (not (%budget-refusal? value)))
                     (error 'stage-protocol-violated :stage :body))
                   (values kind value)))
               (call-admitted (context parsed function)
                 ;; FUNCTION is given the ticket and a function to call when the
                 ;; ticket becomes the handler's
                 (let ((handed? nil))
                   ;; No interrupt, such as the end of this thread, comes between what the
                   ;; admission reserves and the cleanup that gives it back.
                   (sb-sys:without-interrupts
                     (let ((ticket (run-stage :body #'admission context parsed)))
                       (unwind-protect
                            (sb-sys:with-local-interrupts
                              (funcall function ticket (lambda () (setf handed? t))))
                         (unless handed?
                           (funcall (operation-stages-%budget-release operation-stages)
                                    ticket)))))))
               (finish (context private input hand-over! &rest ticket)
                 (let ((passed (and keyed? (list (gate-value context input)))))
                   (funcall hand-over!)
                   (values :handled
                           (apply (operation-stages-%handler operation-stages)
                                  context request input
                                  (append ticket passed
                                          (and (operation-stages-%private-value? operation-stages)
                                               (list private))))))))
            (multiple-value-bind (context private)
                (if authenticated?
                    (run-stage :authentication
                               (application-stages-%authenticate application-stages)
                               route head connection)
                    (values nil nil))
              (when (and authenticated? (null context))
                (error 'stage-protocol-violated :stage :authentication))
              (let ((early (and authenticated? (judge-token! context))))
                (when (and authenticated? (operation-stages-%fence-entry operation-stages))
                  (run-stage :fence-entry (operation-stages-%fence-entry operation-stages)
                             context request))
                (when authenticated?
                  (run-stage :rate-limit (application-stages-%rate-limit application-stages)
                             context))
                (when (and (eq :required (operation-validator operation))
                           (%blank? (%head-%if-match head)))
                  (refuse :validator "precondition_required"))
                (let ((parsed (cond (early (first early))
                                    (body? (read-body! :body))
                                    (t nil))))
                  (ecase (operation-budget operation)
                    (:none (finish context private (validated context parsed) (constantly nil)))
                    (:after-parse
                     (call-admitted context parsed
                                    (lambda (ticket hand-over!)
                                      (finish context private (validated context parsed)
                                              hand-over! ticket))))
                    (:after-validation
                     (let ((input (validated context parsed)))
                       (call-admitted context parsed
                                      (lambda (ticket hand-over!)
                                        (finish context private input hand-over!
                                                ticket)))))))))))))))
