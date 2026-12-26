(in-package #:konbini.lib.http)

;;;; Problem Details (ADR 0003, "Error representation"; RFC 9457) and the
;;;; shared outcome names (ADR 0018, "Request stages in konbini.lib.http").
;;;;
;;;; The library holds the shape of a Problem, the check of a catalog and the
;;;; five outcome names. The catalog itself is the application's: it is plain
;;;; data, read once before the listener starts (decision 11 of the Phase 2
;;;; plan).
;;;;
;;;; One rule holds for everything made here: a PROBLEM that exists can be
;;;; written. WRITE-JSON never refuses (problem-json p). So every text is
;;;; checked when the value is made, and a text WRITE-JSON would refuse (one
;;;; with a NUL or a surrogate code point) is a PROBLEM-INVALID, never a
;;;; response that fails halfway.

(alexandria:define-constant +problem-type-prefix+ "urn:kcs:konbini:problem:"
  :test #'string=
  :documentation "What every problem type starts with. The rest is the
problem's code with each underscore written as a hyphen.")

(alexandria:define-constant +request-instance-prefix+ "urn:kcs:konbini:request:"
  :test #'string=
  :documentation "What a Problem's instance starts with. The rest is the
request identifier.")

(alexandria:define-constant +problem-media-type+ "application/problem+json"
  :test #'string=
  :documentation "The media type of every response body that is a Problem.")

(alexandria:define-constant +required-problems+
    '(("malformed_request" . 400)
      ("unauthorized" . 401)
      ("not_found" . 404)
      ("method_not_allowed" . 405)
      ("not_acceptable" . 406)
      ("idempotency_key_reused" . 409)
      ("precondition_failed" . 412)
      ("payload_too_large" . 413)
      ("unsupported_media_type" . 415)
      ("validation_error" . 422)
      ("invalid_cursor" . 422)
      ("precondition_required" . 428)
      ("internal_error" . 500))
  :test #'equal
  :documentation "The problems this library itself answers with, each as
\(code . status): the four shared outcomes that have a Problem (ADR 0018),
the two refusals of FIND-ROUTE, the refusal READ-PAGE-REQUEST makes
\(invalid_cursor), the five refusals RUN-REQUEST-STAGES makes
itself (malformed_request, not_acceptable, payload_too_large,
unsupported_media_type and precondition_required) and the generic 500. A
catalog that lacks one, or gives one another status, is refused. In
ascending order of status, and for one status in the order the codes are
listed above. A code the application answers with itself is not here: the
application checks its own before the listener starts.")

(alexandria:define-constant +issue-locations+ '(:body :path :query :header)
  :test #'equal
  :documentation "Where a validation issue can be, in the order issues are
sorted by.")

(alexandria:define-constant +shared-outcomes+
    '(:subject-deleted :validation-failed :revision-precondition-failed
      :idempotency-key-reused :unchanged)
  :test #'equal
  :documentation "The five shared outcome names of ADR 0018, in the order of
its table.")

;;; The catalog

(defstruct (catalog-entry (:constructor %make-catalog-entry
                              (%type %code %status %title %detail))
                          (:copier nil)
                          (:predicate catalog-entry?)
                          (:conc-name %entry-))
  "One documented problem type. Immutable. Made only by READ-PROBLEM-CATALOG."
  (%type "" :type string :read-only t)
  (%code "" :type string :read-only t)
  (%status 500 :type integer :read-only t)
  (%title "" :type string :read-only t)
  (%detail "" :type string :read-only t))

(defstruct (problem-catalog (:constructor %make-problem-catalog (%entries %by-code))
                            (:copier nil)
                            (:predicate problem-catalog?))
  "A checked catalog of problem types. Immutable. Made only by
READ-PROBLEM-CATALOG."
  (%entries '() :type list :read-only t)
  (%by-code nil :read-only t))

(defmethod print-object ((entry catalog-entry) stream)
  "Print the code, which is a snake_case name, and nothing else."
  (print-unreadable-object (entry stream)
    (format stream "CATALOG-ENTRY ~A" (%entry-%code entry))))

(defmethod print-object ((catalog problem-catalog) stream)
  "Print the count of entries."
  (print-unreadable-object (catalog stream)
    (format stream "PROBLEM-CATALOG of ~D" (hash-table-count (problem-catalog-%by-code catalog)))))

(defun entry-type (entry)
  "The type URN of ENTRY, a CATALOG-ENTRY: a fresh string."
  (check-type entry catalog-entry)
  (copy-seq (%entry-%type entry)))

(defun entry-code (entry)
  "The code of ENTRY, a CATALOG-ENTRY: a fresh string."
  (check-type entry catalog-entry)
  (copy-seq (%entry-%code entry)))

(defun entry-status (entry)
  "The HTTP status of ENTRY, a CATALOG-ENTRY: an integer from 400 to 599."
  (check-type entry catalog-entry)
  (%entry-%status entry))

(defun entry-title (entry)
  "The title of ENTRY, a CATALOG-ENTRY: a fresh string."
  (check-type entry catalog-entry)
  (copy-seq (%entry-%title entry)))

(defun entry-detail (entry)
  "The detail a Problem of ENTRY, a CATALOG-ENTRY, carries when its maker
gives none: a fresh string."
  (check-type entry catalog-entry)
  (copy-seq (%entry-%detail entry)))

(alexandria:define-constant +entry-keys+ '(:type :code :status :title :detail)
  :test #'equal
  :documentation "The five keys of a catalog entry.")

(defun %clean-text? (value)
  "True when VALUE is a non-empty string that WRITE-JSON accepts: no NUL and
no surrogate code point."
  (and (stringp value) (plusp (length value)) (json-value? value)))

(defun %entry-pairs (entry)
  "The alist (KEY . VALUE) of ENTRY when it is a proper list of ten items
that gives each of +ENTRY-KEYS+ once; NIL otherwise. Never signals."
  (and (%proper-list? entry)
       (labels ((walk (rest pairs)
                  (cond ((null rest) (and (= (length pairs) 5) pairs))
                        ((null (cdr rest)) nil)
                        ((not (member (car rest) +entry-keys+)) nil)
                        ((assoc (car rest) pairs) nil)
                        (t (walk (cddr rest) (acons (car rest) (cadr rest) pairs))))))
         (walk entry '()))))

(defun %check-catalog-entry (entry position)
  "The CATALOG-ENTRY of ENTRY, plain data, at POSITION; signals
CATALOG-INVALID for its first fault."
  (let ((pairs (%entry-pairs entry)))
    (flet ((fail (reason &optional code)
             (error 'catalog-invalid :reason reason :position position :code code)))
      (unless pairs
        (fail :entry-malformed))
      (let ((type (cdr (assoc :type pairs)))
            (code (cdr (assoc :code pairs)))
            (status (cdr (assoc :status pairs)))
            (title (cdr (assoc :title pairs)))
            (detail (cdr (assoc :detail pairs))))
        (unless (snake-case-name? code)
          (fail :bad-code))
        (unless (stringp type)
          (fail :bad-type code))
        (unless (string= type (concatenate 'string +problem-type-prefix+
                                           (substitute #\- #\_ code)))
          (fail :type-code-mismatch code))
        (unless (and (integerp status) (<= 400 status 599))
          (fail :bad-status code))
        (unless (%clean-text? title)
          (fail :bad-title code))
        (unless (%clean-text? detail)
          (fail :bad-detail code))
        (%make-catalog-entry (copy-seq type) (copy-seq code) status
                             (copy-seq title) (copy-seq detail))))))

(defun %check-catalog-entries (entries)
  "A fresh list of the CATALOG-ENTRYs of ENTRIES, a proper list, in order."
  (labels ((walk (rest position checked)
             (if (endp rest)
                 (nreverse checked)
                 (walk (cdr rest) (1+ position)
                       (cons (%check-catalog-entry (car rest) position) checked)))))
    (walk entries 0 '())))

(defun read-problem-catalog (entries)
  "The PROBLEM-CATALOG of ENTRIES, plain data: a proper list of entries, each
a property list of exactly these five keys, each once, in any order:

  :type     the string +PROBLEM-TYPE-PREFIX+ followed by the code with each
            underscore written as a hyphen
  :code     a string, a lowercase snake_case name by SNAKE-CASE-NAME?
  :status   an integer from 400 to 599
  :title    a string that is not empty and holds no NUL and no surrogate
  :detail   the same; the detail of a Problem whose maker gives none

Nothing of ENTRIES is kept: the catalog holds fresh strings, and a later
change to ENTRIES changes nothing here.

Signals CATALOG-INVALID. The entries are checked in order and each entry's
faults in the order below; the first fault found is the one signalled. Then
the faults across entries, in the order below.

  :not-a-list                 ENTRIES is not a proper list (position NIL)
  :entry-malformed            the entry is not a proper list of ten items
                              that gives each of the five keys once
  :bad-code                   the code is not a lowercase snake_case name
  :bad-type                   the type is not a string
  :type-code-mismatch         the type is a string, and not the one the code
                              gives: one type, one code (ADR 0003)
  :bad-status                 the status is not an integer from 400 to 599
  :bad-title                  the title is not a clean, non-empty string
  :bad-detail                 the detail is not a clean, non-empty string
  :duplicate-code             a later entry has the code of an earlier one;
                              position is the later entry's
  :missing-required           a code of +REQUIRED-PROBLEMS+ has no entry;
                              the first such in that constant's order
                              (position NIL)
  :required-status-mismatch   an entry of a code of +REQUIRED-PROBLEMS+ has
                              another status; the first such in that
                              constant's order; position is the entry's

The condition's code is the entry's code from :BAD-TYPE onwards and for the
three faults across entries, and NIL before."
  (unless (%proper-list? entries)
    (error 'catalog-invalid :reason :not-a-list :position nil :code nil))
  (let* ((checked (%check-catalog-entries entries))
         (by-code (make-hash-table :test 'equal))
         (positions (make-hash-table :test 'equal)))
    (labels ((index (rest position)
               (unless (endp rest)
                 (let ((code (%entry-%code (car rest))))
                   (when (nth-value 1 (gethash code by-code))
                     (error 'catalog-invalid :reason :duplicate-code
                                             :position position :code code))
                   (setf (gethash code by-code) (car rest)
                         (gethash code positions) position))
                 (index (cdr rest) (1+ position)))))
      (index checked 0))
    (let ((missing (find-if-not (lambda (required) (gethash (car required) by-code))
                                +required-problems+)))
      (when missing
        (error 'catalog-invalid :reason :missing-required :position nil
                                :code (car missing))))
    (let ((mismatch (find-if (lambda (required)
                               (/= (cdr required)
                                   (%entry-%status (gethash (car required) by-code))))
                             +required-problems+)))
      (when mismatch
        (error 'catalog-invalid :reason :required-status-mismatch
                                :position (gethash (car mismatch) positions)
                                :code (car mismatch))))
    (%make-problem-catalog checked by-code)))

(defun catalog-entries (catalog)
  "The entries of CATALOG, a PROBLEM-CATALOG, as a fresh list in the order
they were given."
  (check-type catalog problem-catalog)
  (copy-list (problem-catalog-%entries catalog)))

(defun find-catalog-entry (catalog code)
  "The CATALOG-ENTRY of CODE, a string, in CATALOG, a PROBLEM-CATALOG; NIL
when the catalog has none."
  (check-type catalog problem-catalog)
  (check-type code string)
  (values (gethash code (problem-catalog-%by-code catalog))))

;;; Validation issues

(defstruct (validation-issue (:constructor %make-validation-issue
                                 (%location %code %detail %pointer %parameter))
                             (:copier nil)
                             (:predicate validation-issue?)
                             (:conc-name %issue-))
  "One validation issue (ADR 0003, \"Validation issues\"). Immutable. Made
only by MAKE-VALIDATION-ISSUE."
  (%location :body :read-only t)
  (%code "" :type string :read-only t)
  (%detail "" :type string :read-only t)
  (%pointer nil :read-only t)
  (%parameter nil :read-only t))

(defmethod print-object ((issue validation-issue) stream)
  "Print the location, never a text: the code, the detail, the pointer and
the parameter can come from a request."
  (print-unreadable-object (issue stream)
    (format stream "VALIDATION-ISSUE ~A" (%issue-%location issue))))

(defun %json-pointer? (text)
  "True when TEXT, a string, is an RFC 6901 JSON Pointer that WRITE-JSON
accepts: empty, or a slash first and every tilde followed by 0 or 1."
  (and (json-value? text)
       (or (zerop (length text))
           (and (char= (char text 0) #\/)
                (labels ((scan (index)
                           (cond ((>= index (length text)) t)
                                 ((char/= (char text index) #\~) (scan (1+ index)))
                                 ((and (< (1+ index) (length text))
                                       (member (char text (1+ index)) '(#\0 #\1)))
                                  (scan (+ index 2)))
                                 (t nil))))
                  (scan 1))))))

(defun make-validation-issue (location code detail &key pointer parameter)
  "A VALIDATION-ISSUE. LOCATION is one of +ISSUE-LOCATIONS+; CODE a string,
the issue's stable code; DETAIL a string, its safe explanation.

  - A :BODY issue may give POINTER, an RFC 6901 JSON Pointer: the empty
    string, or a string that starts with a slash in which every tilde is
    followed by 0 or 1. It never gives PARAMETER. With no POINTER it is an
    issue of the whole document.
  - A :PATH, :QUERY or :HEADER issue gives PARAMETER, the public name of the
    parameter, and never POINTER.

Every string is copied. Signals a TYPE-ERROR (by CHECK-TYPE) when LOCATION
is no member of +ISSUE-LOCATIONS+, or CODE, DETAIL, POINTER or PARAMETER is
given and is no string; and PROBLEM-INVALID, with the first of these reasons
that holds:

  :bad-issue-code         CODE is not a lowercase snake_case name
  :bad-issue-detail       DETAIL is empty, or holds a NUL or a surrogate
  :pointer-outside-body   POINTER is given and LOCATION is not :BODY
  :parameter-in-body      PARAMETER is given and LOCATION is :BODY
  :parameter-missing      LOCATION is not :BODY and no PARAMETER is given
  :bad-pointer            POINTER is not a JSON Pointer, or holds a NUL or
                          a surrogate
  :bad-parameter          PARAMETER is empty, or holds a NUL or a surrogate

So a name or a pointer taken from a request is checked by the caller first:
a query parameter whose decoded name holds a NUL cannot be named in an issue
at all, and its caller refuses the request another way or names it otherwise.
The report of the TYPE-ERROR prints the offending argument: never show or
log it."
  (check-type location (member :body :path :query :header))
  (check-type code string)
  (check-type detail string)
  (check-type pointer (or null string))
  (check-type parameter (or null string))
  (flet ((refuse (reason)
           (error 'problem-invalid :reason reason)))
    (unless (snake-case-name? code)
      (refuse :bad-issue-code))
    (unless (%clean-text? detail)
      (refuse :bad-issue-detail))
    (when (and pointer (not (eq location :body)))
      (refuse :pointer-outside-body))
    (when (and parameter (eq location :body))
      (refuse :parameter-in-body))
    (when (and (not (eq location :body)) (null parameter))
      (refuse :parameter-missing))
    (when (and pointer (not (%json-pointer? pointer)))
      (refuse :bad-pointer))
    (when (and parameter (not (%clean-text? parameter)))
      (refuse :bad-parameter))
    (%make-validation-issue location (copy-seq code) (copy-seq detail)
                            (and pointer (copy-seq pointer))
                            (and parameter (copy-seq parameter)))))

(defun issue-location (issue)
  "The location of ISSUE, a VALIDATION-ISSUE: one of +ISSUE-LOCATIONS+."
  (check-type issue validation-issue)
  (%issue-%location issue))

(defun issue-code (issue)
  "The code of ISSUE, a VALIDATION-ISSUE: a fresh string."
  (check-type issue validation-issue)
  (copy-seq (%issue-%code issue)))

(defun issue-detail (issue)
  "The detail of ISSUE, a VALIDATION-ISSUE: a fresh string."
  (check-type issue validation-issue)
  (copy-seq (%issue-%detail issue)))

(defun issue-pointer (issue)
  "The JSON Pointer of ISSUE, a VALIDATION-ISSUE: a fresh string, or NIL
when it has none."
  (check-type issue validation-issue)
  (let ((pointer (%issue-%pointer issue)))
    (and pointer (copy-seq pointer))))

(defun issue-parameter (issue)
  "The parameter name of ISSUE, a VALIDATION-ISSUE: a fresh string, or NIL
when it has none."
  (check-type issue validation-issue)
  (let ((parameter (%issue-%parameter issue)))
    (and parameter (copy-seq parameter))))

;;; The Problem

(defstruct (problem (:constructor %make-problem
                        (%entry %detail %request-id %issues))
                    (:copier nil)
                    (:predicate problem?))
  "One Problem: an occurrence of a catalogued problem type in one request.
Immutable. Made only by MAKE-PROBLEM and the functions built on it."
  (%entry nil :read-only t)
  (%detail "" :type string :read-only t)
  (%request-id "" :type string :read-only t)
  (%issues '() :type list :read-only t))

(defmethod print-object ((problem problem) stream)
  "Print the code, never the detail, the request identifier or an issue."
  (print-unreadable-object (problem stream)
    (format stream "PROBLEM ~A" (%entry-%code (problem-%entry problem)))))

(defun %issue-list? (value)
  "True when VALUE is a proper list of VALIDATION-ISSUEs."
  (and (%proper-list? value) (every #'validation-issue? value)))

(defun %compare-text (left right)
  "-1, 0 or 1 as LEFT is before, equal to or after RIGHT by code point."
  (cond ((string< left right) -1)
        ((string< right left) 1)
        (t 0)))

(defun %compare-issues (left right)
  "-1, 0 or 1: the stated order of issues. By location rank; then by pointer
or parameter, an issue with neither first; then by code; then by detail."
  (let ((rank-left (position (%issue-%location left) +issue-locations+))
        (rank-right (position (%issue-%location right) +issue-locations+))
        (key-left (or (%issue-%pointer left) (%issue-%parameter left)))
        (key-right (or (%issue-%pointer right) (%issue-%parameter right))))
    (cond ((/= rank-left rank-right) (if (< rank-left rank-right) -1 1))
          ((and (null key-left) key-right) -1)
          ((and key-left (null key-right)) 1)
          (t (let ((by-key (if key-left (%compare-text key-left key-right) 0)))
               (if (zerop by-key)
                   (let ((by-code (%compare-text (%issue-%code left) (%issue-%code right))))
                     (if (zerop by-code)
                         (%compare-text (%issue-%detail left) (%issue-%detail right))
                         by-code))
                   by-key))))))

(defun %issue-before? (left right)
  "True when LEFT comes strictly before RIGHT in the order of issues."
  (minusp (%compare-issues left right)))

(defun make-problem (catalog code request-id &key detail issues)
  "The PROBLEM of the type CODE names in CATALOG, for the request REQUEST-ID.

  - CODE is a string, a code of CATALOG. The type, the title and the status
    are the catalog's.
  - REQUEST-ID is a string, a canonical UUIDv7 by UUIDV7?. The instance is
    +REQUEST-INSTANCE-PREFIX+ followed by it.
  - DETAIL is a string or NIL. With NIL the detail is the catalog entry's.
  - ISSUES is a proper list of VALIDATION-ISSUEs, in any order. The Problem
    holds them in the stated order: by location in the order of
    +ISSUE-LOCATIONS+; then by pointer or parameter, an issue with neither
    first and the others in ascending code-point order (STRING<); then by
    code, then by detail, both ascending. The order given changes nothing.

Signals a TYPE-ERROR (by CHECK-TYPE) when CATALOG is no PROBLEM-CATALOG,
CODE or REQUEST-ID no string, DETAIL neither a string nor NIL, or ISSUES no
proper list of VALIDATION-ISSUEs; and PROBLEM-INVALID, with the first of
these reasons that holds:

  :unknown-code      CATALOG has no entry of CODE
  :bad-request-id    REQUEST-ID is no canonical UUIDv7
  :bad-detail        DETAIL is empty, or holds a NUL or a surrogate

DETAIL is a sentence the caller wrote. It is never a condition's printed
form and never text of the request (ADR 0003, \"Information disclosure\").
The report of the TYPE-ERROR prints the offending argument: never show or
log it. A VALIDATION-ISSUE prints as its location only, so a refused ISSUES
list shows none of its texts; a circular one is refused and its report does
not end."
  (check-type catalog problem-catalog)
  (check-type code string)
  (check-type request-id string)
  (check-type detail (or null string))
  (check-type issues (satisfies %issue-list?))
  (let ((entry (find-catalog-entry catalog code)))
    (unless entry
      (error 'problem-invalid :reason :unknown-code))
    (unless (uuidv7? request-id)
      (error 'problem-invalid :reason :bad-request-id))
    (when (and detail (not (%clean-text? detail)))
      (error 'problem-invalid :reason :bad-detail))
    (%make-problem entry
                   (copy-seq (or detail (%entry-%detail entry)))
                   (copy-seq request-id)
                   (stable-sort (copy-list issues) #'%issue-before?))))

(defun problem-type (problem)
  "The type URN of PROBLEM: a fresh string."
  (check-type problem problem)
  (entry-type (problem-%entry problem)))

(defun problem-title (problem)
  "The title of PROBLEM: a fresh string."
  (check-type problem problem)
  (entry-title (problem-%entry problem)))

(defun problem-status (problem)
  "The HTTP status of PROBLEM: an integer from 400 to 599."
  (check-type problem problem)
  (entry-status (problem-%entry problem)))

(defun problem-detail (problem)
  "The detail of PROBLEM: a fresh string."
  (check-type problem problem)
  (copy-seq (problem-%detail problem)))

(defun problem-instance (problem)
  "The instance URN of PROBLEM: a fresh string."
  (check-type problem problem)
  (concatenate 'string +request-instance-prefix+ (problem-%request-id problem)))

(defun problem-code (problem)
  "The code of PROBLEM: a fresh string."
  (check-type problem problem)
  (entry-code (problem-%entry problem)))

(defun problem-request-id (problem)
  "The request identifier of PROBLEM: a fresh string."
  (check-type problem problem)
  (copy-seq (problem-%request-id problem)))

(defun problem-issues (problem)
  "The validation issues of PROBLEM, as a fresh list in the stated order of
MAKE-PROBLEM; the empty list when it has none."
  (check-type problem problem)
  (copy-list (problem-%issues problem)))

(defun %issue-json (issue)
  "The JSON-OBJECT of ISSUE, a VALIDATION-ISSUE."
  (json-object-from-alist
   (append
    (list (cons "location" (string-downcase (symbol-name (%issue-%location issue)))))
    (and (%issue-%pointer issue) (list (cons "pointer" (issue-pointer issue))))
    (and (%issue-%parameter issue) (list (cons "parameter" (issue-parameter issue))))
    (list (cons "code" (issue-code issue))
          (cons "detail" (issue-detail issue))))))

(defun problem-json (problem)
  "The body of PROBLEM as a transport value, a JSON-OBJECT that WRITE-JSON
never refuses. Its members, in this order (decision 11: the first seven are
always present):

  type, title, status, detail, instance, code, request_id

and then errors, only when PROBLEM has at least one validation issue: an
array of objects in the Problem's order, each with these members in this
order: location (body, path, query or header), then pointer or parameter
when the issue has one, then code, then detail."
  (check-type problem problem)
  (let ((issues (problem-%issues problem)))
    (json-object-from-alist
     (append
      (list (cons "type" (problem-type problem))
            (cons "title" (problem-title problem))
            (cons "status" (problem-status problem))
            (cons "detail" (problem-detail problem))
            (cons "instance" (problem-instance problem))
            (cons "code" (problem-code problem))
            (cons "request_id" (problem-request-id problem)))
      (and issues
           (list (cons "errors" (json-array-from-list
                                 (mapcar #'%issue-json issues)))))))))

(defun unexpected-condition-problem (catalog condition request-id)
  "The generic 500: the PROBLEM of internal_error in CATALOG for REQUEST-ID,
with the catalog's own detail. CONDITION, the condition nobody handled, is
taken so that the one place that turns it into a response is this one; the
Problem carries nothing of it: not its report, not its class, not a slot
\(ADR 0003, \"Information disclosure\"). So the Problem is the same for
every CONDITION.

Signals as MAKE-PROBLEM does, and a TYPE-ERROR when CONDITION is no
CONDITION."
  (check-type condition condition)
  (make-problem catalog "internal_error" request-id))

;;; The shared outcomes

(defun outcome-problem-code (outcome)
  "The problem code of OUTCOME, one of +SHARED-OUTCOMES+ (ADR 0018):

  :subject-deleted                unauthorized
  :validation-failed              validation_error
  :revision-precondition-failed   precondition_failed
  :idempotency-key-reused         idempotency_key_reused
  :unchanged                      NIL

:UNCHANGED has no Problem: the name is shared and each operation gives it
its own successful status. Signals a TYPE-ERROR for any other OUTCOME. The
string is fresh."
  (check-type outcome (member :subject-deleted :validation-failed
                              :revision-precondition-failed
                              :idempotency-key-reused :unchanged))
  (ecase outcome
    (:subject-deleted (copy-seq "unauthorized"))
    (:validation-failed (copy-seq "validation_error"))
    (:revision-precondition-failed (copy-seq "precondition_failed"))
    (:idempotency-key-reused (copy-seq "idempotency_key_reused"))
    (:unchanged nil)))

(defun outcome-problem (catalog outcome request-id &key detail issues)
  "The PROBLEM of OUTCOME, one of +SHARED-OUTCOMES+, by MAKE-PROBLEM with
the code OUTCOME-PROBLEM-CODE gives. Signals as MAKE-PROBLEM does; a
TYPE-ERROR when OUTCOME is no shared outcome; and PROBLEM-INVALID
:OUTCOME-WITHOUT-PROBLEM for :UNCHANGED, before anything else is checked."
  (let ((code (outcome-problem-code outcome)))
    (unless code
      (error 'problem-invalid :reason :outcome-without-problem))
    (make-problem catalog code request-id :detail detail :issues issues)))

(defun route-answer-problem-code (answer)
  "The problem code of a refusal of FIND-ROUTE: not_found for :NOT-FOUND and
method_not_allowed for :METHOD-NOT-ALLOWED. Signals a TYPE-ERROR for any
other ANSWER, :FOUND too. The string is fresh."
  (check-type answer (member :not-found :method-not-allowed))
  (ecase answer
    (:not-found (copy-seq "not_found"))
    (:method-not-allowed (copy-seq "method_not_allowed"))))
