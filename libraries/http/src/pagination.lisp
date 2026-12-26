(in-package #:konbini.lib.http)

;;;; limit, cursor and the collection envelope (ADR 0003, "Cursor pagination"
;;;; and "Collections"). Pure.

(defconstant +page-limit-default+ 50)
(defconstant +page-limit-maximum+ 100
  "The application's greatest limit. An operation may declare a lower one.")

(defstruct (page-request (:constructor %make-page-request (limit after))
                         (:copier nil)
                         (:predicate page-request?))
  "What a paginated request asks for. Immutable."
  (limit 0 :type integer :read-only t)
  (after '() :type list :read-only t))

(defmethod print-object ((request page-request) stream)
  "Print the limit only: the position is data of a subject."
  (print-unreadable-object (request stream)
    (format stream "PAGE-REQUEST ~D" (page-request-limit request))))

(defun %query-values (query name)
  "The values of the parameter NAME in QUERY, in order of appearance."
  (mapcar #'cdr (remove name query :key #'car :test-not #'string=)))

(defun %limit-fault (values maximum)
  "Two values: the limit that VALUES, the values of the limit parameter, ask
for, or NIL; and the issue code when they ask for none."
  (if (rest values)
      (values nil "repeated_parameter")
      (let ((text (first values)))
        (cond ((null text) (values (min +page-limit-default+ maximum) nil))
              ((not (and (plusp (length text))
                         (every (lambda (char) (char<= #\0 char #\9)) text)
                         (or (string= text "0") (char/= #\0 (char text 0)))))
               (values nil "invalid_integer"))
              ;; the length is bounded before the digits are read
              ((and (<= (length text) 3) (<= 1 (parse-integer text) maximum))
               (values (parse-integer text) nil))
              (t (values nil "out_of_range"))))))

(defun %query-issue (parameter code)
  (make-validation-issue
   :query code
   (cond ((string= code "repeated_parameter") "The parameter may be given once.")
         ((string= code "invalid_integer") "Must be a whole number written in digits.")
         (t "The number is outside the range the operation allows."))
   :parameter parameter))

(defun unknown-parameter-issues (query allowed)
  "The validation issues of the parameters of QUERY, (NAME . VALUE) strings,
whose name is not in ALLOWED, a list of strings compared as they are: a query
issue \"unknown_parameter\" for each such name once, in order of first
appearance. They are refused (ADR 0003, \"Query parameter names and values\"):
RUN-REQUEST-STAGES does it for the names an operation's manifest does not
declare, so an operation run by it has nothing to do here. A parameter with no
name, or one a Problem cannot carry, is named \"(empty)\"."
  (check-type query list)
  (check-type allowed list)
  (let ((seen (make-hash-table :test 'equal)))
    (dolist (name allowed)
      (setf (gethash name seen) t))
    (mapcan (lambda (pair)
              (let ((name (car pair)))
                (if (gethash name seen)
                    '()
                    (progn
                      (setf (gethash name seen) t)
                      (list (make-validation-issue
                             :query "unknown_parameter"
                             "The operation has no parameter of this name."
                             :parameter (if (%clean-text? name) name "(empty)")))))))
            query)))

(defun read-page-request (query key scope &key now issues
                                              (max-age +cursor-lifetime-ms+)
                                              (maximum +page-limit-maximum+))
  "The page a request asks for, by its limit and cursor parameters. It answers
by the stage protocol, so an operation's VALIDATE function can return it as it
is: (values :pass PAGE-REQUEST) or (values :refuse REFUSAL).

QUERY is the request's query, (NAME . VALUE) strings; other parameters are not
looked at: RUN-REQUEST-STAGES has refused those the operation does not declare
\(limit and cursor among them), and putting the effective filters into SCOPE is
the operation's. ISSUES are the validation issues the
operation found itself; any makes the answer validation_error, which holds
them first, then limit's and cursor's. A Problem sorts its issues
(MAKE-PROBLEM). KEY, SCOPE, NOW and MAX-AGE are as DECODE-CURSOR takes them.
MAXIMUM is the operation's greatest limit, from 1 to 100; the default limit is
50, or MAXIMUM when that is lower.

Nothing is defaulted or clamped that was given. A limit that is not digits
without a leading zero, is below 1 or above MAXIMUM, or a limit or cursor
given more than once, is validation_error with a query issue for each. Then a
cursor that cannot be used, the empty one included, is invalid_cursor, which
says nothing more. PAGE-REQUEST-AFTER is NIL without a cursor."
  (check-type query list)
  (%require-unshown (cursor-key? key) 'cursor-key)
  (check-type issues list)
  (check-type scope cursor-scope)
  (check-type now (unsigned-byte 64))
  (check-type max-age (integer 1))
  (check-type maximum (integer 1 100))
  (multiple-value-bind (limit fault) (%limit-fault (%query-values query "limit") maximum)
    (let* ((cursors (%query-values query "cursor"))
           (issues (append issues
                           (and fault (list (%query-issue "limit" fault)))
                           (and (rest cursors)
                                (list (%query-issue "cursor" "repeated_parameter"))))))
      (cond (issues (values :refuse (make-refusal "validation_error" :issues issues)))
            ((endp cursors) (values :pass (%make-page-request limit '())))
            (t (let ((after (decode-cursor key scope (first cursors)
                                           :now now :max-age max-age)))
                 (if after
                     (values :pass (%make-page-request limit after))
                     (values :refuse (make-refusal "invalid_cursor")))))))))

(defun collection-envelope (items limit next-cursor)
  "The body of a paginated collection: {\"items\": [...], \"page\": {\"limit\":
LIMIT, \"next_cursor\": ...}}. ITEMS is a proper list of transport values, the
empty list giving []; LIMIT the effective limit, from 1 to 100; NEXT-CURSOR a
string, or NIL at the end of the collection, written null."
  (check-type items list)
  (check-type limit (integer 1 100))
  (check-type next-cursor (or null string))
  (json-object "items" (json-array-from-list items)
               "page" (json-object "limit" limit
                                   "next_cursor" (or next-cursor :null))))
