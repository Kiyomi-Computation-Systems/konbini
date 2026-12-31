(in-package #:konbini.service.koseki.http)

;;;; What every list of this service, and every path with an identifier, has in common (ADR 0003,
;;;; "Cursor pagination"; the owner's answer 1A: newest first, by identifier). Pure.

(defun list-page-scope (&key subject operation (filters '()))
  "The CURSOR-SCOPE of a list of the capability accounts, sorted by descending identifier: a cursor
is good for the principal SUBJECT, the OPERATION identifier and the effective FILTERS, (NAME .
VALUE) strings, that it was made for, and for no other."
  (make-cursor-scope :subject subject :capability "accounts" :operation operation
                     :filters filters :sort "-id"))

(defun read-list-page (query key scope &key now issues)
  "READ-PAGE-REQUEST for a list of this service, by the stage protocol: (values :PASS PAGE) or
(values :REFUSE REFUSAL). A cursor whose position is not one canonical UUIDv7 is invalid_cursor, as
one that cannot be used is. ISSUES are the validation issues of the operation's own parameters."
  (multiple-value-bind (outcome value) (read-page-request query key scope :now now :issues issues)
    (if (or (eq :refuse outcome)
            (null (page-request-after value))
            (and (uuidv7? (first (page-request-after value)))
                 (endp (rest (page-request-after value)))))
        (values outcome value)
        (values :refuse (make-refusal "invalid_cursor")))))

(defun list-page-after (page)
  "The identifier that the items of PAGE, of READ-LIST-PAGE, come after, or NIL for the first page."
  (first (page-request-after page)))

(defun list-page-answer (items page key scope to-json identifier &key now)
  "The 200 of a page. ITEMS are those that were found for PAGE, asked for with a limit one above
PAGE-REQUEST-LIMIT: one more than the page shows says that there is a next page, and is not shown.
TO-JSON makes the representation of an item and IDENTIFIER its UUIDv7, of which the last one shown
is the position of the next cursor."
  (let* ((limit (page-request-limit page))
         (more? (nthcdr limit items))
         (shown (if more? (subseq items 0 limit) items)))
    (list 200 '()
          (collection-envelope
           (mapcar to-json shown)
           limit
           (and more?
                (encode-cursor key scope (list (funcall identifier (car (last shown))))
                               :now now))))))

(defun path-identifier (request name)
  "The text of the path parameter NAME of REQUEST, or NIL."
  (cdr (assoc name (getf request :path-parameters) :test #'string=)))

(defun path-identifier-issue (request name)
  "The validation issue of the path parameter NAME of REQUEST when it is not a canonical UUIDv7,
else NIL. It is never normalized: another spelling of an identifier is refused, not looked up."
  (unless (uuidv7? (path-identifier request name))
    (make-validation-issue :path "invalid_identifier" "Must be a UUIDv7 in lower case."
                           :parameter name)))

(defun %path-issues (request names)
  "The PATH-IDENTIFIER-ISSUE of each of the path parameters NAMES of REQUEST that has one."
  (remove nil (mapcar (lambda (name) (path-identifier-issue request name)) names)))

(defun %joined (issues outcome value)
  "OUTCOME and VALUE, a validator's two values, when ISSUES is empty; else the refusal
validation_error with ISSUES and then those of VALUE when it is a refusal too."
  (if (endp issues)
      (values outcome value)
      (values :refuse
              (make-refusal "validation_error"
                            :issues (append issues
                                            (and (eq :refuse outcome) (refusal-issues value)))))))

(defun %path-validator (&rest names)
  "The :VALIDATE of an operation that takes nothing but the identifiers NAMES in its path."
  (lambda (context request body)
    (declare (ignore context body))
    (%joined (%path-issues request names) :pass nil)))

(defun %path-identifier-validator (name)
  "The :VALIDATE of an operation that takes nothing but the identifier NAME in its path: :PASS has
it."
  (lambda (context request body)
    (declare (ignore context body))
    (%joined (%path-issues request (list name)) :pass (path-identifier request name))))
