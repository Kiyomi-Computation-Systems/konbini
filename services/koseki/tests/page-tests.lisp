(in-package #:konbini.service.koseki.tests)

;;;; What the lists of this service share. The helpers are prefixed PAGE-.

(defun page-key ()
  (konbini.lib.http:make-cursor-key (make-array 32 :element-type '(unsigned-byte 8)
                                                   :initial-element 5)))

(defun page-scope (&key (subject +store-subject+) (operation "accounts.listSessions") filters)
  (list-page-scope :subject subject :operation operation :filters filters))

(defun page-read (query &optional (scope (page-scope)))
  "The first value of READ-LIST-PAGE and the PAGE or the refusal's code."
  (multiple-value-bind (outcome value) (read-list-page query (page-key) scope :now +store-now+)
    (values outcome (if (eq :pass outcome) value (konbini.lib.http:refusal-code value)))))

(defun page-walk (identifiers limit)
  "The pages of IDENTIFIERS, newest first, as a client reads them to the end."
  (serapeum:nlet next ((cursor nil) (pages '()))
    (let* ((page (nth-value 1 (page-read (append (list (cons "limit" (princ-to-string limit)))
                                                 (and cursor (list (cons "cursor" cursor)))))))
           (after (list-page-after page))
           (left (if after (rest (member after identifiers :test #'string=)) identifiers))
           (found (subseq left 0 (min (1+ limit) (length left)))))
      (destructuring-bind (status headers body)
          (list-page-answer found page (page-key) (page-scope) #'identity #'identity
                            :now +store-now+)
        (is = 200 status)
        (is equal '() headers)
        (let ((following (json-object-get (json-object-get body "page") "next_cursor"))
              (pages (cons (coerce (json-object-get body "items") 'list) pages)))
          (if (eq :null following)
              (reverse pages)
              (next following pages)))))))

(define-test every-item-is-on-one-page-and-the-last-page-says-so
  ;; WATCHED: the cursor made of the item that is not shown
  (let ((identifiers (mapcar #'invariant-uuid '(9 8 7 6 5))))
    (flet ((pages (count limit)
             (mapcar #'length (page-walk (subseq identifiers 0 count) limit))))
      (is equal identifiers (apply #'append (page-walk identifiers 2)))
      (is equal '(2 2 1) (pages 5 2))
      ;; a full last page is the last
      (is equal '(2 2) (pages 4 2))
      (is equal '(0) (pages 0 2)))))

(define-test a-cursor-is-good-for-the-list-it-was-made-for-alone
  ;; WATCHED: the filters left out of the scope; any position taken
  (flet ((cursor (scope &rest position)
           (list (cons "cursor" (konbini.lib.http:encode-cursor (page-key) scope position
                                                                :now +store-now+)))))
    (let ((good (cursor (page-scope) +store-event-id+)))
      (is equal +store-event-id+ (list-page-after (nth-value 1 (page-read good))))
      (dolist (scope (list (page-scope :subject +store-other-subject+)
                           (page-scope :operation "accounts.listSubjects")
                           (page-scope :filters '(("state" . "active")))))
        (is equal '(:refuse "invalid_cursor") (multiple-value-list (page-read good scope)))))
    (dolist (position (list (list 7) (list "x") (list (string-upcase +store-event-id+))
                            (list +store-event-id+ +store-event-id+)))
      (is equal '(:refuse "invalid_cursor")
          (multiple-value-list (page-read (apply #'cursor (page-scope) position)))))
    (is equal '(:refuse "validation_error")
        (multiple-value-list (page-read '(("limit" . "0")))))))

(define-test an-identifier-in-a-path-is-taken-in-one-spelling
  ;; WATCHED: the identifier put in lower case first
  (flet ((issue (text)
           (path-identifier-issue (list :path-parameters (list (cons "subject_id" text)))
                                  "subject_id")))
    (false (issue +store-subject+))
    (dolist (text (list (string-upcase +store-subject+) "" "x"
                        (concatenate 'string +store-subject+ " ")))
      (let ((issue (issue text)))
        (is equal '(:path "invalid_identifier" "subject_id")
            (list (konbini.lib.http:issue-location issue) (konbini.lib.http:issue-code issue)
                  (konbini.lib.http:issue-parameter issue)))))
    (true (path-identifier-issue '(:path-parameters ()) "subject_id"))))
