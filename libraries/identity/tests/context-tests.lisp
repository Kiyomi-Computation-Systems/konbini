(in-package #:konbini.lib.identity.tests)

(defparameter *ctests-owner* "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")
(defparameter *ctests-other* "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c8")
(defparameter *ctests-request* "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c9")

(defun ctests-make (&key (subject *ctests-owner*) (kind :session) (permissions '())
                      (request *ctests-request*))
  "A context from the constructor with test defaults."
  (make-request-context :subject-id subject :principal-kind kind
                        :permissions permissions :request-id request))

(defun ctests-function-named? (name)
  "True when the package of the library has a function called NAME, a string."
  (let ((symbol (find-symbol name "KONBINI.LIB.IDENTITY")))
    (and symbol (fboundp symbol) t)))

(defmacro ctests-refusal (form datum)
  "Test that FORM signals a TYPE-ERROR whose datum is EQUAL to DATUM."
  `(let ((expected ,datum))
     (is equal (list expected)
         (handler-case (progn ,form :returned)
           (type-error (condition) (list (type-error-datum condition)))))))

(defmacro ctests-expected-type (form type)
  "Test that FORM signals a TYPE-ERROR whose expected type is EQUAL to TYPE."
  `(is equal ,type
       (handler-case (progn ,form :returned)
         (type-error (condition) (type-error-expected-type condition)))))

(defun ctests-bad-identifiers ()
  "Values that are no canonical UUIDv7 string."
  (list nil :symbol 'name 7 (list *ctests-owner*) ""
        "01993D50-C5E7-7FD0-8EB1-5CF5CE52E6C7"
        "01993d50-c5e7-4fd0-8eb1-5cf5ce52e6c7"
        (subseq *ctests-owner* 1)
        (concatenate 'string *ctests-owner* "0")))

(defun ctests-odd-values ()
  "Values of the shapes a predicate that never signals must survive."
  (list nil t 0 1.5 :session :admin 'symbol #\a "session" "" '(:session) '(1 2 3)
        (make-array 3 :initial-element :admin)
        (make-array 4 :element-type 'character :adjustable t :fill-pointer 2
                      :initial-contents "abcd")
        (coerce "session" 'simple-base-string)
        (coerce '(#\日 #\本) 'string)
        ;; Nested, and no deeper than the printer can print on every machine:
        ;; at 2000 levels a report of this value exhausted the stack on arm64.
        (let ((deep nil)) (dotimes (i 50 deep) (setf deep (list deep))))
        #'identity #p"x" (ctests-make)))

(defmacro ctests-refuses-all-readers (value)
  "Test that every reader refuses VALUE with a TYPE-ERROR whose datum is VALUE."
  `(let ((value ,value))
     (ctests-refusal (context-subject-id value) value)
     (ctests-refusal (context-principal-kind value) value)
     (ctests-refusal (context-permissions value) value)
     (ctests-refusal (context-request-id value) value)
     (ctests-refusal (context-has-permission? value :admin) value)))

;;; The vocabularies and their predicates

(define-test the-vocabularies-are-exactly-those-of-the-record
  (is equal '(:session :api-token) +principal-kinds+)
  (is equal '(:admin) +permissions+))

(define-test principal-kind?-is-true-only-for-the-two-kinds
  (is eq t (principal-kind? :session))
  (is eq t (principal-kind? :api-token))
  (is eq nil (principal-kind? :anonymous))
  (is eq nil (principal-kind? :system))
  (is eq nil (principal-kind? "session"))
  (is eq nil (principal-kind? 'session)))

(define-test permission?-is-true-only-for-admin
  (is eq t (permission? :admin))
  (is eq nil (permission? :root))
  (is eq nil (permission? "admin"))
  (is eq nil (permission? 'admin))
  (is eq nil (permission? :ADMINS)))

(define-test the-four-predicates-never-signal-on-odd-values
  (dolist (value (remove-if (lambda (value) (member value '(:session :admin)))
                            (ctests-odd-values)))
    (is eq nil (principal-kind? value) "~S" value)
    (is eq nil (permission? value) "~S" value))
  (dolist (value (remove-if #'request-context? (ctests-odd-values)))
    (is eq nil (request-context? value) "~S" value)
    (is eq nil (policy? value) "~S" value))
  (is eq nil (policy? (ctests-make)))
  (is eq nil (request-context? (requires-authentication))))

;;; The type

(define-test a-made-context-is-a-request-context
  (let ((context (ctests-make)))
    (is eq t (request-context? context))
    (true (typep context 'request-context))))

(define-test the-type-has-no-copier-no-public-constructor-and-no-setf-readers
  (is eq nil (ctests-function-named? "COPY-REQUEST-CONTEXT"))
  (is eq nil (ctests-function-named? "MAKE-REQUEST-CONTEXT"))
  (is eq nil (ctests-function-named? "MAKE-REQUEST-CONTEXT-INTERNAL"))
  (multiple-value-bind (symbol status) (find-symbol "MAKE-REQUEST-CONTEXT" "KONBINI.LIB.IDENTITY")
    (is eq nil (and symbol (fboundp symbol)))
    (false (eq status :external)))
  (is eq nil (fboundp '(setf context-subject-id)))
  (is eq nil (fboundp '(setf context-principal-kind)))
  (is eq nil (fboundp '(setf context-permissions)))
  (is eq nil (fboundp '(setf context-request-id))))

(define-test the-exported-readers-are-not-the-raw-slot-accessors
  (dolist (name '("REQUEST-CONTEXT-SUBJECT-ID" "REQUEST-CONTEXT-PRINCIPAL-KIND"
                  "REQUEST-CONTEXT-PERMISSIONS" "REQUEST-CONTEXT-REQUEST-ID"))
    (multiple-value-bind (symbol status) (find-symbol name "KONBINI.LIB.IDENTITY")
      (false (and symbol (eq status :external)) "~A" name))))

;;; The constructor

(define-test the-constructor-keeps-all-four-parts
  (let ((context (ctests-make :subject *ctests-owner* :kind :api-token
                              :permissions '(:admin) :request *ctests-request*)))
    (is string= *ctests-owner* (context-subject-id context))
    (is eq :api-token (context-principal-kind context))
    (is equal '(:admin) (context-permissions context))
    (is string= *ctests-request* (context-request-id context))))

(define-test no-permissions-is-the-default-and-reads-as-nil
  (is eq nil (context-permissions
              (make-request-context :subject-id *ctests-owner* :principal-kind :session
                                    :request-id *ctests-request*)))
  (is eq nil (context-permissions (ctests-make :permissions '()))))

(define-test duplicate-permissions-are-dropped
  (is equal '(:admin) (context-permissions (ctests-make :permissions '(:admin :admin))))
  (is equal '(:admin) (context-permissions (ctests-make :permissions '(:admin :admin :admin)))))

(define-test the-constructor-refuses-a-bad-subject-identifier
  (dolist (bad (ctests-bad-identifiers))
    (ctests-refusal (ctests-make :subject bad) bad))
  (ctests-expected-type (ctests-make :subject nil)
                        '(satisfies konbini.lib.uuidv7:uuidv7?)))

(define-test the-constructor-refuses-a-missing-subject-identifier
  (ctests-refusal (make-request-context :principal-kind :session :request-id *ctests-request*) nil))

(define-test the-constructor-refuses-a-bad-request-identifier
  (dolist (bad (ctests-bad-identifiers))
    (ctests-refusal (ctests-make :request bad) bad))
  (ctests-expected-type (ctests-make :request nil)
                        '(satisfies konbini.lib.uuidv7:uuidv7?)))

(define-test the-constructor-refuses-a-missing-request-identifier
  (ctests-refusal (make-request-context :subject-id *ctests-owner* :principal-kind :session) nil))

(define-test the-constructor-refuses-a-bad-principal-kind
  (dolist (bad (list nil :anonymous :system :admin 'session "session" 7 '(:session)))
    (ctests-refusal (ctests-make :kind bad) bad))
  (ctests-expected-type (ctests-make :kind :anonymous) '(satisfies principal-kind?)))

(define-test the-constructor-refuses-a-missing-principal-kind
  (ctests-refusal (make-request-context :subject-id *ctests-owner* :request-id *ctests-request*) nil))

(define-test the-constructor-refuses-bad-permissions
  (let ((dotted (cons :admin :admin))
        (circular (list :admin :admin)))
    (setf (cdr (cdr circular)) circular)
    (dolist (bad (list :admin 'admin "admin" 7 (vector :admin) '(:root) '(:admin :root)
                       '("admin") '(:admin "admin") '(nil) '(:admin nil) dotted))
      (ctests-refusal (ctests-make :permissions bad) bad))
    ;; The deadline makes a check that walks the circle for ever a failure
    ;; and not a run that never ends. Parachute's FAIL counts a timeout as
    ;; the expected condition, so the outcome is named here.
    (is eq :type-error
        (handler-case (sb-ext:with-timeout 10
                        (ctests-make :permissions circular)
                        :accepted)
          (type-error () :type-error)
          (sb-ext:timeout () :timed-out))))
  (is eq 'satisfies
      (first (handler-case (ctests-make :permissions '(:root))
               (type-error (condition) (type-error-expected-type condition))))))

(define-test the-context-keeps-copies-of-what-the-caller-gave
  (let* ((subject (copy-seq *ctests-owner*))
         (request (copy-seq *ctests-request*))
         (permissions (list :admin))
         (context (ctests-make :subject subject :request request :permissions permissions)))
    (setf (char subject 0) #\f
          (char request 0) #\f
          (car permissions) nil)
    (is string= *ctests-owner* (context-subject-id context))
    (is string= *ctests-request* (context-request-id context))
    (is equal '(:admin) (context-permissions context))))

(define-test the-constructor-accepts-any-string-type-and-stores-a-simple-string
  (let* ((adjustable (make-array 36 :element-type 'character :adjustable t
                                    :initial-contents *ctests-owner*))
         (base (coerce *ctests-other* 'simple-base-string))
         (context (ctests-make :subject adjustable :request base)))
    (is string= *ctests-owner* (context-subject-id context))
    (is string= *ctests-other* (context-request-id context))
    (true (typep (context-subject-id context) 'simple-string))
    (true (typep (context-request-id context) 'simple-string))))

;;; The readers

(define-test each-reader-returns-a-fresh-value-on-every-call
  (let ((context (ctests-make :permissions '(:admin))))
    (let ((first (context-subject-id context)))
      (false (eq first (context-subject-id context)))
      (setf (char first 0) #\f)
      (is string= *ctests-owner* (context-subject-id context)))
    (let ((first (context-request-id context)))
      (false (eq first (context-request-id context)))
      (setf (char first 0) #\f)
      (is string= *ctests-request* (context-request-id context)))
    (let ((first (context-permissions context)))
      (false (eq first (context-permissions context)))
      (setf (car first) nil)
      (is equal '(:admin) (context-permissions context)))))

(define-test every-reader-refuses-what-is-no-context
  (dolist (value (list nil t :session "context" 7 '(1) (requires-authentication)
                       *ctests-owner* (make-array 0)))
    (ctests-refuses-all-readers value)))

(define-test context-has-permission?-answers-t-or-nil
  (is eq t (context-has-permission? (ctests-make :permissions '(:admin)) :admin))
  (is eq t (context-has-permission? (ctests-make :kind :api-token :permissions '(:admin :admin))
                                    :admin))
  (is eq nil (context-has-permission? (ctests-make) :admin)))

(define-test context-has-permission?-refuses-a-permission-outside-the-vocabulary
  (dolist (bad (list nil :root "admin" 'admin 7 '(:admin) :ADMINS))
    (ctests-refusal (context-has-permission? (ctests-make :permissions '(:admin)) bad) bad)
    (ctests-refusal (context-has-permission? (ctests-make) bad) bad)))

(define-test the-readers-agree-for-generated-contexts
  (true (check-property
         "readers return what the constructor was given"
         (gen-tuple (gen-uuid) (gen-uuid) (gen-choice +principal-kinds+)
                    (gen-list (gen-choice '(:admin)) 3))
         (lambda (items)
           (destructuring-bind (subject request kind permissions) items
             (let ((context (make-request-context :subject-id subject :principal-kind kind
                                                  :permissions permissions :request-id request)))
               (and (string= subject (context-subject-id context))
                    (string= request (context-request-id context))
                    (eq kind (context-principal-kind context))
                    (equal (and permissions '(:admin)) (context-permissions context))
                    (eq (and permissions t) (context-has-permission? context :admin)))))))))

;;; Printing

(define-test a-context-prints-its-kind-and-permissions-and-neither-identifier
  (let ((text (prin1-to-string (ctests-make :kind :api-token :permissions '(:admin)))))
    (is eql 0 (search "#<REQUEST-CONTEXT" text))
    (true (search ":API-TOKEN" text))
    (true (search ":ADMIN" text))
    (false (search *ctests-owner* text))
    (false (search *ctests-request* text))
    (false (search "01993d50" text))
    (false (search "5cf5ce52e6c" text)))
  (let ((text (princ-to-string (ctests-make))))
    (is eql 0 (search "#<REQUEST-CONTEXT" text))
    (true (search ":SESSION" text))
    (false (search "01993d50" text))))

;;; The fixture

(define-test the-fixture-identifiers-are-canonical-and-differ
  (true (konbini.lib.uuidv7:uuidv7? +fixture-subject-id+))
  (true (konbini.lib.uuidv7:uuidv7? +fixture-request-id+))
  (false (string= +fixture-subject-id+ +fixture-request-id+)))

(define-test the-fixture-defaults-are-an-api-token-principal-with-no-permissions
  (let ((context (fixture-request-context)))
    (is eq t (request-context? context))
    (is string= +fixture-subject-id+ (context-subject-id context))
    (is string= +fixture-request-id+ (context-request-id context))
    ;; The kind that session-only operations refuse: a test of one of
    ;; those has to ask for a session by name.
    (is eq :api-token (context-principal-kind context))
    (is eq nil (allows? (requires-session-principal) context))
    (is eq nil (context-permissions context))))

(define-test each-fixture-keyword-overrides-exactly-one-part
  (let ((context (fixture-request-context :subject-id *ctests-owner*)))
    (is string= *ctests-owner* (context-subject-id context))
    (is string= +fixture-request-id+ (context-request-id context))
    (is eq :api-token (context-principal-kind context))
    (is eq nil (context-permissions context)))
  (let ((context (fixture-request-context :principal-kind :session)))
    (is string= +fixture-subject-id+ (context-subject-id context))
    (is string= +fixture-request-id+ (context-request-id context))
    (is eq :session (context-principal-kind context))
    (is eq nil (context-permissions context)))
  (let ((context (fixture-request-context :permissions '(:admin :admin))))
    (is string= +fixture-subject-id+ (context-subject-id context))
    (is string= +fixture-request-id+ (context-request-id context))
    (is eq :api-token (context-principal-kind context))
    (is equal '(:admin) (context-permissions context)))
  (let ((context (fixture-request-context :request-id *ctests-request*)))
    (is string= +fixture-subject-id+ (context-subject-id context))
    (is string= *ctests-request* (context-request-id context))
    (is eq :api-token (context-principal-kind context))
    (is eq nil (context-permissions context))))

(define-test the-fixture-refuses-what-the-constructor-refuses
  (dolist (bad (ctests-bad-identifiers))
    (ctests-refusal (fixture-request-context :subject-id bad) bad)
    (ctests-refusal (fixture-request-context :request-id bad) bad))
  (dolist (bad (list nil :anonymous 'session "session"))
    (ctests-refusal (fixture-request-context :principal-kind bad) bad))
  (dolist (bad (list :admin '(:root) '("admin") (cons :admin :admin)))
    (ctests-refusal (fixture-request-context :permissions bad) bad)))

(define-test the-fixture-keeps-copies-too
  (let* ((subject (copy-seq *ctests-owner*))
         (permissions (list :admin))
         (context (fixture-request-context :subject-id subject :permissions permissions)))
    (setf (char subject 0) #\f
          (car permissions) nil)
    (is string= *ctests-owner* (context-subject-id context))
    (is equal '(:admin) (context-permissions context))))

;;; Only the constructors make a context

(defstruct (ctests-forged (:include request-context))
  "A structure that includes the context type: what code that never touches
a constructor package could define to make a context of its own.")

(define-test a-structure-that-includes-the-type-is-no-request-context
  (let ((forged (make-ctests-forged :%subject-id (copy-seq *ctests-owner*)
                                    :%principal-kind :session
                                    :%permissions (list :admin)
                                    :%request-id (copy-seq *ctests-request*))))
    (is eq nil (request-context? forged))
    (fail (allows? (requires-authentication) forged) 'type-error)
    (fail (allows? (requires-permission :admin) forged) 'type-error)
    (fail (context-subject-id forged) 'type-error)
    (fail (context-principal-kind forged) 'type-error)
    (fail (context-permissions forged) 'type-error)
    (fail (context-request-id forged) 'type-error)
    (fail (context-has-permission? forged :admin) 'type-error)))
