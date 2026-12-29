(in-package #:konbini.lib.identity.tests)

(define-test a-policy-that-requires-a-permission-refuses-a-context-with-none
  ;; The plan's first failing contract for this library.
  (is eq nil (allows? (requires-permission :admin)
                      (fixture-request-context :permissions '()))))

(defparameter *ptests-owner* "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")
(defparameter *ptests-other* "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c8")

(defun ptests-context (kind admin? owner?)
  "A fixture context of KIND, with :ADMIN when ADMIN?, for the owner or another subject."
  (fixture-request-context :principal-kind kind
                           :permissions (and admin? '(:admin))
                           :subject-id (if owner? *ptests-owner* *ptests-other*)))

(defparameter *ptests-table*
  ;; kind admin? owner?  authentication permission session-principal subject
  '((:session   nil nil  t nil t nil)
    (:session   nil t    t nil t t)
    (:session   t   nil  t t   t nil)
    (:session   t   t    t t   t t)
    (:api-token nil nil  t nil nil nil)
    (:api-token nil t    t nil nil t)
    (:api-token t   nil  t t   nil nil)
    (:api-token t   t    t t   nil t))
  "Every context shape against the four simple policies, written out.")

(defun ptests-simple-policies ()
  "The four simple policies in the column order of PTESTS-TABLE."
  (list (requires-authentication) (requires-permission :admin)
        (requires-session-principal) (requires-subject *ptests-owner*)))

(define-test every-simple-policy-judges-every-context-shape-as-the-table-says
  (dolist (row *ptests-table*)
    (destructuring-bind (kind admin? owner? &rest expected) row
      (let ((context (ptests-context kind admin? owner?)))
        (is equal expected
            (mapcar (lambda (policy) (allows? policy context)) (ptests-simple-policies))
            "~S ~S ~S" kind admin? owner?)))))

(define-test the-answer-is-exactly-t-or-nil
  (dolist (row *ptests-table*)
    (destructuring-bind (kind admin? owner? &rest expected) row
      (declare (ignore expected))
      (let ((context (ptests-context kind admin? owner?)))
        (dolist (policy (ptests-simple-policies))
          (true (member (allows? policy context) '(t nil)))
          (true (member (allows? (all-of policy policy) context) '(t nil)))
          (true (member (allows? (any-of policy policy) context) '(t nil))))))))

(define-test requires-permission-refuses-a-context-with-no-permissions-whatever-its-kind
  (dolist (kind '(:session :api-token))
    (is eq nil (allows? (requires-permission :admin) (ptests-context kind nil t)))
    (is eq nil (allows? (requires-permission :admin) (ptests-context kind nil nil)))
    (is eq t (allows? (requires-permission :admin) (ptests-context kind t nil)))))

(define-test requires-session-principal-refuses-an-api-token-that-holds-admin
  (is eq nil (allows? (requires-session-principal) (ptests-context :api-token t t)))
  (is eq nil (allows? (requires-session-principal) (ptests-context :api-token t nil)))
  (is eq t (allows? (requires-session-principal) (ptests-context :session nil nil))))

(define-test requires-subject-compares-the-subject-identifier-exactly
  (is eq t (allows? (requires-subject *ptests-owner*) (ptests-context :session nil t)))
  (is eq nil (allows? (requires-subject *ptests-other*) (ptests-context :session nil t)))
  (is eq t (allows? (requires-subject (copy-seq *ptests-owner*)) (ptests-context :api-token nil t)))
  (is eq t (allows? (requires-subject (coerce *ptests-owner* 'simple-base-string))
                    (ptests-context :session t t))))

(define-test the-makers-refuse-what-is-outside-their-domain
  (dolist (bad (list nil :root "admin" 'admin 7 '(:admin)))
    (is equal (list bad)
        (handler-case (progn (requires-permission bad) :returned)
          (type-error (condition) (list (type-error-datum condition))))))
  (dolist (bad (list nil :symbol 7 "" "01993D50-C5E7-7FD0-8EB1-5CF5CE52E6C7"
                     "01993d50-c5e7-4fd0-8eb1-5cf5ce52e6c7" (subseq *ptests-owner* 1)
                     (list *ptests-owner*)))
    (is equal (list bad)
        (handler-case (progn (requires-subject bad) :returned)
          (type-error (condition) (list (type-error-datum condition)))))))

(define-test requires-subject-keeps-a-copy-of-the-identifier
  (let* ((subject (copy-seq *ptests-owner*))
         (policy (requires-subject subject)))
    (setf (char subject 0) #\f)
    (is eq t (allows? policy (ptests-context :session nil t)))
    (is eq nil (allows? policy (ptests-context :session nil nil)))
    (is equal (list :subject *ptests-owner*) (policy-form policy))))

;;; Combinators

(defun ptests-leaf (allowed?)
  "A policy that allows or refuses a session context with no permissions."
  (if allowed? (requires-authentication) (requires-permission :admin)))

(defun ptests-leaf-form (allowed?)
  "The form of PTESTS-LEAF."
  (if allowed? (list :authentication) (list :permission :admin)))

(defparameter *ptests-plain* (ptests-context :session nil t))

(define-test all-of-and-any-of-of-one-policy-answer-as-that-policy
  (is eq t (allows? (all-of (ptests-leaf t)) *ptests-plain*))
  (is eq nil (allows? (all-of (ptests-leaf nil)) *ptests-plain*))
  (is eq t (allows? (any-of (ptests-leaf t)) *ptests-plain*))
  (is eq nil (allows? (any-of (ptests-leaf nil)) *ptests-plain*)))

(define-test all-of-and-any-of-of-two-policies-by-every-combination
  (is equal '(t nil nil nil)
      (list (allows? (all-of (ptests-leaf t) (ptests-leaf t)) *ptests-plain*)
            (allows? (all-of (ptests-leaf t) (ptests-leaf nil)) *ptests-plain*)
            (allows? (all-of (ptests-leaf nil) (ptests-leaf t)) *ptests-plain*)
            (allows? (all-of (ptests-leaf nil) (ptests-leaf nil)) *ptests-plain*)))
  (is equal '(t t t nil)
      (list (allows? (any-of (ptests-leaf t) (ptests-leaf t)) *ptests-plain*)
            (allows? (any-of (ptests-leaf t) (ptests-leaf nil)) *ptests-plain*)
            (allows? (any-of (ptests-leaf nil) (ptests-leaf t)) *ptests-plain*)
            (allows? (any-of (ptests-leaf nil) (ptests-leaf nil)) *ptests-plain*))))

(define-test all-of-and-any-of-of-three-policies-by-every-combination
  ;; Bits listed in the order a b c: ttt ttn tnt tnn ntt ntn nnt nnn.
  (let ((combinations '((t t t) (t t nil) (t nil t) (t nil nil)
                        (nil t t) (nil t nil) (nil nil t) (nil nil nil))))
    (is equal '(t nil nil nil nil nil nil nil)
        (mapcar (lambda (bits)
                  (allows? (all-of (ptests-leaf (first bits)) (ptests-leaf (second bits))
                                   (ptests-leaf (third bits)))
                           *ptests-plain*))
                combinations))
    (is equal '(t t t t t t t nil)
        (mapcar (lambda (bits)
                  (allows? (any-of (ptests-leaf (first bits)) (ptests-leaf (second bits))
                                   (ptests-leaf (third bits)))
                           *ptests-plain*))
                combinations))))

(define-test the-order-of-the-arguments-does-not-change-the-answer
  (dolist (bits '((t t nil) (t nil nil) (nil nil nil) (t t t) (nil t t)))
    (destructuring-bind (a b c) bits
      (let ((orders (list (list a b c) (list a c b) (list b a c)
                          (list b c a) (list c a b) (list c b a))))
        (let ((all (mapcar (lambda (order)
                             (allows? (apply #'all-of (mapcar #'ptests-leaf order)) *ptests-plain*))
                           orders))
              (any (mapcar (lambda (order)
                             (allows? (apply #'any-of (mapcar #'ptests-leaf order)) *ptests-plain*))
                           orders)))
          (is equal (make-list 6 :initial-element (and a b c t)) all "all-of ~S" bits)
          (is equal (make-list 6 :initial-element (and (or a b c) t)) any "any-of ~S" bits))))))

(define-test combinators-nest-in-each-other
  (let ((yes (ptests-leaf t)) (no (ptests-leaf nil)))
    (is eq t (allows? (all-of (any-of no yes) (any-of yes no)) *ptests-plain*))
    (is eq nil (allows? (all-of (any-of no no) yes) *ptests-plain*))
    (is eq t (allows? (any-of (all-of yes no) (all-of yes yes)) *ptests-plain*))
    (is eq nil (allows? (any-of (all-of yes no) (all-of no yes)) *ptests-plain*))
    (is eq t (allows? (all-of (all-of yes yes) (any-of (all-of no no) (any-of no yes)))
                      *ptests-plain*))
    (is eq nil (allows? (any-of (any-of no (all-of yes no)) (all-of (any-of yes yes) no))
                        *ptests-plain*))))

(define-test the-owner-or-an-administrator-over-every-case
  (let ((policy (any-of (requires-subject *ptests-owner*) (requires-permission :admin))))
    (dolist (kind '(:session :api-token))
      (is eq t (allows? policy (ptests-context kind nil t)) "owner, no admin, ~S" kind)
      (is eq t (allows? policy (ptests-context kind t nil)) "other, admin, ~S" kind)
      (is eq nil (allows? policy (ptests-context kind nil nil)) "other, no admin, ~S" kind)
      (is eq t (allows? policy (ptests-context kind t t)) "owner, admin, ~S" kind))))

(define-test an-administrator-session-who-owns-the-state-over-every-case
  (let ((policy (all-of (requires-session-principal)
                        (any-of (requires-subject *ptests-owner*) (requires-permission :admin)))))
    (is eq t (allows? policy (ptests-context :session nil t)))
    (is eq t (allows? policy (ptests-context :session t nil)))
    (is eq nil (allows? policy (ptests-context :session nil nil)))
    (is eq nil (allows? policy (ptests-context :api-token t t)))
    (is eq nil (allows? policy (ptests-context :api-token nil t)))))

;;; ALLOWS? and the makers refuse what they must

(define-test allows?-refuses-a-context-position-that-holds-no-context
  (dolist (value (list nil t "context" (requires-authentication) :session 7 '(1)))
    (is equal (list value)
        (handler-case (progn (allows? (requires-authentication) value) :returned)
          (type-error (condition) (list (type-error-datum condition))))
        "~S" value)))

(define-test allows?-refuses-a-policy-position-that-holds-no-policy
  (dolist (value (list nil t "policy" (ptests-context :session nil t) #'identity
                       (lambda (context) (declare (ignore context)) t) '(:authentication)))
    (is equal (list value)
        (handler-case (progn (allows? value *ptests-plain*) :returned)
          (type-error (condition) (list (type-error-datum condition))))
        "~S" value)))

(define-test a-nil-context-is-an-error-for-every-policy-and-never-allowed
  (dolist (policy (append (ptests-simple-policies)
                          (list (all-of (requires-authentication))
                                (any-of (requires-authentication)))))
    (fail (allows? policy nil) 'type-error)))

(define-test all-of-and-any-of-need-at-least-one-policy
  (fail (funcall (symbol-function 'all-of)) 'program-error)
  (fail (funcall (symbol-function 'any-of)) 'program-error))

(define-test all-of-and-any-of-refuse-a-non-policy-in-any-position
  (let ((good (requires-authentication)))
    (dolist (bad (list nil t "policy" :admin *ptests-plain* '(:authentication) #'identity))
      (dolist (maker (list #'all-of #'any-of))
        (dolist (arguments (list (list bad) (list bad good) (list good bad)
                                 (list good good bad) (list good bad good) (list bad good good)))
          (is equal (list bad)
              (handler-case (progn (apply maker arguments) :returned)
                (type-error (condition) (list (type-error-datum condition))))
              "~S ~S" bad arguments))))))

;;; POLICY?

(define-test policy?-is-true-for-every-maker-and-for-nesting
  (dolist (policy (append (ptests-simple-policies)
                          (list (all-of (requires-authentication))
                                (any-of (requires-authentication) (requires-permission :admin)))))
    (is eq t (policy? policy)))
  (is eq nil (policy? '(:authentication)))
  (is eq nil (policy? 'requires-authentication)))

(define-test a-policy-has-no-copier-and-no-public-constructor
  (is eq nil (ctests-function-named? "COPY-POLICY"))
  (is eq nil (ctests-function-named? "MAKE-POLICY"))
  (multiple-value-bind (symbol status) (find-symbol "POLICY-ALLOWS" "KONBINI.LIB.IDENTITY")
    (is eq nil (and symbol (eq status :external)))))

;;; POLICY-FORM

(define-test policy-form-of-each-maker
  (is equal '(:authentication) (policy-form (requires-authentication)))
  (is equal '(:permission :admin) (policy-form (requires-permission :admin)))
  (is equal '(:session-principal) (policy-form (requires-session-principal)))
  (is equal (list :subject *ptests-owner*) (policy-form (requires-subject *ptests-owner*))))

(define-test policy-form-of-all-of-and-any-of-keeps-order-and-does-not-flatten
  (let ((a (requires-authentication)) (b (requires-permission :admin))
        (c (requires-session-principal)))
    (is equal '(:all-of (:authentication)) (policy-form (all-of a)))
    (is equal '(:any-of (:authentication)) (policy-form (any-of a)))
    (is equal '(:all-of (:authentication) (:permission :admin)) (policy-form (all-of a b)))
    (is equal '(:all-of (:permission :admin) (:authentication)) (policy-form (all-of b a)))
    (is equal '(:any-of (:authentication) (:permission :admin) (:session-principal))
        (policy-form (any-of a b c)))
    (is equal '(:all-of (:all-of (:authentication) (:permission :admin)) (:session-principal))
        (policy-form (all-of (all-of a b) c)))
    (is equal '(:any-of (:authentication) (:any-of (:permission :admin) (:session-principal)))
        (policy-form (any-of a (any-of b c))))
    (is equal '(:all-of (:any-of (:authentication) (:permission :admin))
                (:any-of (:session-principal) (:all-of (:authentication))))
        (policy-form (all-of (any-of a b) (any-of c (all-of a)))))))

(define-test policy-form-of-owner-or-administrator
  (is equal (list :any-of (list :subject *ptests-owner*) '(:permission :admin))
      (policy-form (any-of (requires-subject *ptests-owner*) (requires-permission :admin)))))

(define-test policy-form-refuses-what-is-no-policy
  (dolist (value (list nil t '(:authentication) "policy" (ptests-context :session nil t)))
    (is equal (list value)
        (handler-case (progn (policy-form value) :returned)
          (type-error (condition) (list (type-error-datum condition)))))))

(define-test policy-form-is-fresh-and-changing-it-changes-nothing
  (let* ((policy (any-of (requires-subject (copy-seq *ptests-owner*))
                         (all-of (requires-permission :admin) (requires-session-principal))))
         (expected (list :any-of (list :subject *ptests-owner*)
                         '(:all-of (:permission :admin) (:session-principal))))
         (first (policy-form policy)))
    (is equal expected first)
    (setf (char (second (second first)) 0) #\f
          (car (second first)) :changed
          (car (third first)) :changed
          (car (second (third first))) :changed
          (cdr first) nil)
    (is equal expected (policy-form policy))
    (false (eq (policy-form policy) (policy-form policy)))
    (false (eq (second (second (policy-form policy))) (second (second (policy-form policy)))))
    (is eq t (allows? policy (ptests-context :session nil t)))
    (is eq nil (allows? policy (ptests-context :session nil nil)))
    (is eq t (allows? policy (ptests-context :session t nil)))
    (is eq nil (allows? policy (ptests-context :api-token t nil)))))

;;; FORM-POLICY

(define-test form-policy-is-the-inverse-of-policy-form
  (dolist (policy (append (ptests-simple-policies)
                          (list (any-of (requires-subject *ptests-owner*)
                                        (requires-permission :admin))
                                (all-of (any-of (requires-session-principal))
                                        (requires-authentication)))))
    (let* ((form (policy-form policy))
           (read (form-policy form)))
      (true (policy? read) "~S" policy)
      (when (policy? read)
        (is equal form (policy-form read))
        (dolist (row *ptests-table*)
          (let ((context (ptests-context (first row) (second row) (third row))))
            (is eq (allows? policy context) (allows? read context) "~S ~S" policy row)))))))

(define-test form-policy-is-nil-for-what-is-no-form
  (let ((circular (list :all-of '(:authentication)))
        (inside (list :any-of nil)))
    (setf (cddr circular) circular
          (second inside) inside)
    (dolist (form (list nil t :authentication "a" 5 '(:session) '(:authentication :x)
                        '(:session-principal t) '(:permission) '(:permission :root)
                        '(:permission :admin :admin) '(:subject) '(:subject "me") '(:subject 5)
                        '(:all-of) '(:any-of) '(:all-of (:authentication) nil)
                        '(:any-of (:authentication) (:session)) '(:all-of :authentication)
                        '(:authentication . t) '(:all-of (:authentication) . t)
                        '((:authentication)) (requires-authentication) circular inside))
      (is eq nil (let ((*print-circle* t)) (form-policy form))))))

(define-test form-policy-reads-eight-levels-and-no-more
  (flet ((nested (levels)
           (let ((form '(:authentication)))
             (dotimes (index (1- levels) form)
               (setf form (list :all-of form))))))
    (true (policy? (form-policy (nested 8))))
    (is eq nil (form-policy (nested 9)))))

(define-test form-policy-copies-the-form
  (let* ((owner (copy-seq *ptests-owner*))
         (form (list :any-of (list :subject owner)))
         (policy (form-policy form)))
    (setf (char owner 0) #\f
          (second form) '(:authentication))
    (is equal (list :any-of (list :subject *ptests-owner*)) (policy-form policy))
    (is eq nil (allows? policy (ptests-context :session t nil)))))

;;; Printing

(define-test a-policy-prints-its-form-without-a-subject-identifier
  (let ((text (prin1-to-string
               (any-of (requires-subject *ptests-owner*) (requires-permission :admin)))))
    (is string= "#<POLICY (:ANY-OF (:SUBJECT ...) (:PERMISSION :ADMIN))>" text)
    (false (search *ptests-owner* text))
    (false (search "01993d50" text)))
  (is string= "#<POLICY (:SUBJECT ...)>" (prin1-to-string (requires-subject *ptests-owner*)))
  (is string= "#<POLICY (:AUTHENTICATION)>" (prin1-to-string (requires-authentication)))
  (is string= "#<POLICY (:ALL-OF (:ALL-OF (:SUBJECT ...)) (:SESSION-PRINCIPAL))>"
      (princ-to-string (all-of (all-of (requires-subject *ptests-owner*))
                               (requires-session-principal)))))

;;; Generated trees

(defun ptests-decode (integers depth)
  "A form built from INTEGERS of at most DEPTH levels, and the integers left over."
  (let* ((n (if (endp integers) 0 (first integers)))
         (left (if (endp integers) '() (rest integers)))
         (kind (if (zerop depth) (mod n 4) (mod n 6))))
    (case kind
      (0 (values (list :authentication) left))
      (1 (values (list :permission :admin) left))
      (2 (values (list :session-principal) left))
      (3 (values (list :subject (if (evenp (if (endp left) 0 (first left)))
                                    *ptests-owner*
                                    *ptests-other*))
                 (if (endp left) '() (rest left))))
      (t (let ((count (1+ (mod (if (endp left) 0 (first left)) 3))))
           (ptests-children (if (endp left) '() (rest left)) count depth
                          (if (= kind 4) :all-of :any-of)))))))

(defun ptests-children (integers count depth head)
  "The form HEAD over COUNT decoded children, and the integers left over."
  (labels ((walk (integers count children)
             (if (zerop count)
                 (values (cons head (nreverse children)) integers)
                 (multiple-value-bind (child left) (ptests-decode integers (1- depth))
                   (walk left (1- count) (cons child children))))))
    (walk integers count '())))

(defun ptests-build (form)
  "The policy that FORM describes, made only with the exported makers."
  (ecase (first form)
    (:authentication (requires-authentication))
    (:permission (requires-permission (second form)))
    (:session-principal (requires-session-principal))
    (:subject (requires-subject (second form)))
    (:all-of (apply #'all-of (mapcar #'ptests-build (rest form))))
    (:any-of (apply #'any-of (mapcar #'ptests-build (rest form))))))

(defun ptests-evaluate (form kind permissions subject)
  "Whether FORM allows a context of KIND, PERMISSIONS and SUBJECT, judged here."
  (ecase (first form)
    (:authentication t)
    (:permission (and (member (second form) permissions) t))
    (:session-principal (eq kind :session))
    (:subject (string= (second form) subject))
    (:all-of (every (lambda (part) (ptests-evaluate part kind permissions subject))
                    (rest form)))
    (:any-of (and (some (lambda (part) (ptests-evaluate part kind permissions subject))
                        (rest form))
                  t))))

(defun ptests-generator ()
  "A generator of an integer list for a tree, a kind, an admin flag and an owner flag."
  (gen-tuple (gen-list (gen-integer 0 999) 60) (gen-integer 0 1) (gen-integer 0 1)
             (gen-integer 0 1)))

(defvar *ptests-allowed* 0 "How many generated cases ALLOWS? allowed.")
(defvar *ptests-refused* 0 "How many generated cases ALLOWS? refused.")
(defvar *ptests-composite* 0 "How many generated trees were combinators.")

(define-test allows?-equals-an-independent-evaluation-of-the-form-for-generated-trees
  (setf *ptests-allowed* 0 *ptests-refused* 0 *ptests-composite* 0)
  (true (check-property
         "allows? follows policy-form"
         (ptests-generator)
         (lambda (items)
           (destructuring-bind (integers kind-index admin owner) items
             (let* ((form (ptests-decode integers 4))
                    (policy (ptests-build form))
                    (kind (if (zerop kind-index) :session :api-token))
                    (permissions (and (= admin 1) '(:admin)))
                    (subject (if (= owner 1) *ptests-owner* *ptests-other*))
                    (context (fixture-request-context :principal-kind kind
                                                      :permissions permissions
                                                      :subject-id subject))
                    (expected (ptests-evaluate form kind permissions subject))
                    (actual (allows? policy context)))
               (if actual (incf *ptests-allowed*) (incf *ptests-refused*))
               (when (member (first form) '(:all-of :any-of)) (incf *ptests-composite*))
               (and (equal form (policy-form policy))
                    (eq expected actual)))))
         :cases 400))
  (true (> *ptests-allowed* 80) "allowed ~D" *ptests-allowed*)
  (true (> *ptests-refused* 80) "refused ~D" *ptests-refused*)
  (true (> *ptests-composite* 100) "composite ~D" *ptests-composite*))

(define-test all-of-is-the-and-and-any-of-the-or-of-generated-parts
  (setf *ptests-allowed* 0 *ptests-refused* 0)
  (true (check-property
         "all-of is and, any-of is or"
         (gen-tuple (gen-list (gen-integer 0 999) 40) (gen-list (gen-integer 0 999) 40)
                    (gen-integer 0 1) (gen-integer 0 1) (gen-integer 0 1))
         (lambda (items)
           (destructuring-bind (left right kind-index admin owner) items
             (let* ((p (ptests-build (ptests-decode left 3)))
                    (q (ptests-build (ptests-decode right 3)))
                    (context (fixture-request-context
                              :principal-kind (if (zerop kind-index) :session :api-token)
                              :permissions (and (= admin 1) '(:admin))
                              :subject-id (if (= owner 1) *ptests-owner* *ptests-other*)))
                    (a (allows? p context))
                    (b (allows? q context)))
               (if (and a b) (incf *ptests-allowed*) (incf *ptests-refused*))
               (and (eq (and a b) (allows? (all-of p q) context))
                    (eq (and a b) (allows? (all-of q p) context))
                    (eq (and (or a b) t) (allows? (any-of p q) context))
                    (eq (and (or a b) t) (allows? (any-of q p) context))))))
         :cases 300))
  (true (> *ptests-allowed* 40) "both allowed ~D" *ptests-allowed*)
  (true (> *ptests-refused* 40) "not both allowed ~D" *ptests-refused*))
