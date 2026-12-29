(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed MANIFEST-.
;;;;
;;;; Tests marked "waiting on paths.lisp" need the real PARSE-ROUTE-TEMPLATE
;;;; and TEMPLATE-STRING.

(defun manifest-factory ()
  "A handler factory that signals if anyone calls it."
  (lambda (&rest arguments)
    (error "The handler factory was called with ~S." arguments)))

(defparameter *manifest-the-factory* (manifest-factory))

(defun manifest-unauthenticated? (request)
  "True when REQUEST, any value, is a :REQUEST declaration of no authentication."
  (and (alexandria:proper-list-p request)
       (evenp (length request))
       (eq :none (getf request :authentication))))

(defun manifest-policy-data (operation)
  "The policy of OPERATION as data."
  (let ((policy (operation-policy operation)))
    (if (konbini.lib.identity:policy? policy)
        (konbini.lib.identity:policy-form policy)
        policy)))

(defun manifest-op (&rest overrides)
  "A valid operation property list, with the pairs of OVERRIDES put over the
defaults (a key of OVERRIDES replaces the default's value, in place). An operation
whose :REQUEST declares no authentication is :PUBLIC unless OVERRIDES says
otherwise."
  (let ((defaults (list :method :get :template "/bookmarks"
                        :operation-id (copy-seq "archives.listBookmarks")
                        :kind :normal
                        :policy (if (manifest-unauthenticated? (getf overrides :request))
                                    :public
                                    '(:authentication))
                        :contract (copy-seq "contracts/list-bookmarks")
                        :handler-factory *manifest-the-factory*)))
    (do ((rest overrides (cddr rest)))
        ((null rest) defaults)
      (setf (getf defaults (first rest)) (second rest)))))

(defun manifest-op-without (key &rest overrides)
  "A valid operation without KEY."
  (let ((op (apply #'manifest-op overrides)))
    (labels ((walk (rest result)
               (cond ((null rest) (nreverse result))
                     ((eq (first rest) key) (walk (cddr rest) result))
                     (t (walk (cddr rest) (list* (second rest) (first rest) result))))))
      (walk op '()))))

(defun manifest-data (&rest operations)
  (list :operations (copy-list operations)))

(defun manifest-circular (items)
  "A circular list of ITEMS (a non-empty list)."
  (let ((list (copy-list items)))
    (setf (cdr (last list)) list)
    list))

(defun manifest-outcome (data)
  "What READ-ROUTE-MANIFEST does with DATA, as data: (:OK MANIFEST),
(:MANIFEST-INVALID REASON POSITION), (:TEMPLATE-INVALID REASON POSITION), (:OTHER TYPE)
or :HUNG when it takes longer than five seconds."
  (handler-case
      (sb-ext:with-timeout 5
        (handler-case (list :ok (read-route-manifest data))
          (manifest-invalid (condition)
            (list :manifest-invalid (manifest-invalid-reason condition)
                  (manifest-invalid-position condition)))
          (template-invalid (condition)
            (list :template-invalid (template-invalid-reason condition)
                  (template-invalid-position condition)))
          (error (condition)
            (list :other (type-of condition)))))
    (sb-ext:timeout () :hung)))

(defun manifest-ok-manifest (data)
  "The manifest DATA reads to, or NIL."
  (let ((outcome (manifest-outcome data)))
    (and (consp outcome) (eq :ok (first outcome)) (second outcome))))

(defun manifest-refusal (data)
  "The outcome of DATA, which must be a MANIFEST-INVALID: (REASON POSITION)."
  (let ((outcome (manifest-outcome data)))
    (if (and (consp outcome) (eq :manifest-invalid (first outcome)))
        (rest outcome)
        outcome)))

(defun manifest-op-refusal (&rest overrides)
  "The refusal of one operation made with OVERRIDES, as the only operation."
  (manifest-refusal (manifest-data (apply #'manifest-op overrides))))

;;; Reading valid data

(define-test an-empty-manifest-is-read
  (let ((manifest (manifest-ok-manifest (list :operations '()))))
    (true (route-manifest? manifest))
    (is eq nil (manifest-operations manifest))))

(define-test a-valid-operation-is-read-with-all-its-fields
  (let* ((factory (lambda () 1))
         (manifest (manifest-ok-manifest
                    (manifest-data (manifest-op :method :patch :kind :administration
                                                :request '(:body :merge-patch)
                                                :policy '(:permission :admin)
                                                :operation-id "reader.markArticleRead"
                                                :contract "c"
                                                :handler-factory factory))))
         (operations (manifest-operations manifest))
         (operation (first operations)))
    (is = 1 (length operations))
    (true (operation? operation))
    (is eq :patch (operation-method operation))
    (is eq :administration (operation-kind operation))
    (is equal '(:permission :admin) (manifest-policy-data operation))
    (is string= "reader.markArticleRead" (operation-id operation))
    (is string= "c" (operation-contract operation))
    (is eq factory (operation-handler-factory operation))
    (true (route-template? (operation-template operation)))))

(define-test the-template-of-an-operation-keeps-its-text
  ;; waiting on paths.lisp
  (let ((operation (first (manifest-operations
                           (manifest-ok-manifest
                            (manifest-data (manifest-op :template "/locations/{location_id}/forecast")))))))
    (is string= "/locations/{location_id}/forecast"
        (template-string (operation-template operation)))))

(define-test the-keys-may-come-in-any-order
  (let* ((op (manifest-op))
         (reversed (reverse (let ((pairs '()))
                              (do ((rest op (cddr rest)))
                                  ((null rest) (nreverse pairs))
                                (push (list (first rest) (second rest)) pairs)))))
         (shuffled (reduce #'append reversed))
         (operation (first (manifest-operations
                            (manifest-ok-manifest (manifest-data shuffled))))))
    (is eq :get (operation-method operation))
    (is string= "archives.listBookmarks" (operation-id operation))
    (is eq :normal (operation-kind operation))
    (is equal '(:authentication) (manifest-policy-data operation))
    (is string= "contracts/list-bookmarks" (operation-contract operation))
    (is eq *manifest-the-factory* (operation-handler-factory operation))))

(define-test every-method-and-every-kind-is-accepted
  (dolist (method +route-methods+)
    (is eq method (operation-method
                   (first (manifest-operations
                           (manifest-ok-manifest
                            (manifest-data (manifest-op :method method
                                                        :request (if (eq method :patch)
                                                                     '(:body :merge-patch)
                                                                     '())))))))))
  (dolist (kind +route-kinds+)
    (is eq kind (operation-kind
                 (first (manifest-operations
                         (manifest-ok-manifest (manifest-data (manifest-op :kind kind)))))))))

(define-test the-method-and-kind-lists-are-those-of-the-records
  (is equal '(:get :head :post :put :patch :delete) +route-methods+)
  (is equal '(:normal :administration :non-json) +route-kinds+))

(define-test operations-keep-the-order-of-the-data
  (let* ((ids '("a.one" "a.two" "b.three" "a.four"))
         (manifest (manifest-ok-manifest
                    (apply #'manifest-data
                           (mapcar (lambda (id) (manifest-op :operation-id id)) ids)))))
    (is equal ids (mapcar #'operation-id (manifest-operations manifest)))))

(define-test the-handler-factory-is-kept-and-never-called
  (let* ((factory (manifest-factory))
         (manifest (manifest-ok-manifest
                    (manifest-data (manifest-op :handler-factory factory)
                                   (manifest-op :handler-factory factory
                                                :operation-id "a.other"))))
         (operations (manifest-operations manifest)))
    (true manifest)
    (is = 2 (length operations))
    (dolist (operation operations)
      (is eq factory (operation-handler-factory operation))
      (operation-method operation) (operation-template operation)
      (operation-id operation) (operation-kind operation)
      (operation-policy operation) (operation-contract operation))))

(define-test a-long-list-of-operations-is-read-without-exhausting-the-stack
  (let ((manifest (manifest-ok-manifest
                   (list :operations (make-list 50000 :initial-element (manifest-op))))))
    (is = 50000 (length (manifest-operations manifest)))))

;;; A refusal of the whole data

(define-test data-that-is-not-a-property-list-is-not-a-plist
  (dolist (data (list 5 "text" :operations 'symbol #\a (vector :operations nil)
                      (make-hash-table) #'car 1.5d0
                      '(:operations) '(:operations nil :extra)
                      '(1 nil) '("operations" nil) '(nil nil) '((:operations) nil)))
    (is equal '(:not-a-plist nil) (manifest-refusal data))))

(define-test dotted-and-circular-data-is-not-a-plist
  (is equal '(:not-a-plist nil) (manifest-refusal (list* :operations nil 5)))
  (is equal '(:not-a-plist nil) (manifest-refusal (cons :operations 5)))
  (is equal '(:not-a-plist nil) (manifest-refusal (list* :operations nil :x 5)))
  (is equal '(:not-a-plist nil) (manifest-refusal (manifest-circular '(:operations nil))))
  (is equal '(:not-a-plist nil) (manifest-refusal (manifest-circular '(:operations))))
  (is equal '(:not-a-plist nil) (manifest-refusal (manifest-circular (list :operations nil :a nil)))))

(define-test the-empty-list-is-a-plist-that-lacks-operations
  (is equal '(:missing-key nil) (manifest-refusal nil)))

(define-test a-top-level-key-other-than-operations-is-unknown
  (is equal '(:unknown-key nil) (manifest-refusal (list :operations '() :routes '())))
  (is equal '(:unknown-key nil) (manifest-refusal (list :routes '())))
  (is equal '(:unknown-key nil) (manifest-refusal (list :operations '() :mount "/api/v1/x"))))

(define-test a-missing-top-level-key-is-missing
  (is equal '(:missing-key nil) (manifest-refusal '())))

(define-test a-top-level-key-given-twice-is-a-duplicate
  (is equal '(:duplicate-key nil)
      (manifest-refusal (list :operations '() :operations '())))
  (is equal '(:duplicate-key nil)
      (manifest-refusal (list :operations (list (manifest-op)) :operations '()))))

(define-test the-top-level-structure-is-looked-at-before-the-keys
  (is equal '(:not-a-plist nil) (manifest-refusal (list :unknown 1 :operations)))
  (is equal '(:unknown-key nil) (manifest-refusal (list :unknown 1))))

(define-test an-operations-value-that-is-not-a-proper-list-is-refused
  (dolist (value (list 5 "text" :x 'symbol (vector (manifest-op)) (cons (manifest-op) 5)
                       (list* (manifest-op) (manifest-op) 5)
                       (manifest-circular (list (manifest-op)))
                       (manifest-circular (list (manifest-op) (manifest-op)))))
    (is equal '(:operations-not-a-list nil)
        (manifest-refusal (list :operations value)))))

(define-test a-very-long-dotted-list-of-operations-is-refused
  (let ((operations (make-list 100000 :initial-element (manifest-op))))
    (setf (cdr (last operations)) 5)
    (is equal '(:operations-not-a-list nil)
        (manifest-refusal (list :operations operations)))))

;;; Operations that are not property lists

(define-test an-operation-that-is-not-a-plist-is-refused-with-its-position
  (dolist (operation (list 5 "text" :get 'sym (vector 1)
                           '(:method) '(:method :get :template)
                           '(1 2) '("method" :get) '(nil :get)
                           (list* :method :get 5) (cons :method 5)
                           (manifest-circular (list :method :get))
                           (manifest-circular (list :method))))
    (is equal '(:not-a-plist 0) (manifest-refusal (manifest-data operation)))
    (is equal '(:not-a-plist 2)
        (manifest-refusal (manifest-data (manifest-op) (manifest-op) operation)))))

(define-test an-empty-operation-lacks-its-keys
  (is equal '(:missing-key 0) (manifest-refusal (list :operations (list nil)))))

(define-test a-circular-operation-does-not-hang
  (is equal '(:not-a-plist 1)
      (manifest-refusal (manifest-data (manifest-op) (manifest-circular (manifest-op))))))

(define-test a-circular-value-inside-an-operation-is-only-a-bad-value
  (is equal '(:bad-kind 0)
      (manifest-op-refusal :kind (manifest-circular '(:normal))))
  (is equal '(:bad-template 0)
      (manifest-op-refusal :template (manifest-circular '("/a")))))

;;; Keys of an operation

(define-test an-unknown-key-in-an-operation-is-refused
  (is equal '(:unknown-key 0) (manifest-refusal (manifest-data (append (manifest-op) '(:extra 1)))))
  (is equal '(:unknown-key 1)
      (manifest-refusal (manifest-data (manifest-op) (append '(:mount "/x") (manifest-op)))))
  (is equal '(:unknown-key 0)
      (manifest-refusal (manifest-data (append (manifest-op) (list :summary "x"))))))

(define-test every-missing-key-is-refused
  (dolist (key '(:method :template :operation-id :kind :policy :contract :handler-factory))
    (is equal '(:missing-key 0) (manifest-refusal (manifest-data (manifest-op-without key))))
    (is equal '(:missing-key 1)
        (manifest-refusal (manifest-data (manifest-op) (manifest-op-without key))))))

(define-test every-duplicated-key-is-refused
  (dolist (key '(:method :template :operation-id :kind :policy :contract :handler-factory))
    (let ((op (append (manifest-op) (list key (getf (manifest-op) key)))))
      (is equal '(:duplicate-key 0) (manifest-refusal (manifest-data op))))
    ;; a duplicate is a duplicate even when its second value is bad
    (let ((op (append (manifest-op) (list key 42))))
      (is equal '(:duplicate-key 0) (manifest-refusal (manifest-data op))))))

(define-test the-keys-of-one-operation-are-checked-in-the-order-unknown-missing-duplicate
  ;; unknown before missing
  (is equal '(:unknown-key 0)
      (manifest-refusal (manifest-data (append (manifest-op-without :kind) '(:extra 1)))))
  ;; missing before duplicate
  (is equal '(:missing-key 0)
      (manifest-refusal (manifest-data (append (manifest-op-without :kind) '(:method :get)))))
  ;; unknown before duplicate
  (is equal '(:unknown-key 0)
      (manifest-refusal (manifest-data (append (manifest-op) '(:extra 1 :method :get))))))

(define-test the-structure-of-an-operation-comes-before-its-keys
  (is equal '(:not-a-plist 0)
      (manifest-refusal (manifest-data (append (manifest-op) '(:extra)))))
  (is equal '(:not-a-plist 0)
      (manifest-refusal (manifest-data (append (manifest-op) '(1 2))))))

(define-test the-keys-come-before-the-values
  (is equal '(:unknown-key 0)
      (manifest-refusal (manifest-data (append (manifest-op :kind :bogus) '(:extra 1)))))
  (is equal '(:missing-key 0)
      (manifest-refusal (manifest-data (manifest-op-without :contract :kind :bogus))))
  (is equal '(:duplicate-key 0)
      (manifest-refusal (manifest-data (append (manifest-op :kind :bogus) '(:policy :other))))))

;;; The values

(define-test the-options-method-is-not-allowed
  (is equal '(:options-not-allowed 0) (manifest-op-refusal :method :options)))

(define-test any-other-method-is-bad
  (dolist (method (list :trace :connect :link :OPTIONSX nil t "get" "GET" :|get| 'get 5
                        '(:get) #\g))
    (is equal '(:bad-method 0) (manifest-op-refusal :method method))))

(define-test a-template-that-is-not-a-string-is-bad
  (dolist (template (list nil 5 :a 'sym '("/a") #(#\/ #\a) #\/ 1.5d0))
    (is equal '(:bad-template 0) (manifest-op-refusal :template template))))

(define-test a-template-the-parser-refuses-propagates-as-its-own-condition
  ;; waiting on paths.lisp
  (is equal '(:template-invalid :empty 0)
      (manifest-outcome (manifest-data (manifest-op :template ""))))
  (is equal '(:template-invalid :trailing-slash 0)
      (manifest-outcome (manifest-data (manifest-op :template "/a/"))))
  (is equal '(:template-invalid :includes-version-root 0)
      (manifest-outcome (manifest-data (manifest-op :template "/api/v1/x"))))
  (is equal '(:template-invalid :bad-literal 1)
      (manifest-outcome (manifest-data (manifest-op) (manifest-op :template "/A")))))

(define-test a-refused-template-says-which-operation-it-was-in
  (is equal '(:template-invalid :bad-literal 4)
      (manifest-outcome (manifest-data (manifest-op) (manifest-op) (manifest-op) (manifest-op)
                                       (manifest-op :template "/A") (manifest-op :template "/B"))))
  (is equal '(:template-invalid :wildcard 2)
      (manifest-outcome (manifest-data (manifest-op) (manifest-op) (manifest-op :template "/a/*"))))
  ;; called directly, there is no operation
  (let ((condition (handler-case (parse-route-template "/A")
                     (template-invalid (condition) condition))))
    (is eq :bad-literal (template-invalid-reason condition))
    (is eq nil (template-invalid-position condition)))
  ;; the reason is the parser's own, and the condition is a fresh one
  (let ((condition (handler-case (read-route-manifest
                                  (manifest-data (manifest-op :template "/a/{BadName}")))
                     (template-invalid (condition) condition))))
    (is eq :bad-parameter (template-invalid-reason condition))
    (is eql 0 (template-invalid-position condition)))
  ;; a bad template that is not a string is still the manifest's own refusal
  (is equal '(:manifest-invalid :bad-template 1)
      (manifest-outcome (manifest-data (manifest-op) (manifest-op :template 5)))))

(define-test the-template-condition-is-not-a-manifest-invalid
  ;; waiting on paths.lisp
  (let ((caught (handler-case (read-route-manifest (manifest-data (manifest-op :template "")))
                  (manifest-invalid () :manifest-invalid)
                  (template-invalid () :template-invalid))))
    (is eq :template-invalid caught)))

(defparameter *manifest-good-ids*
  '("archives.listBookmarks" "reader.markArticleRead" "a.b" "a1.c" "my-team.x9"
    "0.z" "a-b.c" "a--b.c" "a.bCD" "a.b1" "abc-123.fooBar9" "a.zZ"))

(defparameter *manifest-bad-ids*
  (list "listBookmarks" "archives.ListBookmarks" "archives.list_bookmarks"
        "Archives.list" "archives.list.all" "" "." "a." ".a" "a..b" "a.1x" "a.-x"
        "A.b" "a b.c" "a.b c" "a.b-c" "a_b.c" "a.b.c" " a.b" "a.b "
        "-.a" "a-.b" "-a.b" "a-.bC" "--.a" "-a-.b" "my-team-.x" "-my-team.x" "a.b
"
        "archives.listBookmarks." ".archives.list" "a.B" "a.Z9"
        (format nil "~Ca.b" (code-char #xe9)) (format nil "a.b~C" (code-char #xe9))
        (format nil "a.~Cb" (code-char #xe9)) (format nil "a.~C" (code-char #x430))
        (format nil "a.b~C" (code-char #xff21)) (format nil "~C.a" (code-char #xff41))
        (format nil "a.b~C" (code-char #x660)) (format nil "a~C.b" (code-char 0))))

(define-test the-operation-identifiers-of-the-docstring-and-their-neighbours
  (dolist (id *manifest-good-ids*)
    (let ((manifest (manifest-ok-manifest (manifest-data (manifest-op :operation-id id)))))
      (true manifest)
      (is string= id (operation-id (first (manifest-operations manifest))))))
  (dolist (id *manifest-bad-ids*)
    (is equal '(:bad-operation-id 0) (manifest-op-refusal :operation-id id))))

(define-test an-operation-identifier-that-is-not-a-string-is-bad
  (dolist (id (list nil :a "a.b" 5 'sym '(#\a #\. #\b) #\a))
    (unless (stringp id)
      (is equal '(:bad-operation-id 0) (manifest-op-refusal :operation-id id)))))

(define-test an-operation-identifier-may-be-a-string-with-a-fill-pointer
  (let ((id (make-array 10 :element-type 'character :fill-pointer 5 :adjustable t
                           :initial-contents "a.bXYZ.zzz")))
    (is string= "a.bXY" (operation-id (first (manifest-operations
                                              (manifest-ok-manifest
                                               (manifest-data (manifest-op :operation-id id)))))))))

(define-test a-kind-outside-the-list-is-bad
  (dolist (kind (list nil "normal" 'normal :other :normals :|normal| 5 '(:normal) t))
    (is equal '(:bad-kind 0) (manifest-op-refusal :kind kind))))

(define-test a-policy-must-be-a-form-that-can-be-evaluated
  ;; A keyword that nothing evaluates would leave the operation open.
  (dolist (policy (list nil "session" 'session 5 '(:session) t #\a :session-list :admin
                        :authentication '(:permission) '(:permission :root) '(:all-of)
                        '(:authentication . :x) '(:any-of (:authentication) :public)
                        (manifest-circular '(:authentication)) (vector :authentication)))
    (is equal '(:bad-policy 0) (manifest-op-refusal :policy policy)))
  (dolist (policy '((:authentication) (:permission :admin)
                    (:any-of (:session-principal) (:permission :admin))
                    (:all-of (:authentication) (:permission :admin))))
    (let ((operation (manifest-request-operation :policy policy)))
      (true (konbini.lib.identity:policy? (operation-policy operation)))
      (is equal policy (manifest-policy-data operation)))))

(define-test public-is-the-policy-of-an-unauthenticated-operation-and-of-no-other
  (is eq :public (operation-policy (manifest-request-operation
                                    :policy :public :request '(:authentication :none))))
  (is equal '(:bad-policy 0) (manifest-op-refusal :policy :public))
  (is equal '(:bad-policy 0)
      (manifest-op-refusal :policy '(:authentication) :request '(:authentication :none))))

(define-test the-principal-of-an-operation-is-any-or-a-session
  (is eq :any (operation-principal (manifest-request-operation)))
  (is eq :any (operation-principal (manifest-request-operation :request '(:principal :any))))
  (is eq :session (operation-principal
                   (manifest-request-operation :request '(:principal :session))))
  (dolist (request '((:principal :api-token) (:principal nil) (:principal "session")
                     (:principal :session :principal :session)
                     (:authentication :none :principal :session)))
    (is equal '(:bad-request-declaration 0) (manifest-op-refusal :request request) "~S" request)))

(defun manifest-ruled (rules &rest request)
  "The :REQUEST declaration of RULES for a token, with REQUEST besides."
  (append request (list :token-refused-when rules)))

(define-test the-rules-of-adr-0014-for-a-token-are-read-as-written
  (is equal '() (operation-token-rules (manifest-request-operation)))
  (is equal '() (operation-token-rules (manifest-request-operation
                                        :request (manifest-ruled '()))))
  ;; each row of "Operations that require a session" that is not "Always"
  (dolist (row '((:post "/subjects" :json (((:member-contains "permissions" "admin"))))
                 (:patch "/subjects/{subject_id}" :merge-patch
                  (((:member-contains "permissions" "admin"))
                   ((:own-subject "subject_id") (:member-present "login_name"))
                   ((:own-subject "subject_id") (:member-present "permissions"))))
                 (:put "/subjects/{subject_id}/state" :json
                  (((:member-equals "state" "active")) ((:own-subject "subject_id"))))
                 (:delete "/subjects/{subject_id}/sessions/{session_id}" :none
                  (((:own-subject "subject_id"))))))
    (destructuring-bind (method template body rules) row
      (let* ((given (copy-tree rules))
             (operation (manifest-request-operation
                         :method method :template template
                         :request (manifest-ruled given :body body))))
        (is equal rules (operation-token-rules operation) "~A ~A" method template)
        ;; the manifest keeps its own copy, and answers a fresh one
        (setf (first (first (first given))) :changed)
        (setf (first (first (first (operation-token-rules operation)))) :changed)
        (is equal rules (operation-token-rules operation) "~A ~A" method template)))))

(define-test a-rule-for-a-token-shares-no-string-with-the-data
  (let* ((name (copy-seq "state"))
         (value (copy-seq "active"))
         (parameter (copy-seq "x"))
         (operation (manifest-request-operation
                     :method :put :template "/a/{x}"
                     :request (list :body :json
                                    :token-refused-when
                                    (list (list (list :member-equals name value))
                                          (list (list :own-subject parameter)))))))
    (flet ((unchanged ()
             (is equal '(((:member-equals "state" "active")) ((:own-subject "x")))
                 (operation-token-rules operation))))
      (setf (char name 0) #\z (char value 0) #\z (char parameter 0) #\z)
      (unchanged)
      ;; nor what a reader answered with the manifest
      (setf (char (third (first (first (operation-token-rules operation)))) 0) #\z)
      (unchanged))))

(define-test a-rule-for-a-token-names-the-callers-subject-once
  ;; a caller has one subject: no row of ADR 0014 compares two parameters with it
  (dolist (rule '(((:own-subject "x") (:own-subject "y"))
                  ((:own-subject "x") (:member-present "a") (:own-subject "x"))))
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method :put :template "/a/{x}/{y}"
                             :request (manifest-ruled (list rule) :body :json))
        "~S" rule))
  ;; two rules may each name it
  (true (manifest-request-operation
         :method :put :template "/a/{x}/{y}"
         :request (manifest-ruled '(((:own-subject "x")) ((:own-subject "y")))))))

(define-test a-rule-for-a-token-that-cannot-be-evaluated-is-refused
  (flet ((refused (request &optional (template "/a/{x}"))
           (is equal '(:bad-request-declaration 0)
               (manifest-op-refusal :method :put :template template :request request)
               "~S" request)))
    (dolist (rules (list :own "x" '(()) '((:own-subject "x")) '((("own-subject" "x")))
                         '(((:own-subject))) '(((:own-subject "y"))) '(((:own-subject "x" "z")))
                         '(((:own-subject x))) '(((:member-present))) '(((:member-present "")))
                         '(((:member-present "a" "b"))) '(((:member-equals "a")))
                         '(((:member-equals "a" ""))) '(((:member-equals "a" 1)))
                         '(((:member-contains "a" "b" "c"))) '(((:member-absent "a")))
                         '(((:member-present "a") . :tail)) '(((:member-present "a")) . :tail)
                         (manifest-circular '(((:member-present "a"))))))
      ;; the property list prints a circular list for ever: name it only
      (is equal '(:bad-request-declaration 0)
          (manifest-op-refusal :method :put :template "/a/{x}"
                               :request (manifest-ruled rules :body :json))))
    ;; a clause that names a member needs a body
    (refused (manifest-ruled '(((:member-present "a")))))
    (refused (manifest-ruled '(((:own-subject "x")) ((:own-subject "x") (:member-present "a")))))
    ;; and a rule a principal it can refuse
    (refused (manifest-ruled '(((:own-subject "x"))) :authentication :none))
    (refused (manifest-ruled '(((:own-subject "x"))) :principal :session))
    (refused (append (manifest-ruled '(((:own-subject "x"))))
                     (manifest-ruled '(((:own-subject "x"))))))
    (refused (manifest-ruled '(((:own-subject "x")))) "/a"))
  (true (manifest-request-operation :method :put :template "/a/{x}"
                                    :request (manifest-ruled '(((:own-subject "x")))))))

(define-test a-budget-has-one-of-two-places-and-needs-a-body
  (is eq :none (operation-budget (manifest-request-operation)))
  (flet ((request (authentication budget)
           (list :authentication authentication :body :json :budget budget)))
    (dolist (row '((:none :none) (:none :after-parse)
                   (:required :none) (:required :after-parse) (:required :after-validation)))
      (is eq (second row)
          (operation-budget (manifest-request-operation :method :post
                                                        :request (apply #'request row)))
          "~S" row))
    ;; ADR 0018, "Unauthenticated mutating operations": before any other validation
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method :post :request (request :none :after-validation))))
  (dolist (request '((:budget :after-parse) (:budget :after-validation)
                     (:body :json :budget t) (:body :json :budget nil)
                     (:body :json :budget "after-parse") (:body :json :budget :before-parse)
                     (:body :json :budget :after-parse :budget :after-parse)))
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method :post :request request) "~S" request)))

(define-test a-policy-that-refuses-every-token-needs-the-principal-fact
  ;; else the document offers a token that is never taken (ADR 0008)
  (dolist (policy '((:session-principal)
                    (:all-of (:authentication) (:session-principal))
                    (:any-of (:session-principal) (:all-of (:session-principal)
                                                   (:permission :admin)))))
    (is equal '(:bad-policy 0) (manifest-op-refusal :policy policy) "~S" policy)
    (is eq :session (operation-principal
                     (manifest-request-operation :policy policy
                                                 :request '(:principal :session)))
        "~S" policy))
  (true (manifest-request-operation
         :policy '(:any-of (:session-principal) (:permission :admin)))))

(define-test an-operation-allows-a-context-by-its-principal-and-its-policy
  (flet ((allowed (policy principal)
           ;; for a session, a session that holds admin, a token, a token that does
           (let ((operation (manifest-request-operation
                             :policy policy :request (list :principal principal))))
             (mapcar (lambda (parts)
                       (operation-allows?
                        operation
                        (konbini.lib.identity.fixture:fixture-request-context
                         :principal-kind (first parts) :permissions (rest parts))))
                     '((:session) (:session :admin) (:api-token) (:api-token :admin))))))
    (is equal '(t t t t) (allowed '(:authentication) :any))
    (is equal '(t t nil nil) (allowed '(:authentication) :session))
    (is equal '(nil t nil t) (allowed '(:permission :admin) :any))
    (is equal '(nil t nil nil) (allowed '(:permission :admin) :session))
    (is equal '(t t nil t)
        (allowed '(:any-of (:session-principal) (:permission :admin)) :any)))
  (let ((public (manifest-request-operation :request '(:authentication :none)))
        (context (konbini.lib.identity.fixture:fixture-request-context)))
    (fail (operation-allows? public context) 'type-error)
    (fail (operation-allows? (manifest-request-operation) nil) 'type-error)
    (fail (operation-allows? nil context) 'type-error)))

(define-test a-contract-must-be-a-string-that-is-not-empty
  (dolist (contract (list "" nil :a 5 'sym '("a") #\a (make-string 0)
                          (make-array 3 :element-type 'character :fill-pointer 0
                                        :initial-element #\a)))
    (is equal '(:bad-contract 0) (manifest-op-refusal :contract contract)))
  (dolist (contract (list "x" " " "contracts/a b" (string #\Newline)))
    (is string= contract
        (operation-contract
         (first (manifest-operations
                 (manifest-ok-manifest (manifest-data (manifest-op :contract contract)))))))))

(define-test a-handler-factory-must-be-a-function
  (dolist (factory (list nil 'car :car "car" 5 '(lambda ()) t #\a (vector)))
    (is equal '(:bad-handler-factory 0) (manifest-op-refusal :handler-factory factory)))
  (dolist (factory (list #'car (lambda ()) *manifest-the-factory*))
    (is eq factory
        (operation-handler-factory
         (first (manifest-operations
                 (manifest-ok-manifest (manifest-data (manifest-op :handler-factory factory)))))))))

(define-test the-position-is-that-of-the-operation-at-fault
  (is equal '(:bad-kind 3)
      (manifest-refusal (manifest-data (manifest-op) (manifest-op) (manifest-op)
                                       (manifest-op :kind :bogus) (manifest-op))))
  (is equal '(:bad-method 1)
      (manifest-refusal (manifest-data (manifest-op) (manifest-op :method :trace)))))

(define-test operations-are-looked-at-from-the-first
  (is equal '(:bad-kind 0)
      (manifest-refusal (manifest-data (manifest-op :kind :bogus) 5)))
  (is equal '(:bad-kind 0)
      (manifest-refusal (manifest-data (manifest-op :kind :bogus) (manifest-op :method :options))))
  (is equal '(:bad-kind 1)
      (manifest-refusal (manifest-data (manifest-op) (manifest-op :kind :bogus) (manifest-op-without :kind))))
  (is equal '(:missing-key 1)
      (manifest-refusal (manifest-data (manifest-op) (manifest-op-without :kind)
                                       (manifest-op :kind :bogus)))))

(defparameter *manifest-bad-values*
  '((:method :trace :bad-method)
    (:template 5 :bad-template)
    (:operation-id "nope" :bad-operation-id)
    (:kind :bogus :bad-kind)
    (:policy nil :bad-policy)
    (:contract "" :bad-contract)
    (:handler-factory nil :bad-handler-factory))
  "Each key of an operation in the order of checking, a bad value, and the
reason it gives.")

(define-test the-values-of-one-operation-are-checked-in-the-order-of-the-docstring
  (let ((count 0))
    (manifest-over-pairs
     *manifest-bad-values*
     (lambda (earlier later)
       (incf count)
       (is equal (list (third earlier) 0)
           (manifest-op-refusal (first earlier) (second earlier)
                                (first later) (second later)))
       (is equal (list (third earlier) 0)
           (manifest-refusal
            (manifest-data (manifest-reverse-pairs
                            (manifest-op (first earlier) (second earlier)
                                         (first later) (second later))))))))
    (is = 21 count)))

(defun manifest-reverse-pairs (plist)
  "A fresh property list with the pairs of PLIST in the opposite order."
  (labels ((walk (rest result)
             (if (null rest)
                 result
                 (walk (cddr rest) (list* (first rest) (second rest) result)))))
    (walk plist '())))

(defun manifest-over-pairs (items function)
  "Call FUNCTION on every pair (EARLIER LATER) of ITEMS, EARLIER before LATER."
  (maplist (lambda (tail)
             (dolist (later (rest tail))
               (funcall function (first tail) later)))
           items))

(define-test the-method-is-checked-before-the-template-parser-runs
  (is equal '(:bad-method 0) (manifest-op-refusal :method :trace :template ""))
  (is equal '(:options-not-allowed 0) (manifest-op-refusal :method :options :template "/a/")))

(define-test a-refused-template-comes-before-the-later-values
  ;; waiting on paths.lisp
  (is equal '(:template-invalid :empty 0)
      (manifest-outcome (manifest-data (manifest-op :template "" :operation-id "x"
                                                    :kind :bogus :policy nil
                                                    :contract "" :handler-factory nil)))))

(define-test a-non-string-template-comes-before-a-bad-identifier
  (is equal '(:bad-template 0) (manifest-op-refusal :template 5 :operation-id "x")))

;;; Fresh strings and fresh lists

(define-test the-strings-are-copies-of-the-data
  (let* ((id (copy-seq "archives.listBookmarks"))
         (contract (copy-seq "contracts/a"))
         (template (copy-seq "/bookmarks"))
         (manifest (manifest-ok-manifest
                    (manifest-data (manifest-op :operation-id id :contract contract
                                                :template template))))
         (operation (first (manifest-operations manifest))))
    (fill id #\z)
    (fill contract #\z)
    (fill template #\z)
    (is string= "archives.listBookmarks" (operation-id operation))
    (is string= "contracts/a" (operation-contract operation))
    (is string= "/bookmarks" (template-string (operation-template operation))))) ; waiting on paths.lisp

(define-test the-id-and-contract-copy-needs-no-paths
  (let* ((id (copy-seq "archives.listBookmarks"))
         (contract (copy-seq "contracts/a"))
         (operation (first (manifest-operations
                            (manifest-ok-manifest
                             (manifest-data (manifest-op :operation-id id :contract contract)))))))
    (fill id #\z)
    (fill contract #\z)
    (is string= "archives.listBookmarks" (operation-id operation))
    (is string= "contracts/a" (operation-contract operation))))

(define-test changing-the-data-as-a-whole-afterwards-changes-nothing
  (let* ((op (manifest-op))
         (data (manifest-data op))
         (manifest (manifest-ok-manifest data))
         (operation (first (manifest-operations manifest))))
    (setf (getf op :kind) :administration
          (getf op :method) :delete
          (getf op :policy) :other)
    (setf (cdr data) nil
          (first data) :junk)
    (is eq :normal (operation-kind operation))
    (is eq :get (operation-method operation))
    (is equal '(:authentication) (manifest-policy-data operation))
    (is = 1 (length (manifest-operations manifest)))))

(define-test the-readers-return-fresh-strings-each-time
  (let* ((operation (first (manifest-operations
                            (manifest-ok-manifest (manifest-data (manifest-op))))))
         (id (operation-id operation))
         (contract (operation-contract operation)))
    (true (stringp id))
    (true (stringp contract))
    (false (eq id (operation-id operation)))
    (false (eq contract (operation-contract operation)))
    (fill id #\z)
    (fill contract #\z)
    (is string= "archives.listBookmarks" (operation-id operation))
    (is string= "contracts/list-bookmarks" (operation-contract operation))))

(define-test the-list-of-operations-is-fresh-each-time
  (let* ((manifest (manifest-ok-manifest
                    (manifest-data (manifest-op :operation-id "a.one")
                                   (manifest-op :operation-id "a.two"))))
         (first-list (manifest-operations manifest)))
    (false (eq first-list (manifest-operations manifest)))
    (is equal (mapcar #'operation-id first-list)
        (mapcar #'operation-id (manifest-operations manifest)))
    (setf (first first-list) 'junk)
    (setf (rest first-list) nil)
    (is equal '("a.one" "a.two") (mapcar #'operation-id (manifest-operations manifest)))
    (true (every #'operation? (manifest-operations manifest)))))

(define-test the-operations-themselves-are-the-same-values-each-time
  (let ((manifest (manifest-ok-manifest (manifest-data (manifest-op)))))
    (is eq (first (manifest-operations manifest)) (first (manifest-operations manifest)))))

(define-test the-two-manifests-of-one-datum-share-nothing-mutable
  (let* ((data (manifest-data (manifest-op)))
         (one (manifest-ok-manifest data))
         (two (manifest-ok-manifest data)))
    (false (eq one two))
    (false (eq (first (manifest-operations one)) (first (manifest-operations two))))
    (false (eq (operation-id (first (manifest-operations one)))
               (operation-id (first (manifest-operations two)))))))

;;; Types

(define-test the-predicates-answer-only-for-their-own-type
  (let* ((manifest (manifest-ok-manifest (manifest-data (manifest-op))))
         (operation (first (manifest-operations manifest))))
    (true (route-manifest? manifest))
    (false (route-manifest? operation))
    (false (route-manifest? nil))
    (false (route-manifest? (manifest-data (manifest-op))))
    (true (operation? operation))
    (false (operation? manifest))
    (false (operation? (manifest-op)))
    (false (operation? nil))))

(define-test the-readers-signal-a-type-error-for-anything-but-an-operation
  (let ((manifest (manifest-ok-manifest (manifest-data (manifest-op)))))
    (dolist (reader (list #'operation-method #'operation-template #'operation-id
                          #'operation-kind #'operation-policy #'operation-contract
                          #'operation-handler-factory #'operation-authentication
                          #'operation-principal
                          #'operation-token-rules #'operation-budget
                          #'operation-validator #'operation-body
                          #'operation-idempotency-key))
      (dolist (value (list nil 5 "text" :a manifest (manifest-op) '(1)))
        (is eq :type-error (handler-case (funcall reader value)
                             (type-error () :type-error)))))))

(define-test manifest-operations-signals-a-type-error-for-anything-but-a-manifest
  (let ((operation (first (manifest-operations
                           (manifest-ok-manifest (manifest-data (manifest-op)))))))
    (dolist (value (list nil 5 "text" :a operation (manifest-data (manifest-op))))
      (is eq :type-error (handler-case (manifest-operations value)
                           (type-error () :type-error))))))

(define-test the-values-have-no-setters
  (dolist (name '(operation-method operation-template operation-id operation-kind
                  operation-policy operation-contract operation-handler-factory
                  manifest-operations))
    (false (fboundp (list 'setf name)))))

;;; Properties

(defun manifest-gen-id ()
  "A generator of valid operation identifiers (as strings)."
  (let ((prefix (gen-list (gen-choice "abcxyz0189-") 5))
        (head (gen-choice "abcxyz"))
        (tail (gen-list (gen-choice "abcxyzABCXYZ0189") 6)))
    (lambda (source)
      (concatenate 'string
                   ;; a prefix neither begins nor ends with a hyphen
                   (coerce (cons (funcall (gen-choice "abc0") source)
                                 (append (funcall prefix source)
                                         (list (funcall (gen-choice "abc0") source))))
                           'string)
                   "."
                   (string (funcall head source))
                   (coerce (funcall tail source) 'string)))))

(defparameter *manifest-templates*
  '("/bookmarks" "/bookmarks/{bookmark_id}" "/sessions/current"
    "/locations/{location_id}/forecast" "/a-b/c9"))

(defun manifest-gen-field-set ()
  "A generator of the fields of one valid operation, as a list: method, template,
id, kind, policy, contract, key-order rotation, reverse?."
  (let ((generators (list (gen-choice +route-methods+)
                          (gen-choice *manifest-templates*)
                          (manifest-gen-id)
                          (gen-choice +route-kinds+)
                          (gen-choice '((:authentication) (:permission :admin)
                                        (:any-of (:session-principal) (:permission :admin))))
                          (lambda (source) (concatenate 'string "c" (funcall (gen-text 6) source)))
                          (gen-integer 0 6)
                          (gen-choice '(t nil)))))
    (lambda (source)
      (mapcar (lambda (generator) (funcall generator source)) generators))))

(defun manifest-fields-op (fields factory)
  "The operation plist of FIELDS (an item list of MANIFEST-GEN-FIELD-SET)
with its pairs rotated and perhaps reversed, with fresh strings."
  (destructuring-bind (method template id kind policy contract rotation reverse?) fields
    (let* ((pairs (list (list :method method) (list :template (copy-seq template))
                        (list :operation-id (copy-seq id)) (list :kind kind)
                        (list :policy policy) (list :contract (copy-seq contract))
                        (list :handler-factory factory)
                        ;; a PATCH declares its media type (ADR 0003, "Merge Patch")
                        (list :request (if (eq method :patch) '(:body :merge-patch) '()))))
           (rotated (append (nthcdr rotation pairs) (subseq pairs 0 rotation))))
      (reduce #'append (if reverse? (reverse rotated) rotated)))))

(define-test valid-manifests-read-back-with-the-same-fields
  (let ((empty 0) (several 0))
    (true (check-property
           "a valid manifest reads back"
           (gen-list (manifest-gen-field-set) 4)
           (lambda (field-sets)
             (if field-sets (incf several) (incf empty))
             (let* ((factories (mapcar (lambda (fields)
                                         (declare (ignore fields))
                                         (manifest-factory))
                                       field-sets))
                    (data (list :operations
                                (mapcar #'manifest-fields-op field-sets factories)))
                    (manifest (manifest-ok-manifest data))
                    (operations (and manifest (manifest-operations manifest))))
               (and manifest
                    (= (length field-sets) (length operations))
                    (every (lambda (fields factory operation)
                             (destructuring-bind (method template id kind policy contract
                                                  rotation reverse?)
                                 fields
                               (declare (ignore template rotation reverse?))
                               (and (eq method (operation-method operation))
                                    (string= id (operation-id operation))
                                    (eq kind (operation-kind operation))
                                    (equal policy (manifest-policy-data operation))
                                    (string= contract (operation-contract operation))
                                    (eq factory (operation-handler-factory operation)))))
                           field-sets factories operations))))
           :cases 300))
    (true (plusp empty))
    (true (plusp several))))

(define-test valid-manifests-read-back-their-template-text
  ;; waiting on paths.lisp
  (true (check-property
         "a valid manifest keeps template text"
         (gen-list (manifest-gen-field-set) 4)
         (lambda (field-sets)
           (let* ((manifest (manifest-ok-manifest
                             (list :operations
                                   (mapcar (lambda (fields)
                                             (manifest-fields-op fields *manifest-the-factory*))
                                           field-sets)))))
             (and manifest
                  (equal (mapcar #'second field-sets)
                         (mapcar (lambda (operation) (template-string (operation-template operation)))
                                 (manifest-operations manifest))))))
         :cases 100)))

(defun manifest-mutate-id (id kind)
  "A bad identifier made from the valid ID by one of eight mutations."
  (let ((dot (position #\. id)))
    (ecase kind
      (0 (concatenate 'string (subseq id 0 (1+ dot))
                      (string-upcase (subseq id (1+ dot) (+ 2 dot))) (subseq id (+ 2 dot))))
      (1 (concatenate 'string (subseq id 0 (1+ dot)) "1" (subseq id (1+ dot))))
      (2 (concatenate 'string id ".x"))
      (3 (remove #\. id))
      (4 (concatenate 'string (subseq id 0 (1+ dot)) "_" (subseq id (1+ dot))))
      (5 (subseq id dot))
      (6 (subseq id 0 (1+ dot)))
      (7 (concatenate 'string (subseq id 0 dot) "_" (subseq id dot))))))

(define-test one-field-of-a-valid-operation-made-bad-gives-that-fields-reason
  (let ((taken (make-hash-table)))
    (true (check-property
           "a bad field is refused with its reason"
           (gen-tuple (gen-integer 0 6) (gen-integer 0 7) (gen-integer 0 2)
                      (manifest-gen-field-set) (gen-text 6))
           (lambda (items)
             (destructuring-bind (field variant position fields text) items
               (let* ((reason (third (nth field *manifest-bad-values*)))
                      (key (first (nth field *manifest-bad-values*)))
                      (bad (ecase key
                             (:method (nth (mod variant 4) (list :options :trace "get" nil)))
                             (:template (nth (mod variant 4) (list 5 nil :a '("/a"))))
                             (:operation-id (manifest-mutate-id (second (member :operation-id
                                                                                 (manifest-fields-op fields nil)))
                                                                variant))
                             (:kind (if (evenp variant) text (nth (mod variant 4) (list nil :other 5 'normal))))
                             (:policy (nth (mod variant 4) (list nil "x" 'sym 5)))
                             (:contract (nth (mod variant 4) (list "" nil :a 5)))
                             (:handler-factory (nth (mod variant 4) (list nil 'car "f" 5)))))
                      (expected (if (and (eq key :method) (eq bad :options))
                                    :options-not-allowed
                                    reason))
                      (bad-op (let ((op (manifest-fields-op fields *manifest-the-factory*)))
                                (setf (getf op key) bad)
                                op))
                      (operations (append (manifest-copies position
                                                      (manifest-fields-op fields *manifest-the-factory*))
                                          (list bad-op)
                                          (list (manifest-fields-op fields *manifest-the-factory*)))))
                 (incf (gethash key taken 0))
                 (equal (list expected position)
                        (manifest-refusal (list :operations operations))))))
           :cases 500))
    (dolist (entry *manifest-bad-values*)
      (true (plusp (gethash (first entry) taken 0))))))

(defun manifest-copies (count item)
  "A fresh list of COUNT copies of ITEM."
  (make-list count :initial-element item))

(defun manifest-reference-id? (string)
  "An independent statement of the identifier rule, by splitting at dots."
  (let* ((pieces (do ((start 0 (1+ end))
                      (end (position #\. string) (position #\. string :start (1+ end)))
                      (pieces '() (cons (subseq string start end) pieces)))
                     ((null end) (reverse (cons (subseq string start) pieces)))))
         (prefix (first pieces))
         (name (second pieces)))
    (and (= 2 (length pieces))
         (plusp (length prefix))
         (every (lambda (c) (find c "abcdefghijklmnopqrstuvwxyz0123456789-")) prefix)
         (char/= #\- (char prefix 0))
         (char/= #\- (char prefix (1- (length prefix))))
         (plusp (length name))
         (find (char name 0) "abcdefghijklmnopqrstuvwxyz")
         (every (lambda (c) (find c "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"))
                name))))

(define-test operation-identifiers-agree-with-an-independent-checker
  (let ((accepted 0) (refused 0))
    (true (check-property
           "operation ids against the reference"
           (gen-list (gen-choice '(#\a #\b #\9 #\- #\. #\A #\_)) 7)
           (lambda (characters)
             (let* ((id (coerce characters 'string))
                    (outcome (manifest-outcome
                              (manifest-data (manifest-op :operation-id (copy-seq id)))))
                    (expected (manifest-reference-id? id)))
               (if expected (incf accepted) (incf refused))
               (if expected
                   (eq :ok (first outcome))
                   (equal '(:manifest-invalid :bad-operation-id 0) outcome))))
           :cases 2000))
    (true (plusp accepted))
    (true (plusp refused))))

(defun manifest-junk (kind numbers)
  "Data of one of ten shapes, made from NUMBERS (a list of small integers)."
  (let ((atoms (list 5 "s" :operations :method nil t 'sym #\a (manifest-op))))
    (flet ((pick (n) (nth (mod n (length atoms)) atoms)))
      (ecase kind
        (0 (pick (or (first numbers) 0)))
        (1 (mapcar #'pick numbers))
        (2 (list :operations (mapcar #'pick numbers)))
        (3 (list :operations (mapcar (lambda (n) (if (evenp n) (manifest-op) (pick n))) numbers)))
        (4 (list* :operations (mapcar #'pick numbers) 5))
        (5 (if numbers (manifest-circular (mapcar #'pick numbers)) nil))
        (6 (list :operations (if numbers (manifest-circular (mapcar #'pick numbers)) nil)))
        (7 (list :operations (cons (manifest-circular (list :method :get)) (mapcar #'pick numbers))))
        (8 (list :operations
                 (mapcar (lambda (n)
                           (let ((op (manifest-op)))
                             (when (oddp n) (setf (getf op (nth (mod n 7) '(:method :template :operation-id :kind :policy :contract :handler-factory)))
                                                  (pick n)))
                             op))
                         numbers)))
        (9 (list :operations (list (append (manifest-op) (mapcar #'pick numbers)))))))))

(define-test no-data-gives-an-untyped-condition-or-a-hang
  (let ((shapes (make-hash-table)) (outcomes (make-hash-table)))
    (true (check-property
           "arbitrary data gives only the typed conditions"
           (gen-tuple (gen-integer 0 9) (gen-list (gen-integer 0 40) 5))
           (lambda (items)
             (destructuring-bind (kind numbers) items
               (let ((outcome (manifest-outcome (manifest-junk kind numbers))))
                 (incf (gethash kind shapes 0))
                 (incf (gethash (if (consp outcome) (first outcome) outcome) outcomes 0))
                 (and (consp outcome)
                      (member (first outcome) '(:ok :manifest-invalid :template-invalid))
                      t))))
           :cases 1500))
    (dotimes (kind 10)
      (true (plusp (gethash kind shapes 0))))
    (true (plusp (gethash :ok outcomes 0)))
    (true (plusp (gethash :manifest-invalid outcomes 0)))))
;;; The request declaration (WP8)

(defun manifest-request-operation (&rest overrides)
  "The one operation of the manifest of an operation made with OVERRIDES."
  (first (manifest-operations (manifest-ok-manifest (manifest-data (apply #'manifest-op overrides))))))

(defun manifest-request-values (operation)
  (list (operation-authentication operation) (operation-validator operation)
        (operation-body operation) (operation-idempotency-key operation)))

(define-test a-manifest-without-request-has-the-defaults
  (is equal '(:required :none :none :none)
      (manifest-request-values (manifest-request-operation)))
  (is equal '(:required :none :none :none)
      (manifest-request-values (manifest-request-operation :request '())))
  ;; a PATCH that says nothing of a body is refused (ADR 0003, "Merge Patch")
  (is equal '(:bad-request-declaration 0) (manifest-op-refusal :method :patch))
  (is equal '(:bad-request-declaration 0) (manifest-op-refusal :method :patch :request '()))
  (is equal '(:bad-request-declaration 0)
      (manifest-op-refusal :method :patch :request '(:validator :required))))

(define-test every-value-of-every-request-key-is-read
  (dolist (case '((:authentication :none) (:authentication :required)
                  (:validator :required) (:validator :none)
                  (:body :json) (:body :none)
                  (:idempotency-key :accepted) (:idempotency-key :none)))
    (let ((values (manifest-request-values
                   (manifest-request-operation :method :post :request case))))
      (is eq (second case)
          (nth (position (first case) '(:authentication :validator :body :idempotency-key))
               values))))
  (is equal '(:required :required :merge-patch :accepted)
      (manifest-request-values
       (manifest-request-operation :method :patch
                                   :request '(:idempotency-key :accepted :body :merge-patch
                                              :validator :required :authentication :required))))
  (is equal '(:none :required :merge-patch :none)
      (manifest-request-values
       (manifest-request-operation :method :patch
                                   :request '(:body :merge-patch :validator :required
                                              :authentication :none)))))

(define-test an-unauthenticated-operation-takes-no-idempotency-key
  (is equal '(:bad-request-declaration 0)
      (manifest-op-refusal :method :post
                           :request '(:authentication :none :idempotency-key :accepted)))
  (is equal '(:bad-request-declaration 0)
      (manifest-op-refusal :method :post
                           :request '(:idempotency-key :accepted :authentication :none
                                      :body :json)))
  ;; the neighbours are fine
  (is equal '(:none :none :json :none)
      (manifest-request-values
       (manifest-request-operation :method :post
                                   :request '(:authentication :none :body :json))))
  (is equal '(:none :none :json :none)
      (manifest-request-values
       (manifest-request-operation :method :post
                                   :request '(:authentication :none :idempotency-key :none
                                              :body :json))))
  (is equal '(:required :none :json :accepted)
      (manifest-request-values
       (manifest-request-operation :method :post
                                   :request '(:authentication :required
                                              :idempotency-key :accepted :body :json)))))

(define-test a-patch-operation-must-declare-merge-patch-however-the-request-is-written
  (dolist (request (list nil '() '(:body :none) '(:body :json) '(:validator :required)
                         '(:idempotency-key :accepted) '(:authentication :none)))
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method :patch :request request)))
  (is equal '(:bad-request-declaration 1)
      (manifest-refusal (manifest-data (manifest-op :method :patch :request '(:body :merge-patch)
                                                    :template "/a")
                                       (manifest-op-without :request :method :patch
                                                            :template "/b"
                                                            :operation-id "archives.other"))))
  (is eq :merge-patch (operation-body (manifest-request-operation
                                       :method :patch :request '(:body :merge-patch)))))

(define-test a-fault-of-the-request-declaration-is-bad-request-declaration
  (dolist (request (list 5 :json "x" '(:body) '(:body :json :validator) '(1 2)
                         '(:flavour :json) '(:body :json :body :json)
                         '(:body :xml) '(:authentication :maybe) '(:validator :optional)
                         '(:idempotency-key :required) '(:body "json")
                         (cons :body :json) (manifest-circular '(:body :json))))
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method :post :request request)))
  ;; a value outside its set, whatever it is
  (dolist (key '(:authentication :validator :body :idempotency-key))
    (dolist (value (list :maybe :other nil "none" 1 '(:none)))
      (is equal '(:bad-request-declaration 0)
          (manifest-op-refusal :method :post :request (list key value)))))
  ;; a duplicate is one even when both values are good
  (is equal '(:bad-request-declaration 0)
      (manifest-op-refusal :method :post :request '(:validator :none :validator :none)))
  (is equal '(:bad-request-declaration 3)
      (manifest-refusal (manifest-data (manifest-op) (manifest-op) (manifest-op)
                                       (manifest-op :request 5)))))

(define-test the-body-must-fit-the-method
  (dolist (method '(:get :head))
    (dolist (body '(:json :merge-patch))
      (is equal '(:bad-request-declaration 0)
          (manifest-op-refusal :method method :request (list :body body))))
    (is eq :none (operation-body (manifest-request-operation :method method
                                                             :request '(:body :none)))))
  (dolist (body '(:none :json))
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method :patch :request (list :body body))))
  (dolist (method '(:post :put :delete :get :head))
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method method :request '(:body :merge-patch))))
  (is eq :merge-patch (operation-body (manifest-request-operation
                                       :method :patch :request '(:body :merge-patch))))
  (dolist (method '(:post :put :delete))
    (is eq :json (operation-body (manifest-request-operation
                                  :method method :request '(:body :json))))))

(define-test the-request-declaration-is-checked-after-the-seven-values
  (dolist (later *manifest-bad-values*)
    (is equal (list (third later) 0)
        (manifest-op-refusal (first later) (second later) :request 5)))
  (is equal '(:bad-handler-factory 0)
      (manifest-op-refusal :handler-factory nil :request '(:body :xml))))

(define-test the-request-key-is-an-optional-eighth-key
  (is equal '(:duplicate-key 0)
      (manifest-refusal (manifest-data (append (manifest-op :request '())
                                               '(:request ())))))
  (is equal '(:duplicate-key 0)
      (manifest-refusal (manifest-data (append (manifest-op :request 5) '(:request ())))))
  (is equal '(:missing-key 0)
      (manifest-refusal (manifest-data (manifest-op-without :kind :request '()))))
  (is equal '(:unknown-key 0)
      (manifest-refusal (manifest-data (append (manifest-op :request '()) '(:extra 1))))))

;;; The query names of an operation (WP15a)

(defun manifest-query (&rest request)
  "The query names of the operation whose :REQUEST declaration is REQUEST."
  (operation-query (manifest-request-operation :method :post :request request)))

(define-test the-query-names-of-a-request-are-read-and-none-by-default
  (is equal '() (manifest-query))
  (is equal '() (manifest-query :query '()))
  (is equal '("limit" "cursor" "page_2")
      (manifest-query :query (list "limit" "cursor" "page_2")))
  (is equal '("tag") (manifest-query :body :json :query (list "tag")))
  (is equal '("dry_run")
      (operation-query (manifest-request-operation
                        :method :patch
                        :request '(:body :merge-patch :query ("dry_run"))))))

(define-test the-query-names-are-copied-from-the-data
  (let* ((name (copy-seq "limit"))
         (names (list name "cursor"))
         (operation (manifest-request-operation :method :get :request (list :query names))))
    (setf (char name 0) #\x
          (second names) "other")
    (let ((read (operation-query operation)))
      (is equal '("limit" "cursor") read)
      (setf (char (first read) 0) #\z
            (second read) "other"))
    (is equal '("limit" "cursor") (operation-query operation))))

(define-test a-fault-of-the-query-declaration-is-bad-request-declaration
  (dolist (query (list "limit" :limit 5 (vector "limit") (cons "limit" "cursor")
                       (manifest-circular '("limit")) '(:limit) '(5) '(nil) '("") '("Limit")
                       '("page-size") '("a b") '("limit" "limit") '("a" "b" "a")))
    (is equal '(:bad-request-declaration 0)
        (manifest-op-refusal :method :post :request (list :query query))))
  (is equal '(:bad-request-declaration 0)
      (manifest-op-refusal :method :post :request '(:query ("a") :query ("b")))))
