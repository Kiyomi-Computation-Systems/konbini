(in-package #:konbini.lib.config.tests)

(defun declaration-refusal (&rest arguments)
  "The reason keyword of the INVALID-DECLARATION that MAKE-DECLARATION
signals for ARGUMENTS, or :ACCEPTED when it returns a declaration."
  (handler-case (progn (apply #'decl arguments) :accepted)
    (invalid-declaration (condition) (invalid-declaration-reason condition))))

(defun rule-refusal (&rest arguments)
  "The reason keyword of the INVALID-DECLARATION that MAKE-RULE signals for
ARGUMENTS, or :ACCEPTED."
  (handler-case (progn (apply #'make-rule arguments) :accepted)
    (invalid-declaration (condition) (invalid-declaration-reason condition))))

(define-test declaration-accessors
  (let ((declaration (decl "alpha.pool-size" :owner "alpha"
                                       :type '(:integer 1 10) :default 4)))
    (is string= "alpha.pool-size" (declaration-key declaration))
    (is string= "alpha" (declaration-owner declaration))
    (is equal '(:integer 1 10) (declaration-type declaration))
    (is eq :public (declaration-sensitivity declaration))
    (false (declaration-required? declaration))
    (is string= "KONBINI_ALPHA_POOL_SIZE" (declaration-environment-name declaration))
    (true (funcall (konbini.lib.config::declaration-applicable? declaration) :anything))))

(define-test declaration-required
  (true (declaration-required?
         (decl "a.x" :owner "a" :type :string)))
  (false (declaration-required?
          (decl "a.x" :owner "a" :type :string :default "v")))
  (false (declaration-required?
          (decl "a.x" :owner "a" :type :string
                            :default-function (lambda (lookup) (declare (ignore lookup)) "v"))))
  (true (declaration-required?
         (decl "a.x" :owner "a" :type :secret-reference)))
  ;; A default that is NIL is still a default: false for a boolean is :FALSE, but
  ;; a supplied NIL is refused, so DEFAULT? is what counts, not the value.
  (is eq :accepted (declaration-refusal "a.x" :owner "a" :type :boolean :default :false)))

(define-test secret-reference-sensitivity-defaults-to-secret
  (is eq :secret (declaration-sensitivity
                  (decl "a.token" :owner "a" :type :secret-reference)))
  (is eq :secret (declaration-sensitivity
                  (decl "a.token" :owner "a" :type :secret-reference
                                              :sensitivity :secret))))

(define-test sensitive-sensitivity-is-kept
  (is eq :sensitive (declaration-sensitivity
                     (decl "a.k" :owner "a" :type :string :sensitivity :sensitive))))

(define-test make-declaration-refusals
  (let ((ok '(:owner "a" :type :string)))
    (flet ((refusal (key &rest overrides)
             (apply #'declaration-refusal key (append overrides ok))))
      (is eq :accepted (refusal "a.b-c.d1"))
      (is eq :accepted (refusal "a"))
      ;; keys
      (dolist (key '("" "A.b" "a." ".a" "a..b" "1a" "a.-b" "a.b-" "a--b" "a_b" "a.b c" "a.B"
                     "-a" "a.1b" "é.x" "aB" "a.bC" "ab-C" "aé"))
        (is eq :invalid-key (refusal key) key))
      (is eq :invalid-key (declaration-refusal 42 :owner "a" :type :string))
      ;; owners
      (is eq :invalid-owner (declaration-refusal "a.b" :type :string))
      (is eq :invalid-owner (declaration-refusal "a.b" :owner "" :type :string))
      (is eq :invalid-owner (declaration-refusal "a.b" :owner :a :type :string))
      ;; types
      (dolist (type (list nil :integer :float '(:integer 1) '(:integer 5 1) '(:integer 1.0 2)
                          '(:integer 1 2 3) "string" '(:string)))
        (is eq :invalid-type (declaration-refusal "a.b" :owner "a" :type type)
            (format nil "~S" type)))
      ;; functions
      (is eq :invalid-validator (refusal "a.b" :validator 3))
      (is eq :invalid-default-function (refusal "a.b" :default-function "f"))
      (is eq :invalid-applicable (refusal "a.b" :applicable? :yes))
      (is eq :invalid-sensitivity (refusal "a.b" :sensitivity :private))
      ;; defaults
      (is eq :default-and-default-function
          (refusal "a.b" :default "x" :default-function (lambda (l) (declare (ignore l)) "y")))
      (is eq :default-out-of-type (refusal "a.b" :default 5))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type :boolean
                                                              :default t))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type :boolean
                                                              :default "false"))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type '(:integer 1 10)
                                                              :default 11))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type '(:integer 1 10)
                                                              :default 0))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type '(:integer 1 10)
                                                              :default "5"))
      (is eq :accepted (declaration-refusal "a.b" :owner "a" :type '(:integer 1 10)
                                                  :default 10))
      (is eq :accepted (declaration-refusal "a.b" :owner "a" :type '(:integer 1 10)
                                                  :default 1))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type :string
                                                              :default ""))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type :string
                                                              :default nil))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a"
                                                              :type :absolute-pathname
                                                              :default "relative"))
      (is eq :accepted (declaration-refusal "a.b" :owner "a" :type :absolute-pathname
                                                  :default "/x"))
      (is eq :default-out-of-type (declaration-refusal "a.b" :owner "a" :type :ip-address
                                                              :default "999.1.1.1"))
      (is eq :default-fails-validator (refusal "a.b" :default "x" :validator #'zerop-text?))
      (is eq :accepted (refusal "a.b" :default "0" :validator #'zerop-text?))
      ;; secrets
      (is eq :secret-reference-default
          (declaration-refusal "a.t" :owner "a" :type :secret-reference :default "env:X"))
      (is eq :secret-reference-default
          (declaration-refusal "a.t" :owner "a" :type :secret-reference
                                     :default-function (lambda (l) (declare (ignore l)) nil)))
      (is eq :secret-reference-sensitivity
          (declaration-refusal "a.t" :owner "a" :type :secret-reference :sensitivity :sensitive))
      (is eq :secret-reference-sensitivity
          (declaration-refusal "a.t" :owner "a" :type :secret-reference :sensitivity :public))
      (is eq :secret-on-non-reference (refusal "a.b" :sensitivity :secret)))))

(defun zerop-text? (text)
  "True when TEXT is the string 0."
  (string= text "0"))

(define-test a-declaration-must-say-when-its-key-applies
  (flet ((refusal (&rest arguments)
           (handler-case (progn (apply #'make-declaration "a.b" :owner "a" :type :string
                                       arguments)
                                :accepted)
             (invalid-declaration (condition) (invalid-declaration-reason condition)))))
    (is eq :missing-applicable (refusal))
    (is eq :missing-applicable (refusal :default "x"))
    (is eq :missing-applicable (refusal :applicable? nil))
    (is eq :invalid-applicable (refusal :applicable? :yes))
    (is eq :accepted (refusal :applicable? (constantly t)))
    (is eq :accepted (refusal :applicable? (constantly nil)))))

(define-test a-declaration-keeps-its-own-copy-of-its-type-and-default
  (let* ((type (list :integer 1 10))
         (default (copy-seq "text"))
         (declaration (decl "a.n" :owner "a" :type type :default 5))
         (string-declaration (decl "a.s" :owner "a" :type :string :default default)))
    (setf (third type) 3 (first type) :boolean)
    (is equal '(:integer 1 10) (declaration-type declaration))
    (setf (char default 0) #\Z)
    (is string= "text" (konbini.lib.config::declaration-default string-declaration))))

(define-test a-declaration-says-what-kind-of-default-it-has
  (is equal '(:required nil)
      (multiple-value-list (declaration-default-kind (decl "a.r" :owner "a" :type :string))))
  (is equal '(:literal 5)
      (multiple-value-list
       (declaration-default-kind (decl "a.n" :owner "a" :type '(:integer 1 10) :default 5))))
  (is equal '(:computed nil)
      (multiple-value-list
       (declaration-default-kind (decl "a.c" :owner "a" :type '(:integer 1 10)
                                             :default-function (constantly 5)))))
  ;; the literal is a copy: changing it does not change the declaration
  (let ((declaration (decl "a.s" :owner "a" :type :string :default "text")))
    (setf (char (nth-value 1 (declaration-default-kind declaration)) 0) #\Z)
    (is string= "text" (nth-value 1 (declaration-default-kind declaration)))))

(define-test a-declaration-prints-its-key-and-nothing-else
  (let ((declaration (decl "a.b.c" :owner "a" :type :string :sensitivity :sensitive
                                   :default "DISTINCT-DEFAULT-91")))
    (is string= "#<KEY-DECLARATION a.b.c>" (prin1-to-string declaration))
    (dolist (form (print-forms declaration))
      (false (contains? "DISTINCT-DEFAULT" form) form))
    (is string= "#<KEY-DECLARATION a.b.c>" (princ-to-string declaration))
    (true (contains? "a.b.c" (with-output-to-string (s) (describe declaration s))))))

(define-test make-declaration-signals-typed-condition-with-key
  (handler-case (decl "Bad" :owner "a" :type :string)
    (invalid-declaration (condition)
      (is string= "Bad" (invalid-declaration-key condition))
      (is eq :invalid-key (invalid-declaration-reason condition)))))

;;; rules

(define-test make-rule
  (let ((rule (make-rule '("a.x" "a.y") #'<)))
    (is equal '("a.x" "a.y") (rule-keys rule))
    (is equal '("a.x" "a.y") (rule-names rule)))
  (is equal '("a.y" "b.z") (rule-names (make-rule '("a.x" "a.y") #'< :names '("a.y" "b.z"))))
  (is eq :accepted (rule-refusal '("a.x") (lambda (x) x)))
  (is eq :accepted (rule-refusal '("a.x") (lambda (x) x) :names '("a.x" "other.key"))))

(define-test duplicate-rule-keys-and-names-are-compared-by-text-not-identity
  (is eq :rule-keys-duplicate (rule-refusal (list (copy-seq "a.x") (copy-seq "a.x")) #'eql))
  (is eq :rule-names-duplicate (rule-refusal '("a.x") #'identity
                                             :names (list (copy-seq "a.x") (copy-seq "a.x"))))
  (is eq :accepted (rule-refusal (list (copy-seq "a.x") (copy-seq "a.y")) #'eql)))

(define-test make-rule-refusals
  (is eq :rule-keys-invalid (rule-refusal '() #'identity))
  (is eq :rule-keys-invalid (rule-refusal nil #'identity))
  (is eq :rule-keys-invalid (rule-refusal "a.x" #'identity))
  (is eq :rule-keys-invalid (rule-refusal '("a.x" :b) #'identity))
  (is eq :rule-keys-duplicate (rule-refusal '("a.x" "a.x") #'eql))
  (is eq :rule-check-invalid (rule-refusal '("a.x") "not a function"))
  (is eq :rule-names-invalid (rule-refusal '("a.x") #'identity :names '()))
  (is eq :rule-names-invalid (rule-refusal '("a.x") #'identity :names '(:a)))
  (is eq :rule-names-duplicate (rule-refusal '("a.x") #'identity :names '("a.x" "a.x"))))

(define-test rule-does-not-share-its-argument-lists
  (let* ((keys (list "a.x" "a.y"))
         (rule (make-rule keys #'<)))
    (setf (first keys) "changed")
    (is equal '("a.x" "a.y") (rule-keys rule))
    (is equal '("a.x" "a.y") (rule-names rule)))
  (let* ((names (list "a.y" "b.z"))
         (rule (make-rule '("a.x" "a.y") #'< :names names)))
    (setf (first names) "changed")
    (is equal '("a.y" "b.z") (rule-names rule))
    ;; and the rule's own lists are two lists
    (setf (first (rule-names rule)) "damaged")
    (is equal '("a.x" "a.y") (rule-keys rule))))

;;; declaration-set-problems

(defun plain-declaration (key)
  "A required string declaration of KEY."
  (decl key :owner "o" :type :string))

(define-test declaration-set-problems-clean
  (is equal '() (declaration-set-problems '() '()))
  (is equal '() (declaration-set-problems
                 (list (plain-declaration "a.x") (plain-declaration "a.y"))
                 (list (make-rule '("a.x" "a.y") #'string=)))))

(define-test declaration-set-problems-duplicate-key
  (is equal '((:duplicate-key "a.x"))
      (declaration-set-problems (list (plain-declaration "a.x") (plain-declaration "a.y")
                                      (plain-declaration "a.x"))
                                '())))

(define-test declaration-set-problems-environment-name-clash
  (is equal '((:environment-name-clash "a-b.c" "a.b-c"))
      (declaration-set-problems (list (plain-declaration "a.b-c") (plain-declaration "a-b.c")
                                      (plain-declaration "z"))
                                '()))
  (is equal '((:environment-name-clash "a-b" "a.b"))
      (declaration-set-problems (list (plain-declaration "a.b") (plain-declaration "a-b"))
                                '())))

(define-test declaration-set-problems-rule-names-undeclared-key
  (is equal '((:rule-names-undeclared-key "a.missing"))
      (declaration-set-problems (list (plain-declaration "a.x"))
                                (list (make-rule '("a.x" "a.missing") #'string=))))
  ;; a name that is not among the keys need not be declared
  (is equal '()
      (declaration-set-problems (list (plain-declaration "a.x"))
                                (list (make-rule '("a.x") #'identity :names '("a.x" "ghost"))))))

(define-test declaration-set-problems-sorted-and-complete
  (is equal '((:duplicate-key "b.k")
              (:environment-name-clash "m-n" "m.n")
              (:rule-names-undeclared-key "z.gone"))
      (declaration-set-problems
       (list (plain-declaration "m.n") (plain-declaration "b.k") (plain-declaration "m-n")
             (plain-declaration "b.k"))
       (list (make-rule '("z.gone") #'identity)))))

;;; enumerations

(define-test an-enumeration-type-lists-distinct-plain-texts
  (is eq :accepted (declaration-refusal "a.x" :owner "a" :type '(:enumeration "one")))
  (is eq :accepted (declaration-refusal "a.x" :owner "a" :type '(:enumeration "one" "two")
                                              :default "two"))
  (dolist (type (list '(:enumeration)
                      '(:enumeration "one" "one")
                      '(:enumeration "")
                      '(:enumeration "one" :two)
                      '(:enumeration "one" 2)
                      (list :enumeration (format nil "o~%ne"))
                      '(:enumeration " one")
                      '(:enumeration "one ")
                      (list :enumeration (format nil "one~C" (code-char #xA0)))
                      '(:enumeration "one" . "two")))
    (is eq :invalid-type (declaration-refusal "a.x" :owner "a" :type type))))

(define-test an-enumeration-default-must-be-listed
  (is eq :default-out-of-type
      (declaration-refusal "a.x" :owner "a" :type '(:enumeration "one" "two")
                                 :default "three"))
  (is eq :default-out-of-type
      (declaration-refusal "a.x" :owner "a" :type '(:enumeration "one" "two")
                                 :default :one))
  ;; A character is a string designator, and STRING= would take it.
  (is eq :default-out-of-type
      (declaration-refusal "a.x" :owner "a" :type '(:enumeration "a" "b")
                                 :default #\a)))

(define-test a-declaration-does-not-share-its-enumeration-with-the-caller
  (let* ((type (list :enumeration "one" "two"))
         (declaration (decl "a.x" :owner "a" :type type)))
    (false (eq type (declaration-type declaration)))
    (is equal type (declaration-type declaration))
    (false (eq (second type) (second (declaration-type declaration))))))

(define-test an-enumeration-choice-may-hold-a-space-inside
  (is eq :accepted (declaration-refusal "a.x" :owner "a" :type '(:enumeration "one two"))))
