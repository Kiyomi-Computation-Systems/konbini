(in-package #:konbini.lib.config)

;;;; Declarations and cross-key rules. See the docstrings for the
;;;; contract. The structure is KEY-DECLARATION because DECLARATION is a
;;;; symbol of COMMON-LISP; its accessors begin DECLARATION-.

(defstruct (key-declaration (:copier nil) (:constructor %make-declaration)
                            (:conc-name declaration-))
  "One configuration key (ADR 0009, \"Decision\"): its dotted KEY; its
OWNER, the name of the application or service that owns it; its TYPE, as
PARSE-CONFIG-VALUE takes it; an extra VALIDATOR of the parsed value, or NIL;
its DEFAULT and whether it has one (DEFAULT?); a DEFAULT-FUNCTION that
computes the default from other keys, or NIL; its SENSITIVITY, one of
:PUBLIC, :SENSITIVE and :SECRET; and APPLICABLE?, a function of the
configuration's context that says whether the key applies. For a secret
reference, MAX-OCTETS is the greatest size of the secret and SECRET-VALIDATOR a
function of the secret, or NIL; both are NIL for any other type. A secret
reference whose WHITESPACE-KEPT? is true takes a secret that begins or ends
with white space. An OPTIONAL?
key has no default and no value when its variable is unset."
  (key "" :read-only t :type string)
  (owner "" :read-only t :type string)
  (type nil :read-only t)
  (validator nil :read-only t :type (or null function))
  (default nil :read-only t)
  (default? nil :read-only t :type boolean)
  (default-function nil :read-only t :type (or null function))
  (sensitivity :public :read-only t :type (member :public :sensitive :secret))
  (applicable? nil :read-only t :type function)
  (max-octets nil :read-only t :type (or null (integer 1)))
  (secret-validator nil :read-only t :type (or null function))
  (whitespace-kept? nil :read-only t :type boolean)
  (optional? nil :read-only t :type boolean))

(defmethod print-object ((declaration key-declaration) stream)
  "Print the key and nothing else: a default may be sensitive."
  (format stream "#<KEY-DECLARATION ~A>" (declaration-key declaration))
  declaration)

(defmethod describe-object ((declaration key-declaration) stream)
  "Describe the key and nothing else."
  (format stream "~&#<KEY-DECLARATION ~A>~%" (declaration-key declaration)))

(defun valid-key? (key)
  "True when KEY is one or more dot-joined segments, each a lowercase letter
followed by lowercase letters, digits and single hyphens, not ending in a
hyphen."
  (every (lambda (segment)
           (and (plusp (length segment))
                (char<= #\a (char segment 0) #\z)
                (char/= #\- (char segment (1- (length segment))))
                (every (lambda (character)
                         (or (char<= #\a character #\z) (ascii-digit? character)
                             (char= #\- character)))
                       segment)
                (not (search "--" segment))))
         (split-on #\. key)))

(defun enumeration-choices? (choices)
  "True when CHOICES can be the choices of an :ENUMERATION type: a proper
list of one or more strings, each non-empty, without a control character
and without whitespace at either end, no two the same. A declaration lists
a handful of choices."
  (and (consp choices)
       (alexandria:proper-list-p choices)
       (every (lambda (choice)
                (and (stringp choice)
                     (plusp (length choice))
                     (notany #'control-character? choice)
                     (not (whitespace? (char choice 0)))
                     (not (whitespace? (char choice (1- (length choice)))))))
              choices)
       (= (length choices) (length (remove-duplicates choices :test #'string=)))))

(defun fresh-type (type)
  "TYPE, which satisfies VALID-TYPE?, sharing no list and no string with the
caller."
  (if (consp type) (mapcar #'fresh-value type) type))

(defun valid-type? (type)
  "True when TYPE is a type that PARSE-CONFIG-VALUE takes."
  (ematch type
    ((list :integer (and minimum (type integer)) (and maximum (type integer)))
     (<= minimum maximum))
    ((or :boolean :string :absolute-pathname :ip-address :secret-reference) t)
    ((list* :enumeration choices) (enumeration-choices? choices))
    (_ nil)))

(defun value-conforms-to-type? (type value)
  "True when VALUE is what PARSE-CONFIG-VALUE returns for some text of TYPE:
its range for an integer, :TRUE or :FALSE for a boolean, well-formed text
for the textual types. TYPE must satisfy VALID-TYPE?."
  (ematch type
    ((list :integer minimum maximum) (and (integerp value) (<= minimum value maximum)))
    (:boolean (and (member value '(:true :false)) t))
    ((or :string :absolute-pathname :ip-address)
     (and (stringp value) (parse-config-value type value) t))
    (:secret-reference (typep value 'secret-reference))
    ((list* :enumeration choices)
     (and (stringp value) (find value choices :test #'string=) t))))

(defun make-declaration (key &key owner type validator (default nil default?)
                               default-function (sensitivity :public sensitivity?) applicable?
                               (max-octets nil max-octets?) secret-validator
                               (whitespace-kept? nil whitespace-kept-given?) optional?)
  "A KEY-DECLARATION of KEY.

KEY is one or more segments joined by dots; a segment is a lowercase letter
followed by lowercase letters, digits and single hyphens, and does not end
in a hyphen. OWNER is a non-empty string. TYPE is a type that
PARSE-CONFIG-VALUE takes.

VALIDATOR, when given, is a function of the parsed value that returns true
when the value is acceptable; a false result is a :MALFORMED problem.

At most one of DEFAULT and DEFAULT-FUNCTION is given. DEFAULT is a value as
PARSE-CONFIG-VALUE would return it for TYPE (so :TRUE or :FALSE for a
boolean), and must satisfy the type's range and VALIDATOR. DEFAULT-FUNCTION
is a function of one argument, a lookup function of a key that returns the
value of another key or NIL when that key has none; it returns the default.
A declaration with neither is required when it applies, unless OPTIONAL? is
true: then an unset key has no value, CONFIG-VALUE gives NIL, and no rule
that names it is judged. OPTIONAL? goes with no default.

MAX-OCTETS, a positive integer of octets, is for a secret reference only and
defaults to 4096: a secret that is longer is refused (:SECRET-TOO-LARGE).
SECRET-VALIDATOR, for a secret reference only, is a function of the resolved
secret; a false result is an :INVALID-SECRET problem. It never signals, keeps
or prints the secret.
WHITESPACE-KEPT?, for a secret reference only, is true when white space at the
ends of the secret belongs to it, as in a file of lines: such a secret is not
refused for it, and is handed over unchanged. Without it a secret that begins or
ends with white space is :UNRESOLVABLE-SECRET.

A declaration of type :SECRET-REFERENCE has sensitivity :SECRET, which is
then also the default sensitivity, and has no default (ADR 0009: no literal
secret). No other type may have sensitivity :SECRET.

APPLICABLE? is required: a function of the configuration's context that
returns true when the key applies. There is no default, because a key that
applies by omission would be accepted while its capability is disabled (ADR
0009: disabled capabilities reject their owned configuration unless a
declaration explicitly permits it); pass (CONSTANTLY T) for a key that always
applies.

Signals INVALID-DECLARATION, with a keyword reason, when the arguments
break any of this: :MISSING-APPLICABLE when APPLICABLE? is not given, and
:INVALID-APPLICABLE when it is not a function."
  (flet ((refuse (reason) (error 'invalid-declaration :key key :reason reason)))
    (unless (and (stringp key) (valid-key? key)) (refuse :invalid-key))
    (unless (and (stringp owner) (plusp (length owner))) (refuse :invalid-owner))
    (unless (valid-type? type) (refuse :invalid-type))
    (unless (or (null validator) (functionp validator)) (refuse :invalid-validator))
    (unless (or (null default-function) (functionp default-function))
      (refuse :invalid-default-function))
    (cond ((null applicable?) (refuse :missing-applicable))
          ((not (functionp applicable?)) (refuse :invalid-applicable)))
    (unless (member sensitivity '(:public :sensitive :secret)) (refuse :invalid-sensitivity))
    (when (and default? default-function) (refuse :default-and-default-function))
    (when (and optional? (or default? default-function)) (refuse :optional-with-default))
    (unless (eq type :secret-reference)
      (when max-octets? (refuse :max-octets-on-non-reference))
      (when secret-validator (refuse :secret-validator-on-non-reference))
      (when whitespace-kept-given? (refuse :whitespace-kept-on-non-reference)))
    (when (and max-octets? (not (typep max-octets '(integer 1)))) (refuse :invalid-max-octets))
    (unless (or (null secret-validator) (functionp secret-validator))
      (refuse :invalid-secret-validator))
    (let* ((reference? (eq type :secret-reference))
           (effective-sensitivity (if reference? :secret sensitivity)))
      (when (and reference? sensitivity? (not (eq sensitivity :secret)))
        (refuse :secret-reference-sensitivity))
      (when (and (not reference?) (eq sensitivity :secret))
        (refuse :secret-on-non-reference))
      (when (and reference? (or default? default-function))
        (refuse :secret-reference-default))
      (when default?
        (unless (value-conforms-to-type? type default) (refuse :default-out-of-type))
        (when (and validator (not (funcall validator default)))
          (refuse :default-fails-validator)))
      (%make-declaration :key key :owner owner :type (fresh-type type)
                         :validator validator
                         :default (fresh-value default) :default? (and default? t)
                         :default-function default-function
                         :sensitivity effective-sensitivity
                         :applicable? applicable?
                         :max-octets (and reference?
                                          (or max-octets +default-secret-max-octets+))
                         :secret-validator secret-validator
                         :whitespace-kept? (and whitespace-kept? t)
                         :optional? (and optional? t)))))

(defun declaration-required? (declaration)
  "True when DECLARATION has neither a default nor a default function and is
not optional, so a value must be supplied whenever it applies."
  (check-type declaration key-declaration)
  (not (or (declaration-default? declaration)
           (declaration-default-function declaration)
           (declaration-optional? declaration))))

(defun declaration-default-kind (declaration)
  "Two values that say what DECLARATION's default is, for documentation:
:REQUIRED and NIL when it has none and a value must be given; :OPTIONAL and
NIL when it has none and needs none; :COMPUTED and NIL when a function
computes it from other keys; :LITERAL and a fresh copy of the default
otherwise."
  (check-type declaration key-declaration)
  (cond ((declaration-default? declaration)
         (values :literal (fresh-value (declaration-default declaration))))
        ((declaration-default-function declaration) (values :computed nil))
        ((declaration-optional? declaration) (values :optional nil))
        (t (values :required nil))))

(defun declaration-environment-name (declaration)
  "The environment variable that binds DECLARATION."
  (check-type declaration key-declaration)
  (environment-name (declaration-key declaration)))

(defstruct (rule (:copier nil) (:constructor %make-rule))
  "A cross-key rule (ADR 0009, \"Cross-key validation\"): the KEYS it
compares, the function CHECK of their values, and NAMES, the keys a failure
names."
  (keys '() :read-only t :type list)
  (check nil :read-only t :type function)
  (names '() :read-only t :type list))

(defun distinct-strings? (strings)
  "True when no string occurs twice in STRINGS, a list of strings."
  (let ((seen (make-hash-table :test 'equal)))
    (every (lambda (string)
             (and (not (gethash string seen))
                  (setf (gethash string seen) t)))
           strings)))

(defun make-rule (keys check &key (names keys))
  "A RULE over KEYS, a non-empty list of distinct keys. CHECK is a function
of as many arguments as KEYS has, the values of those keys in order; it
returns true when the rule holds. The rule is judged only when every one of
KEYS applies and has a value. A failure is one :CONFLICT problem whose names
are NAMES, by default KEYS: a non-empty list of distinct strings, which may
add a name that is not among KEYS (ADR 0009: the rule across owners names
the key behind the largest threshold). Signals INVALID-DECLARATION when the
arguments break this."
  (flet ((refuse (reason) (error 'invalid-declaration :key keys :reason reason)))
    (unless (and (consp keys) (listp (cdr (last keys))) (every #'stringp keys))
      (refuse :rule-keys-invalid))
    (unless (distinct-strings? keys) (refuse :rule-keys-duplicate))
    (unless (functionp check) (refuse :rule-check-invalid))
    (unless (and (consp names) (listp (cdr (last names))) (every #'stringp names))
      (refuse :rule-names-invalid))
    (unless (distinct-strings? names) (refuse :rule-names-duplicate))
    (%make-rule :keys (copy-list keys) :check check :names (copy-list names))))

(defun declaration-set-problems (declarations rules)
  "What is wrong with DECLARATIONS, a list of KEY-DECLARATIONs, and RULES, a
list of RULEs, taken together, as a list of (REASON . NAMES) entries, each
NAMES a sorted list of strings; the empty list when they can be assembled.
The reasons:
- :DUPLICATE-KEY, two declarations with one key;
- :ENVIRONMENT-NAME-CLASH, two different keys with one environment name;
  NAMES holds both keys;
- :RULE-NAMES-UNDECLARED-KEY, a rule one of whose KEYS no declaration has;
  NAMES holds that key."
  (check-type declarations list)
  (check-type rules list)
  (let ((counts (make-hash-table :test 'equal))
        (by-environment-name (make-hash-table :test 'equal)))
    (dolist (declaration declarations)
      (let ((key (declaration-key declaration)))
        (when (= 1 (incf (gethash key counts 0)))
          (push key (gethash (environment-name key) by-environment-name)))))
    (sort (remove-duplicates
           (append
            (mapcar (lambda (key) (list :duplicate-key key))
                    (remove-if-not (lambda (key) (< 1 (gethash key counts)))
                                   (alexandria:hash-table-keys counts)))
            (mapcar (lambda (keys)
                      (cons :environment-name-clash (sort (copy-list keys) #'string<)))
                    (remove-if-not #'rest (alexandria:hash-table-values by-environment-name)))
            (mappend (lambda (rule)
                       (mapcar (lambda (key) (list :rule-names-undeclared-key key))
                               (remove-if (lambda (key) (gethash key counts))
                                          (rule-keys rule))))
                     rules))
           :test #'equal)
          #'problem-entry<)))

(defun problem-entry< (left right)
  "True when the (REASON . NAMES) entry LEFT sorts before RIGHT: by reason
name, then by names."
  (let ((left-reason (symbol-name (car left)))
        (right-reason (symbol-name (car right))))
    (or (string< left-reason right-reason)
        (and (string= left-reason right-reason) (names< (cdr left) (cdr right))))))
