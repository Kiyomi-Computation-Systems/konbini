(in-package #:konbini.lib.config)

;;;; The assembly of an effective configuration (ADR 0009, "Decision",
;;;; steps 2 to 6; the library holds no step 1, which is the build profile,
;;;; and no step 7, which constructs the services). See the docstrings for
;;;; the contract.

(defstruct (effective-config (:copier nil) (:constructor %make-effective-config)
                             (:conc-name %effective-config-))
  "An immutable, validated configuration. Read it with CONFIG-VALUE,
CONFIG-APPLICABLE?, CONFIG-SLICE, CONFIG-CONTEXT and
EFFECTIVE-CONFIG-REPORT. Its print form shows no key and no value."
  (entries nil :read-only t)
  (context nil :read-only t))

(defmethod print-object ((config effective-config) stream)
  "Print #<EFFECTIVE-CONFIG>: no key and no value."
  (write-string "#<EFFECTIVE-CONFIG>" stream)
  config)

(defmethod describe-object ((config effective-config) stream)
  "Describe the configuration without a key or a value."
  (format stream "~&#<EFFECTIVE-CONFIG>~%"))

(defstruct (config-entry (:copier nil))
  "What an assembled configuration holds for one declaration: the
DECLARATION, whether it applies (APPLICABLE?), the ORIGIN of its value
(:ENVIRONMENT, :DEFAULT or :NONE, the last also for an unset optional key)
and the VALUE."
  (declaration nil :read-only t :type key-declaration)
  (applicable? nil :read-only t :type boolean)
  (origin :none :read-only t :type (member :environment :default :none))
  (value nil :read-only t))

(defmethod print-object ((entry config-entry) stream)
  "Print the key of the entry and no value."
  (format stream "#<CONFIG-ENTRY ~A>" (declaration-key (config-entry-declaration entry)))
  entry)

(defmacro on-supplied-error (fallback &body body)
  "The values of BODY, or FALLBACK when BODY signals an error. The condition
is dropped, never kept or signalled again: it may hold a supplied value. The
library's own UNKNOWN-CONFIG-KEY, which names a key and no value, goes on to
the caller."
  `(handler-case (progn ,@body)
     ((and error (not unknown-config-key)) () ,fallback)))

(defmethod describe-object ((entry config-entry) stream)
  "Describe the key of the entry and no value."
  (format stream "~&#<CONFIG-ENTRY ~A>~%" (declaration-key (config-entry-declaration entry))))

(defun problem (class &rest names)
  "A CONFIG-PROBLEM of CLASS naming NAMES."
  (make-config-problem :class class :names names))

(defun problem< (left right)
  "True when the problem LEFT sorts before RIGHT: by class name, then names."
  (let ((left-class (symbol-name (config-problem-class left)))
        (right-class (symbol-name (config-problem-class right))))
    (or (string< left-class right-class)
        (and (string= left-class right-class)
             (names< (config-problem-names left) (config-problem-names right))))))

(defun konbini-variable? (name)
  "True when NAME begins KONBINI_."
  (and (>= (length name) 8) (string= "KONBINI_" name :end2 8)))

(defun count-variables (environment)
  "Step 2. Two values: a hash table from each KONBINI_ name ENVIRONMENT
holds to the number of times it appears, and a hash table from the name to
its last text. Other names are ignored. ENVIRONMENT is a list of (NAME .
VALUE) strings."
  (let ((counts (make-hash-table :test 'equal))
        (texts (make-hash-table :test 'equal)))
    (nlet next ((rest environment))
      (cond ((null rest) (values counts texts))
            ((not (and (consp rest) (consp (car rest))
                       (stringp (caar rest)) (stringp (cdar rest))))
             ;; no CHECK-TYPE: its restart would store into the reader's list
             (error 'invalid-reader-entry))
            (t (let ((name (caar rest)))
                 (when (konbini-variable? name)
                   (incf (gethash name counts 0))
                   (setf (gethash name texts) (cdar rest))))
               (next (cdr rest)))))))

(defun variable-problems (counts bound)
  "The :UNKNOWN-VARIABLE and :DUPLICATE-VARIABLE problems of COUNTS, a hash
table from variable name to number of appearances, given BOUND, a hash
table of the names some declaration binds."
  (mappend (lambda (name)
             (append (if (gethash name bound) '() (list (problem :unknown-variable name)))
                     (if (< 1 (gethash name counts))
                         (list (problem :duplicate-variable name))
                         '())))
           (alexandria:hash-table-keys counts)))

(defun parse-variable (declaration text)
  "Step 3 for one variable. Two values: the status, :GOOD or :MALFORMED, and
the parsed value. A value that parses and that the declaration's validator
accepts is good."
  (multiple-value-bind (value ok) (parse-config-value (declaration-type declaration) text)
    (if (and ok (or (null (declaration-validator declaration))
                    (on-supplied-error nil
                      (funcall (declaration-validator declaration) (fresh-value value)))))
        (values :good value)
        (values :malformed nil))))

(defun make-lookup (declared states in-progress)
  "The lookup function of keys. DECLARED is a hash table from key to
declaration, STATES a hash table from key to (STATUS . VALUE) for each
variable set exactly once, and IN-PROGRESS the keys whose defaults are being
computed, for which the lookup gives NIL."
  (lambda (key)
    (check-type key string)
    (let ((declaration (gethash key declared))
          (state (gethash key states)))
      (cond ((null declaration) (error 'unknown-config-key :key key))
            ((eq :good (car state)) (fresh-value (cdr state)))
            ((member key in-progress :test #'string=) nil)
            (t (fresh-value (nth-value 1 (compute-default declaration declared states
                                                          (cons key in-progress)))))))))

(defun compute-default (declaration declared states in-progress)
  "The default of DECLARATION. Two values: T when it has one, :FAILED when its
default function signalled an error, NIL when it has none; and the value. A
default function receives a lookup that gives NIL for the keys in
IN-PROGRESS, which includes DECLARATION's own."
  (cond ((declaration-default? declaration)
         (values t (declaration-default declaration)))
        ((declaration-default-function declaration)
         (on-supplied-error (values :failed nil)
           (values t (funcall (declaration-default-function declaration)
                              (make-lookup declared states in-progress)))))
        (t (values nil nil))))

(defun acceptable-value? (declaration value)
  "True when VALUE satisfies the type range and the validator of
DECLARATION."
  (and (value-conforms-to-type? (declaration-type declaration) value)
       (or (null (declaration-validator declaration))
           (and (on-supplied-error nil
              (funcall (declaration-validator declaration) (fresh-value value)))
            t))))

(defun applies? (declaration context)
  "True when the APPLICABLE? function of DECLARATION says the key applies
given CONTEXT. Signals CONFIG-FUNCTION-FAILED when the function signals an
error."
  (handler-case (and (funcall (declaration-applicable? declaration) context) t)
    ((and error (not unknown-config-key)) ()
      (error 'config-function-failed :role :applicable :key (declaration-key declaration)))))

(defun context-of (context-function lookup)
  "The context CONTEXT-FUNCTION returns for LOOKUP, or NIL without a
function. Signals CONFIG-FUNCTION-FAILED when the function signals an error."
  (and context-function
       (handler-case (funcall context-function lookup)
         ((and error (not unknown-config-key)) ()
           (error 'config-function-failed :role :context :key nil)))))

(defun judge-declaration (declaration context declared states)
  "Step 5 for one declaration. Three values: its CONFIG-ENTRY, true when the
entry has a value, and a list of problems."
  (let* ((key (declaration-key declaration))
         (state (gethash key states))
         (applicable? (applies? declaration context)))
    (cond
      ((not applicable?)
       (values (make-config-entry :declaration declaration)
               nil
               (if (member (car state) '(:good :malformed))
                   (list (problem :inapplicable key))
                   '())))
      ((eq :good (car state))
       (values (make-config-entry :declaration declaration :applicable? t
                                  :origin :environment :value (cdr state))
               t '()))
      ((member (car state) '(:malformed :duplicate))
       (values (make-config-entry :declaration declaration :applicable? t) nil '()))
      (t
       (multiple-value-bind (default? value)
           (compute-default declaration declared states (list key))
         (cond ((eq :failed default?)
                (values (make-config-entry :declaration declaration :applicable? t)
                        nil (list (problem :malformed key))))
               ((and (not default?) (declaration-optional? declaration))
                (values (make-config-entry :declaration declaration :applicable? t) nil '()))
               ((not default?)
                (values (make-config-entry :declaration declaration :applicable? t)
                        nil (list (problem :missing-required key))))
               ((acceptable-value? declaration value)
                (values (make-config-entry :declaration declaration :applicable? t
                                           :origin :default :value value)
                        t '()))
               (t
                (values (make-config-entry :declaration declaration :applicable? t)
                        nil (list (problem :malformed key))))))))))

(defun parse-variables (declarations counts texts)
  "Step 3. Parse the variable of each of DECLARATIONS that appears exactly
once in COUNTS, a hash table. Two values: the :MALFORMED and
:INVALID-REFERENCE problems, and a fresh hash table from key to (STATUS .
VALUE) for each key whose variable is set: :GOOD with the parsed value,
:MALFORMED, or :DUPLICATE for a variable that appears more than once, both
with no value."
  (let ((states (make-hash-table :test 'equal)))
    (values
     (mappend
      (lambda (declaration)
        (let* ((name (declaration-environment-name declaration))
               (key (declaration-key declaration))
               (count (gethash name counts 0)))
          (cond ((< 1 count)
                 (setf (gethash key states) (cons :duplicate nil))
                 '())
                ((= 1 count)
                 (multiple-value-bind (status value)
                     (parse-variable declaration (gethash name texts))
                   (setf (gethash key states) (cons status value))
                   (if (eq :good status)
                       '()
                       (list (problem (if (eq :secret-reference (declaration-type declaration))
                                          :invalid-reference
                                          :malformed)
                                      key)))))
                (t '()))))
      declarations)
     states)))

(defun distinct-problems (problems)
  "PROBLEMS without a repeat of a problem with the same class and names, in
order."
  (let ((seen (make-hash-table :test 'equal)))
    (remove-if (lambda (problem)
                 (let ((signature (cons (config-problem-class problem)
                                        (config-problem-names problem))))
                   (prog1 (gethash signature seen)
                     (setf (gethash signature seen) t))))
               problems)))

(defun signal-invalid-configuration! (problems)
  "Signal INVALID-CONFIGURATION with PROBLEMS, sorted, each distinct problem
once."
  (error 'invalid-configuration
         :problems (sort (distinct-problems problems) #'problem<)))

(defun rule-problems (rules entries valued)
  "Step 5, the rules. The :CONFLICT problems of RULES, given ENTRIES, a hash table from
key to CONFIG-ENTRY, and VALUED, a hash table of the keys that have a value."
  (mappend (lambda (rule)
             (let ((keys (rule-keys rule)))
               (if (every (lambda (key)
                            (and (gethash key valued)
                                 (config-entry-applicable? (gethash key entries))))
                          keys)
                   (if (on-supplied-error nil
                         (apply (rule-check rule)
                                (mapcar (lambda (key)
                                          (fresh-value (config-entry-value (gethash key entries))))
                                        keys)))
                       '()
                       (list (make-config-problem :class :conflict
                                                  :names (copy-list (rule-names rule)))))
                   '())))
           rules))

(defun unresolvable-secret? (secret whitespace-kept?)
  "True when SECRET, what a resolver returned, is NIL, not a string or empty, or,
unless WHITESPACE-KEPT?, padded with whitespace."
  (or (null secret)
      (not (stringp secret))
      (zerop (length secret))
      (and (not whitespace-kept?)
           (or (whitespace? (char secret 0))
               (whitespace? (char secret (1- (length secret))))))))

(defun %resolved-text (reference resolver &optional whitespace-kept?)
  "The secret RESOLVER gives for REFERENCE, a string; :UNRESOLVABLE-SECRET when
it gives none, one UNRESOLVABLE-SECRET? refuses, or signals an error; or
:SECRET-TOO-LARGE when it signals SECRET-OVER-LIMIT."
  (let ((secret (handler-case (funcall resolver reference)
                  (secret-over-limit () :secret-too-large)
                  (error () nil))))
    (cond ((eq :secret-too-large secret) secret)
          ((unresolvable-secret? secret whitespace-kept?) :unresolvable-secret)
          (t secret))))

(defun resolve-secret-reference (reference resolver)
  "The secret that REFERENCE, a SECRET-REFERENCE that no declaration holds (the
option of an operator command), names, resolved by the rules of
ASSEMBLE-CONFIGURATION. Two values: a SECRET-HANDLE and NIL; or NIL and the class of
the fault, :UNRESOLVABLE-SECRET or :SECRET-TOO-LARGE. RESOLVER is as that function
takes it, and gets REFERENCE with the limit it has."
  (check-type reference secret-reference)
  (check-type resolver function)
  (let ((secret (%resolved-text reference resolver)))
    (if (keywordp secret)
        (values nil secret)
        (values (make-secret-handle secret) nil))))

(defun resolve-secret (declaration reference resolver)
  "Step 6 for one key. Two values: the secret, and NIL; or NIL and the
CONFIG-PROBLEM of DECLARATION. RESOLVER gets REFERENCE with the declaration's
limit."
  (let* ((key (declaration-key declaration))
         (limit (declaration-max-octets declaration))
         (secret (%resolved-text (limited-reference reference limit) resolver
                                 (declaration-whitespace-kept? declaration)))
         (validator (declaration-secret-validator declaration)))
    (cond ((eq :secret-too-large secret)
           (values nil (make-config-problem :class :secret-too-large :names (list key)
                                            :limit limit)))
          ((eq :unresolvable-secret secret)
           (values nil (problem :unresolvable-secret key)))
          ((and validator
                (not (on-supplied-error nil (funcall validator (copy-seq secret)))))
           (values nil (problem :invalid-secret key)))
          (t (values secret nil)))))

(defun resolve-secrets (entries resolver)
  "Step 6. Two values: a hash table from key to SECRET-HANDLE for each
applicable secret reference ENTRIES holds, and the list of their problems. The
keys are resolved in sorted order. An unset optional key has no reference."
  (let* ((secret-entries
           (sort (remove-if-not
                  (lambda (entry)
                    (and (config-entry-applicable? entry)
                         (config-entry-value entry)
                         (eq :secret-reference
                             (declaration-type (config-entry-declaration entry)))))
                  (alexandria:hash-table-values entries))
                 #'string< :key (lambda (entry)
                                  (declaration-key (config-entry-declaration entry)))))
         (handles (make-hash-table :test 'equal)))
    (when secret-entries (check-type resolver function))
    (values
     handles
     (mappend (lambda (entry)
                (multiple-value-bind (secret problem)
                    (resolve-secret (config-entry-declaration entry)
                                    (config-entry-value entry)
                                    resolver)
                  (cond (problem (list problem))
                        (t (setf (gethash (declaration-key (config-entry-declaration entry))
                                          handles)
                                 (make-secret-handle secret))
                           '()))))
              secret-entries))))

(defun with-secret-handles (entries handles)
  "A fresh hash table like ENTRIES, a hash table from key to CONFIG-ENTRY,
with the value of each key of HANDLES, a hash table from key to
SECRET-HANDLE, replaced by its handle."
  (let ((result (make-hash-table :test 'equal)))
    (maphash (lambda (key entry)
               (let ((handle (gethash key handles)))
                 (setf (gethash key result)
                       (if handle
                           (make-config-entry :declaration (config-entry-declaration entry)
                                              :applicable? t :origin :environment :value handle)
                           entry))))
             entries)
    result))

(defun assemble-configuration (declarations
                               &key reader resolver (rules '()) context-function)
  "The EFFECTIVE-CONFIG of DECLARATIONS, or INVALID-CONFIGURATION.

READER is a function of no arguments that returns the process environment
as a list of (NAME . VALUE) pairs of strings; anything else it returns
signals INVALID-READER-ENTRY, which holds no part of it. RESOLVER is a
function of a SECRET-REFERENCE that returns the secret as a string, or NIL
when it cannot be read. RULES is a list of RULEs. CONTEXT-FUNCTION is a
function of a lookup function that returns the configuration's context, any
object, which every declaration's APPLICABLE? then receives; without it the
context is NIL. READER is required; RESOLVER is required when a declaration
is a secret reference.

Signals INVALID-DECLARATION-SET first when DECLARATION-SET-PROBLEMS finds
anything. Otherwise the steps are numbered as in ADR 0009 (step 1 is the
build profile, step 7 the construction of the services; neither is here):

2. Collect. Call READER once. A name that begins KONBINI_ and that no
   declaration binds is :UNKNOWN-VARIABLE. A name that begins KONBINI_ and
   appears more than once is :DUPLICATE-VARIABLE (once per name) and is
   then treated as unset, except that no :MISSING-REQUIRED and no
   :INAPPLICABLE is reported for its key. Other names are ignored.
3. Parse each bound variable with its declaration's type and validator. A
   failure, which includes a validator that signals an error, is
   :MALFORMED, or :INVALID-REFERENCE for a secret reference, and the key is
   then treated as unset for the steps below, except that no
   :MISSING-REQUIRED is reported for it.
4. Compute the context: CONTEXT-FUNCTION is called once with a lookup
   function. The lookup of a key returns its parsed value when its variable
   was set and well formed, otherwise its default (through its default
   function when it has one, which receives the same lookup), otherwise
   NIL. It signals UNKNOWN-CONFIG-KEY for a key no declaration has. A
   default function that looks up its own key, directly or through others,
   gets NIL for the key already being computed. A default function that
   signals an error leaves its key without a default: the lookup gives NIL.
5. Judge each declaration with APPLICABLE? and the context. A set variable
   whose key does not apply is :INAPPLICABLE, whether or not it parsed. An
   applicable required key with no variable is :MISSING-REQUIRED. A default
   that a default function computes must satisfy the declaration's type
   range and validator; one that does not, or whose function signalled an
   error, is :MALFORMED for that key. Then judge each rule whose keys all
   apply and all have a value. A rule whose check returns false, or signals
   an error, is :CONFLICT with the rule's names.
6. Only when no problem was found so far, resolve each applicable secret
   reference with RESOLVER. NIL, anything but a string, an empty string, a
   string that begins or ends with whitespace (unless the declaration is
   WHITESPACE-KEPT?), or a resolver that signals an
   error is :UNRESOLVABLE-SECRET. The reference the resolver gets carries the
   declaration's limit; a resolver that signals SECRET-OVER-LIMIT is
   :SECRET-TOO-LARGE, and a secret the declaration's SECRET-VALIDATOR refuses
   is :INVALID-SECRET. The value of the key becomes a SECRET-HANDLE. An
   optional key with no variable has no value and is not resolved.

When any problem was found, signal INVALID-CONFIGURATION with all of them,
each distinct problem once, sorted by class name and then by names.
RESOLVER is never called when an earlier step found a problem, and never
for an inapplicable key.

An error that a supplied function signals is never kept or signalled again,
because it may hold a supplied value. A validator, a default function, a
rule's check and the resolver fail as step 3, 4 or 5 and 6 say. An
APPLICABLE? function or the CONTEXT-FUNCTION that signals an error is a
programming error, not a configuration problem: CONFIG-FUNCTION-FAILED is
signalled, naming the role and the key and nothing else. The library's own
UNKNOWN-CONFIG-KEY, from a lookup of a key no declaration has, is passed on
unchanged.

The value of an inapplicable key is not kept, even when it has a default."
  (check-type declarations list)
  (check-type reader function)
  (check-type rules list)
  (check-type resolver (or null function))
  (check-type context-function (or null function))
  (let ((set-problems (declaration-set-problems declarations rules)))
    (when set-problems
      (error 'invalid-declaration-set :problems set-problems)))
  (let ((declared (make-hash-table :test 'equal))
        (bound (make-hash-table :test 'equal))
        (entries (make-hash-table :test 'equal))
        (valued (make-hash-table :test 'equal)))
    (dolist (declaration declarations)
      (setf (gethash (declaration-key declaration) declared) declaration
            (gethash (declaration-environment-name declaration) bound) declaration))
    (multiple-value-bind (counts texts) (count-variables (funcall reader))
      (multiple-value-bind (parse-problems states) (parse-variables declarations counts texts)
        (let* ((context (context-of context-function (make-lookup declared states '())))
               (judge-problems
                 (mappend (lambda (declaration)
                            (multiple-value-bind (entry value? problems)
                                (judge-declaration declaration context declared states)
                              (setf (gethash (declaration-key declaration) entries) entry)
                              (when value?
                                (setf (gethash (declaration-key declaration) valued) t))
                              problems))
                          declarations))
               (problems (append (variable-problems counts bound)
                                 parse-problems
                                 judge-problems
                                 (rule-problems rules entries valued))))
          (when problems
            (signal-invalid-configuration! problems))
          (multiple-value-bind (handles secret-problems) (resolve-secrets entries resolver)
            (when secret-problems
              (signal-invalid-configuration! secret-problems))
            (%make-effective-config :entries (with-secret-handles entries handles)
                                    :context context)))))))

(defun config-context (config)
  "The context that CONFIG was assembled with. It is the object the context
function returned, not a copy: it is the caller's own, and the caller is
responsible for not changing it."
  (check-type config effective-config)
  (%effective-config-context config))

(defun config-applicable? (config key)
  "True when KEY applies in CONFIG. Signals UNKNOWN-CONFIG-KEY for a key no
declaration has."
  (check-type config effective-config)
  (check-type key string)
  (config-entry-applicable? (%entry config key)))

(defun %entry (config key)
  "The CONFIG-ENTRY of KEY in CONFIG, or UNKNOWN-CONFIG-KEY."
  (or (gethash key (%effective-config-entries config))
      (error 'unknown-config-key :key key)))

(defun config-value (config key)
  "The value of KEY in CONFIG: the parsed value or the default, :TRUE or
:FALSE for a boolean, a SECRET-HANDLE for a secret reference. A string is a
fresh copy on each call: changing it changes nothing. NIL for an optional key
that is not set. Signals
UNKNOWN-CONFIG-KEY for a key no declaration has and INAPPLICABLE-CONFIG-KEY
for a key that does not apply."
  (check-type config effective-config)
  (check-type key string)
  (let ((entry (%entry config key)))
    (if (config-entry-applicable? entry)
        (fresh-value (config-entry-value entry))
        (error 'inapplicable-config-key :key key))))

(defun config-true? (config key)
  "True when the boolean KEY is true in CONFIG, false when it is false: the
test for a boolean, because CONFIG-VALUE gives :FALSE, which is true to IF.
Signals UNKNOWN-CONFIG-KEY for a key no declaration has,
CONFIG-KEY-NOT-BOOLEAN for a key whose declared type is not :BOOLEAN, and
INAPPLICABLE-CONFIG-KEY for a boolean key that does not apply."
  (check-type config effective-config)
  (check-type key string)
  (let ((entry (%entry config key)))
    (unless (eq :boolean (declaration-type (config-entry-declaration entry)))
      (error 'config-key-not-boolean :key key))
    (eq :true (config-value config key))))

(defun config-slice (config owner)
  "The applicable keys of OWNER in CONFIG and their values, as a fresh list
of (KEY . VALUE) pairs sorted by key, each string value a fresh copy, an unset
optional key left out: the
slice a service constructor receives (ADR 0009, step 7)."
  (check-type config effective-config)
  (check-type owner string)
  (mapcar (lambda (entry)
            (cons (declaration-key (config-entry-declaration entry))
                  (fresh-value (config-entry-value entry))))
          (sort (remove-if-not
                 (lambda (entry)
                   (and (config-entry-applicable? entry)
                        (config-entry-value entry)
                        (string= owner (declaration-owner (config-entry-declaration entry)))))
                 (alexandria:hash-table-values (%effective-config-entries config)))
                #'string< :key (lambda (entry)
                                 (declaration-key (config-entry-declaration entry))))))
