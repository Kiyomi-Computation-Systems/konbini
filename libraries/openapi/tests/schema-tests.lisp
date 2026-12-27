(in-package #:konbini.lib.openapi.tests)

;;;; The schema evaluator: CHECK-SCHEMA and VALIDATE. Schemas and instances
;;;; are written as JSON with ' for ", so that they read as JSON.

(defun schema-json (text)
  "The transport value of TEXT, JSON written with ' for the double quote."
  (parse-json (sb-ext:string-to-octets (substitute #\" #\' text) :external-format :utf-8)))

(defun schema-triples (violations)
  (mapcar (lambda (violation)
            (list (violation-instance-pointer violation)
                  (violation-schema-pointer violation)
                  (violation-keyword violation)))
          violations))

(defun schema-found (schema instance &key (profile :fragment) (pointer ""))
  "The triples VALIDATE answers for the schema and instance written as JSON."
  (schema-triples (validate (schema-json schema) pointer (schema-json instance) profile)))

(defun schema-holds? (schema instance &key (profile :fragment) (pointer ""))
  (null (schema-found schema instance :profile profile :pointer pointer)))

(defun schema-signalled (thunk)
  "(REASON POINTER KEYWORD) of the SCHEMA-INVALID that THUNK signals, or what
it answers."
  (handler-case (funcall thunk)
    (schema-invalid (condition)
      (list (schema-invalid-reason condition)
            (schema-invalid-pointer condition)
            (schema-invalid-keyword condition)))))

(defun schema-judged (schema &key (profile :fragment) (pointer ""))
  "What CHECK-SCHEMA says of the schema written as JSON: T or the fault."
  (schema-signalled (lambda () (check-schema (schema-json schema) pointer profile))))

(defun schema-reason (schema &key (profile :fragment) (pointer ""))
  "The reason CHECK-SCHEMA refuses SCHEMA with, or :ACCEPTED."
  (let ((outcome (schema-judged schema :profile profile :pointer pointer)))
    (if (eq outcome t) :accepted (first outcome))))

(defun schema-validate-reason (schema instance &key (profile :fragment) (pointer ""))
  "The reason VALIDATE signals, or :HOLDS or :FAILS."
  (let ((outcome (schema-signalled
                  (lambda ()
                    (if (schema-holds? schema instance :profile profile :pointer pointer)
                        :holds
                        :fails)))))
    (if (consp outcome) (first outcome) outcome)))

(defun schema-within (seconds thunk)
  "What THUNK answers, or :TIMEOUT when it has not answered in SECONDS."
  (handler-case (sb-ext:with-timeout seconds (funcall thunk))
    (sb-ext:timeout () :timeout)))

(defun schema-rows (rows &key (profile :fragment))
  "The rows (SCHEMA INSTANCE HOLDS?) that VALIDATE answers otherwise."
  (remove-if (lambda (row)
               (destructuring-bind (schema instance holds?) row
                 (eq holds? (schema-holds? schema instance :profile profile))))
             rows))

;;; Booleans and the empty schema

(define-test the-boolean-and-empty-schemas
  (is equal '() (schema-found "true" "1"))
  (is equal '() (schema-found "{}" "[1,{'a':null}]"))
  (is equal '(("" "" "")) (schema-found "false" "1"))
  (is equal '(("/0" "/items" "") ("/1" "/items" "")) (schema-found "{'items':false}" "[1,2]"))
  (is equal '(("" "/s" "")) (schema-found "{'s':false}" "1" :pointer "/s")))

;;; Kinds and numbers

(define-test type-judges-the-kind-of-a-value
  (is equal '() (schema-rows
                 '(("{'type':'null'}" "null" t) ("{'type':'null'}" "false" nil)
                   ("{'type':'boolean'}" "true" t) ("{'type':'boolean'}" "false" t)
                   ("{'type':'boolean'}" "null" nil) ("{'type':'boolean'}" "0" nil)
                   ("{'type':'object'}" "{}" t) ("{'type':'object'}" "[]" nil)
                   ("{'type':'array'}" "[]" t) ("{'type':'array'}" "{}" nil)
                   ("{'type':'array'}" "'a'" nil)
                   ("{'type':'string'}" "''" t) ("{'type':'string'}" "1" nil)
                   ("{'type':'number'}" "1" t) ("{'type':'number'}" "1.0" t)
                   ("{'type':'number'}" "1e2" t) ("{'type':'number'}" "-0" t)
                   ("{'type':'number'}" "1.5" t) ("{'type':'number'}" "'1'" nil)
                   ("{'type':['string','null']}" "null" t)
                   ("{'type':['string','null']}" "'a'" t)
                   ("{'type':['string','null']}" "1" nil))))
  (is equal '(("" "/type" "type")) (schema-found "{'type':'string'}" "1")))

(define-test an-integer-is-a-number-written-as-one
  (is equal '() (schema-rows
                 '(("{'type':'integer'}" "1" t) ("{'type':'integer'}" "-3" t)
                   ("{'type':'integer'}" "0" t) ("{'type':'integer'}" "1.0" nil)
                   ("{'type':'integer'}" "1e2" nil) ("{'type':'integer'}" "-0" nil)
                   ("{'type':'integer'}" "1.5" nil) ("{'type':'integer'}" "'1'" nil)
                   ("{'const':1}" "1.0" t)
                   ("{'const':1,'type':'integer'}" "1.0" nil))))
  (is equal '(("" "/type" "type")) (schema-found "{'const':1,'type':'integer'}" "1.0")))

(define-test enum-and-const-compare-as-json-values
  (is equal '() (schema-rows
                 '(("{'enum':[1,'a',null]}" "null" t) ("{'enum':[1,'a',null]}" "'a'" t)
                   ("{'enum':[1,'a',null]}" "1.0" t) ("{'enum':[1,'a',null]}" "2" nil)
                   ("{'enum':[1,'a',null]}" "'A'" nil)
                   ("{'const':{'a':1,'b':[2]}}" "{'b':[2.0],'a':1}" t)
                   ("{'const':{'a':1,'b':[2]}}" "{'a':1}" nil)
                   ("{'const':false}" "false" t) ("{'const':false}" "null" nil))))
  (is equal '(("" "/enum" "enum")) (schema-found "{'enum':[2]}" "1"))
  (is equal '(("" "/const" "const")) (schema-found "{'const':2}" "1")))

(define-test bounds-are-compared-exactly
  (is equal '() (schema-rows
                 '(("{'minimum':2}" "2" t) ("{'minimum':2}" "1" nil) ("{'minimum':2}" "3" t)
                   ("{'maximum':2}" "2" t) ("{'maximum':2}" "3" nil) ("{'maximum':2}" "1" t)
                   ("{'exclusiveMinimum':2}" "2" nil) ("{'exclusiveMinimum':2}" "2.5" t)
                   ("{'exclusiveMinimum':2}" "1" nil)
                   ("{'exclusiveMaximum':2}" "2" nil) ("{'exclusiveMaximum':2}" "1.5" t)
                   ("{'exclusiveMaximum':2}" "3" nil)
                   ("{'maximum':9007199254740993}" "9007199254740992.0" t)
                   ("{'maximum':9007199254740992.0}" "9007199254740993" nil)
                   ("{'minimum':9007199254740993}" "9007199254740992.0" nil)
                   ("{'minimum':9007199254740992.0}" "9007199254740993" t)
                   ("{'maximum':0.1}" "0.1" t)
                   ("{'minimum':2,'maximum':2}" "'3'" t)
                   ("{'exclusiveMinimum':2}" "null" t))))
  (is equal '(("" "/minimum" "minimum")) (schema-found "{'minimum':2}" "1"))
  (is equal '(("" "/maximum" "maximum")) (schema-found "{'maximum':2}" "3"))
  (is equal '(("" "/exclusiveMinimum" "exclusiveMinimum"))
      (schema-found "{'exclusiveMinimum':2}" "2"))
  (is equal '(("" "/exclusiveMaximum" "exclusiveMaximum"))
      (schema-found "{'exclusiveMaximum':2}" "2")))

;;; Strings

(define-test string-lengths-count-characters
  (is equal '() (schema-rows
                 '(("{'minLength':2}" "'ab'" t) ("{'minLength':2}" "'a'" nil)
                   ("{'maxLength':2}" "'ab'" t) ("{'maxLength':2}" "'abc'" nil)
                   ;; one character beyond the basic plane, written as a pair
                   ("{'maxLength':1}" "'\\ud83d\\ude00'" t)
                   ("{'minLength':2}" "'\\ud83d\\ude00'" nil)
                   ("{'minLength':2}" "5" t) ("{'maxLength':0}" "[1]" t))))
  (is equal '(("" "/minLength" "minLength")) (schema-found "{'minLength':2}" "'a'"))
  (is equal '(("" "/maxLength" "maxLength")) (schema-found "{'maxLength':0}" "'a'")))

;;; Arrays

(define-test array-keywords
  (is equal '() (schema-rows
                 '(("{'items':{'type':'string'}}" "[]" t)
                   ("{'items':{'type':'string'}}" "['a','b']" t)
                   ("{'items':{'type':'string'}}" "['a',1]" nil)
                   ("{'items':{'type':'string'}}" "{'a':1}" t)
                   ("{'minItems':2}" "[1,2]" t) ("{'minItems':2}" "[1]" nil)
                   ("{'maxItems':2}" "[1,2]" t) ("{'maxItems':2}" "[1,2,3]" nil)
                   ("{'minItems':1}" "''" t) ("{'maxItems':0}" "'ab'" t)
                   ("{'uniqueItems':true}" "[]" t) ("{'uniqueItems':true}" "[1,2,3]" t)
                   ("{'uniqueItems':true}" "[1,2,1]" nil)
                   ("{'uniqueItems':true}" "[1,1.0]" nil)
                   ("{'uniqueItems':true}" "[0,-0]" nil)
                   ("{'uniqueItems':true}" "[9007199254740993,9007199254740992.0]" t)
                   ("{'uniqueItems':true}" "['a','a']" nil)
                   ("{'uniqueItems':true}" "['a','A',null,false,true,0,'0',[],{}]" t)
                   ("{'uniqueItems':true}" "[null,null]" nil)
                   ("{'uniqueItems':true}" "[[1,2],[2,1],[1],[1,2,3]]" t)
                   ("{'uniqueItems':true}" "[[1,[2]],[1,[2.0]]]" nil)
                   ("{'uniqueItems':true}" "[{'a':1,'b':2},{'b':2,'a':1}]" nil)
                   ("{'uniqueItems':true}" "[{'a':1},{'a':2},{'b':1},{'a':1,'b':1},{}]" t)
                   ("{'uniqueItems':false}" "[1,1]" t)
                   ("{'uniqueItems':true}" "{'a':1,'b':1}" t))))
  (is equal '(("/1" "/items/type" "type") ("/3" "/items/type" "type"))
      (schema-found "{'items':{'type':'string'}}" "['a',1,'b',2]"))
  (is equal '(("" "/minItems" "minItems")) (schema-found "{'minItems':1}" "[]"))
  (is equal '(("" "/maxItems" "maxItems")) (schema-found "{'maxItems':0}" "[1]"))
  (is equal '(("" "/uniqueItems" "uniqueItems"))
      (schema-found "{'uniqueItems':true}" "[1,1,1]")))

(defun schema-gen-element (random depth)
  "A small transport value, often equal to another."
  (ecase (draw-below random (if (< depth 2) 8 6))
    (0 (draw-below random 3))
    (1 (coerce (draw-below random 3) 'double-float))
    (2 (draw-choice random #("" "a" "b")))
    (3 :true)
    (4 :null)
    (5 :false)
    (6 (json-array-from-list
        (schema-list (draw-below random 3)
                        (lambda () (schema-gen-element random (1+ depth))))))
    (7 (if (zerop (draw-below random 2))
           (json-object "a" (schema-gen-element random (1+ depth))
                        "b" (schema-gen-element random (1+ depth)))
           (json-object "b" (schema-gen-element random (1+ depth))
                        "a" (schema-gen-element random (1+ depth)))))))

(defun schema-list (count make)
  "COUNT results of calling MAKE."
  (if (zerop count)
      '()
      (cons (funcall make) (schema-list (1- count) make))))

(defun schema-gen-array (random)
  "An array of two elements or more; about half the time one is put in twice."
  (let ((elements (schema-list (+ 2 (draw-below random 4))
                               (lambda () (schema-gen-element random 0)))))
    (json-array-from-list
     (if (zerop (draw-below random 2))
         elements
         (cons (draw-choice random (coerce elements 'vector)) elements)))))

(define-test unique-items-agrees-with-json-equality
  (let ((schema (schema-json "{'uniqueItems':true}"))
        (held 0)
        (refused 0))
    (true (check-property
           "uniqueItems is that no two elements are JSON-EQUAL?"
           #'schema-gen-array
           (lambda (array)
             (let ((holds? (null (validate schema "" array :fragment)))
                   (elements (coerce array 'list)))
               (if holds? (incf held) (incf refused))
               (eq holds?
                   (notany (lambda (tail)
                             (some (lambda (other) (json-equal? (first tail) other))
                                   (rest tail)))
                           (maplist #'identity elements)))))
           :cases 600))
    (true (<= 100 held))
    (true (<= 200 refused))))

;;; Objects

(define-test properties-and-additional-properties
  (is equal '() (schema-rows
                 '(("{'properties':{'a':{'type':'string'}}}" "{'a':'x'}" t)
                   ("{'properties':{'a':{'type':'string'}}}" "{'b':1}" t)
                   ("{'properties':{'a':{'type':'string'}}}" "{'a':1}" nil)
                   ("{'properties':{'a':{'type':'string'}}}" "[1]" t)
                   ("{'properties':{'a':true},'additionalProperties':false}" "{'a':1}" t)
                   ("{'properties':{'a':true},'additionalProperties':false}" "{'b':1}" nil)
                   ("{'additionalProperties':{'type':'integer'}}" "{'b':1,'c':2}" t)
                   ("{'additionalProperties':{'type':'integer'}}" "{'b':1,'c':'x'}" nil)
                   ("{'additionalProperties':false}" "[1]" t))))
  ;; instance order, not the order of the properties
  (is equal '(("/b" "/properties/b/type" "type") ("/a" "/properties/a/type" "type"))
      (schema-found "{'properties':{'a':{'type':'string'},'b':{'type':'string'}}}"
                    "{'b':1,'a':2}"))
  (is equal '(("/z" "/additionalProperties" ""))
      (schema-found "{'properties':{'a':true},'additionalProperties':false}" "{'a':1,'z':2}")))

(define-test pointers-escape-the-tilde-and-the-solidus
  (is equal '(("/a~1b~0c" "/properties/a~1b~0c/type" "type"))
      (schema-found "{'properties':{'a/b~c':{'type':'string'}}}" "{'a/b~c':1}"))
  (is equal '(("/~01/0" "/additionalProperties/items/type" "type"))
      (schema-found "{'additionalProperties':{'items':{'type':'string'}}}" "{'~1':[1]}")))

(define-test required-names-each-missing-member
  (is equal '(("" "/required/0" "required") ("" "/required/2" "required"))
      (schema-found "{'required':['a','b','c']}" "{'b':1}"))
  ;; the pointer says which name is missing, escaped names and all
  (is equal '(("" "/required/1" "required"))
      (schema-found "{'required':['a','b']}" "{'a':1}"))
  (is equal '() (schema-rows '(("{'required':[]}" "{}" t)
                               ("{'required':['a']}" "{'a':null}" t)
                               ("{'required':['a']}" "[]" t)
                               ("{'required':['a']}" "'a'" t)))))

(define-test member-counts
  (is equal '() (schema-rows '(("{'minProperties':1}" "{'a':1}" t)
                               ("{'minProperties':1}" "{}" nil)
                               ("{'maxProperties':1}" "{'a':1}" t)
                               ("{'maxProperties':1}" "{'a':1,'b':2}" nil)
                               ("{'minProperties':1}" "[]" t)
                               ("{'maxProperties':0}" "[1]" t))))
  (is equal '(("" "/minProperties" "minProperties")) (schema-found "{'minProperties':1}" "{}"))
  (is equal '(("" "/maxProperties" "maxProperties"))
      (schema-found "{'maxProperties':0}" "{'a':1}")))

(define-test dependent-schemas-apply-to-the-whole-object
  (let ((schema "{'dependentSchemas':{'a':{'required':['b']},'c':{'required':['d']}}}"))
    (is equal '() (schema-found schema "{}" :profile :official))
    (is equal '() (schema-found schema "{'a':1,'b':2}" :profile :official))
    (is equal '() (schema-found schema "[1]" :profile :official))
    (is equal '(("" "/dependentSchemas/c/required/0" "required")
                ("" "/dependentSchemas/a/required/0" "required"))
        (schema-found schema "{'c':1,'a':2}" :profile :official))))

;;; unevaluatedProperties: each row is one an evaluator that ignores the
;;; annotations of the keyword named would answer otherwise.

(defun schema-unevaluated (keywords instance)
  "The instance pointers that unevaluatedProperties refuses in INSTANCE under
the schema with the members KEYWORDS, or :OTHER when something else fails."
  (let ((found (schema-found (format nil "{~A,'unevaluatedProperties':false,~
                                          '$defs':{'a':{'properties':{'a':true}},~
                                          'd':{'$dynamicAnchor':'m','properties':{'d':true}}}}"
                                     keywords)
                             instance :profile :official)))
    (if (every (lambda (triple) (string= (second triple) "/unevaluatedProperties")) found)
        (mapcar #'first found)
        :other)))

(define-test unevaluated-properties-knows-what-ref-evaluated
  (is equal '("/z") (schema-unevaluated "'$ref':'#/$defs/a'" "{'a':1,'z':1}")))

(define-test unevaluated-properties-knows-what-dynamic-ref-evaluated
  (is equal '("/z") (schema-unevaluated "'$dynamicRef':'#m'" "{'d':1,'z':1}")))

(define-test unevaluated-properties-knows-what-all-of-evaluated
  (is equal '("/z") (schema-unevaluated
                     "'allOf':[{'properties':{'a':true}},{'properties':{'b':true}}]"
                     "{'a':1,'b':1,'z':1}")))

(define-test unevaluated-properties-counts-every-branch-of-any-of-that-holds
  (is equal '("/z") (schema-unevaluated
                     "'anyOf':[{'properties':{'a':true}},{'properties':{'b':true}}]"
                     "{'a':1,'b':1,'z':1}")))

(define-test unevaluated-properties-counts-nothing-of-a-failing-branch
  (is equal '("/a" "/b")
      (let ((found (schema-found "{'anyOf':[{'required':['q'],'properties':{'a':true}},true],
                                   'properties':{'c':true},'unevaluatedProperties':false}"
                                 "{'a':1,'b':1,'c':1}" :profile :official)))
        (mapcar #'first found))))

(define-test unevaluated-properties-knows-what-one-of-evaluated
  (is equal '("/z") (schema-unevaluated
                     "'oneOf':[{'required':['q'],'properties':{'z':true}},{'properties':{'a':true}}]"
                     "{'a':1,'z':1}")))

(define-test unevaluated-properties-knows-what-if-and-then-evaluated
  (is equal '("/z") (schema-unevaluated
                     "'if':{'properties':{'i':true}},'then':{'properties':{'t':true}},
                      'else':{'properties':{'z':true}}"
                     "{'i':1,'t':1,'z':1}")))

(define-test unevaluated-properties-knows-what-else-evaluated
  (is equal '("/i" "/t") (schema-unevaluated
                          "'if':{'required':['q'],'properties':{'i':true}},
                           'then':{'properties':{'t':true}},'else':{'properties':{'e':true}}"
                          "{'i':1,'t':1,'e':1}")))

(define-test unevaluated-properties-counts-the-dependent-schemas-applied
  (is equal '("/z") (schema-unevaluated
                     "'dependentSchemas':{'a':{'properties':{'a':true,'b':true}},
                                          'q':{'properties':{'z':true}}}"
                     "{'a':1,'b':1,'z':1}")))

(define-test not-evaluates-nothing
  (is equal '("/a") (schema-unevaluated
                     "'not':{'not':{'properties':{'a':true}}}" "{'a':1}")))

(define-test unevaluated-properties-sees-two-levels-down
  (is equal '("/z") (schema-unevaluated
                     "'allOf':[{'anyOf':[{'$ref':'#/$defs/a'}]}]" "{'a':1,'z':1}")))

(define-test unevaluated-properties-counts-the-keywords-of-its-own-object
  (is equal '("/z") (schema-unevaluated
                     "'properties':{'a':true},'patternProperties':{'^p':true}"
                     "{'a':1,'p1':1,'z':1}"))
  (is equal '() (schema-unevaluated "'additionalProperties':true" "{'a':1,'z':1}"))
  ;; a property that fails is evaluated all the same
  (is equal '(("/a" "/properties/a/type" "type"))
      (schema-found "{'properties':{'a':{'type':'string'}},'unevaluatedProperties':false}"
                    "{'a':1}" :profile :official)))

(define-test unevaluated-properties-counts-what-applied-schemas-made-of-the-rest
  (is equal '() (schema-unevaluated "'allOf':[{'additionalProperties':true}]" "{'z':1}"))
  (is equal '() (schema-unevaluated "'allOf':[{'unevaluatedProperties':true}]" "{'z':1}"))
  (is equal '() (schema-unevaluated "'allOf':[{'patternProperties':{'^z':true}}]" "{'z':1}")))

(define-test unevaluated-properties-is-a-schema
  (is equal '(("/z" "/unevaluatedProperties/type" "type"))
      (schema-found "{'properties':{'a':true},'unevaluatedProperties':{'type':'string'}}"
                    "{'a':1,'z':1}" :profile :official))
  (is equal '() (schema-found "{'unevaluatedProperties':false}" "[1]" :profile :official))
  ;; a cousin's annotations are not seen
  (is equal '(("/a" "/allOf/1/unevaluatedProperties" ""))
      (schema-found "{'allOf':[{'properties':{'a':true}},{'unevaluatedProperties':false}]}"
                    "{'a':1}" :profile :official)))

(define-test property-names-judge-each-name
  (is equal '(("/BB" "/propertyNames/enum" "enum"))
      (schema-found "{'propertyNames':{'enum':['a','b']}}" "{'a':1,'BB':2}" :profile :official))
  (is equal '() (schema-found "{'propertyNames':false}" "[1]" :profile :official))
  (is equal '() (schema-found "{'propertyNames':false}" "{}" :profile :official))
  ;; the schema of the names may be the schema of the object
  (is equal '() (schema-found "{'propertyNames':{'$ref':'#'}}" "{'a':1}" :profile :official)))

;;; In place

(define-test all-of-any-of-one-of-and-not
  (is equal '() (schema-rows '(("{'allOf':[{'type':'integer'},{'minimum':1}]}" "1" t)
                               ("{'allOf':[{'type':'integer'},{'minimum':1}]}" "0" nil)
                               ("{'anyOf':[{'type':'string'},{'minimum':1}]}" "2" t)
                               ("{'anyOf':[{'type':'string'},{'minimum':1}]}" "0" nil)
                               ("{'anyOf':[{'minimum':1},{'maximum':3}]}" "2" t)
                               ("{'oneOf':[{'type':'string'},{'minimum':1}]}" "2" t)
                               ("{'oneOf':[{'minimum':1},{'maximum':3}]}" "2" nil)
                               ("{'oneOf':[{'minimum':1},{'maximum':3}]}" "4" t)
                               ("{'oneOf':[{'type':'string'},{'minimum':1}]}" "0" nil)
                               ("{'not':{'type':'string'}}" "1" t)
                               ("{'not':{'type':'string'}}" "'a'" nil))))
  (is equal '(("" "/allOf/0/type" "type") ("" "/allOf/1/minimum" "minimum"))
      (schema-found "{'allOf':[{'type':'string'},{'minimum':1}]}" "0"))
  (is equal '(("" "/anyOf" "anyOf")) (schema-found "{'anyOf':[false,false]}" "1"))
  (is equal '(("" "/oneOf" "oneOf")) (schema-found "{'oneOf':[true,true]}" "1"))
  (is equal '(("" "/oneOf" "oneOf")) (schema-found "{'oneOf':[false]}" "1"))
  (is equal '(("" "/not" "not")) (schema-found "{'not':true}" "1")))

(define-test if-then-and-else-take-a-side
  (let ((schema "{'if':{'type':'integer'},'then':{'const':5},'else':{'type':'string'}}"))
    (is equal '() (schema-found schema "5" :profile :official))
    (is equal '() (schema-found schema "'a'" :profile :official))
    (is equal '(("" "/then/const" "const")) (schema-found schema "6" :profile :official))
    (is equal '(("" "/else/type" "type")) (schema-found schema "null" :profile :official))
    (is equal '() (schema-found "{'if':false}" "1" :profile :official))
    (is equal '() (schema-found "{'if':true}" "1" :profile :official))
    (is equal '() (schema-found "{'then':false,'else':false}" "1" :profile :official))))

(define-test references-are-followed
  (let ((document "{'components':{'schemas':{'s':{'type':'string'},
                   'o':{'properties':{'a':{'$ref':'#/components/schemas/s'}}},
                   'a~/b':{'type':'null'},'r':{'$ref':'#/components/schemas/a~0~1b'},
                   'n':{'$ref':'#/components/schemas/list/allOf/1'},
                   'list':{'allOf':[true,{'type':'null'}]}}}}"))
    (is equal '(("/a" "/components/schemas/s/type" "type"))
        (schema-found document "{'a':1}" :pointer "/components/schemas/o"))
    (is equal '() (schema-found document "null" :pointer "/components/schemas/r"))
    (is equal '(("" "/components/schemas/a~0~1b/type" "type"))
        (schema-found document "1" :pointer "/components/schemas/r"))
    (is equal '(("" "/components/schemas/list/allOf/1/type" "type"))
        (schema-found document "1" :pointer "/components/schemas/n")))
  (is equal '(("" "/$defs/s/type" "type"))
      (schema-found "{'$dynamicRef':'#meta','$defs':{'s':{'$dynamicAnchor':'meta','type':'null'}}}"
                    "1" :profile :official)))

(define-test notes-hold-for-everything
  (is equal '() (schema-found "{'$comment':1,'title':'t','description':'d','default':{'bogus':1},
                                'example':2,'examples':[3],'deprecated':true,'readOnly':true,
                                'writeOnly':true,'discriminator':{},'externalDocs':{},'x-a':{'$ref':5}}"
                              "1"))
  (is equal '() (schema-found "{'$comment':'c','$defs':{'a':{'bogus':1}},'$id':'i','$schema':'s',
                                '$dynamicAnchor':'a','default':1,'description':'d'}"
                              "1" :profile :official)))

;;; Order and limit

(define-test violations-come-in-the-order-of-the-keywords
  (is equal '("type" "enum" "const" "minLength" "maxLength")
      (mapcar #'third (schema-found "{'maxLength':1,'minLength':9,'const':1,'enum':[1],'type':'null'}"
                                    "'ab'")))
  (is equal '("minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum")
      (mapcar #'third (schema-found "{'exclusiveMaximum':0,'exclusiveMinimum':9,'maximum':0,
                                      'minimum':9}" "5")))
  (is equal '("type" "type" "minItems" "uniqueItems")
      (mapcar #'third (schema-found "{'uniqueItems':true,'minItems':9,'items':{'type':'null'}}"
                                    "[1,1]"))))

(define-test object-violations-come-in-the-order-of-the-keywords
  (is equal '("/properties/a/type" "/patternProperties/b/type" "/additionalProperties"
              "/propertyNames/enum" "/required/0" "/minProperties" "/dependentSchemas/a/required/0"
              "/$ref/none")
      (mapcar (lambda (triple)
                (if (string= (second triple) "/$defs/r/required/0") "/$ref/none" (second triple)))
              (schema-found "{'$ref':'#/$defs/r','dependentSchemas':{'a':{'required':['q']}},
                              'minProperties':9,'required':['q'],'propertyNames':{'enum':['a','b']},
                              'additionalProperties':false,
                              'patternProperties':{'b':{'type':'null'}},
                              'properties':{'a':{'type':'null'}},
                              '$defs':{'r':{'required':['q']}}}"
                            "{'a':1,'b':1,'c':1}" :profile :official))))

(define-test in-place-violations-come-in-order-and-unevaluated-last
  (is equal '("$ref" "$dynamicRef" "allOf" "anyOf" "oneOf" "not" "then" "unevaluated")
      (mapcar (lambda (triple)
                (let ((pointer (second triple)))
                  (cond ((string= pointer "/$defs/r/type") "$ref")
                        ((string= pointer "/$defs/d/type") "$dynamicRef")
                        ((string= pointer "/allOf/0/type") "allOf")
                        ((string= pointer "/then/type") "then")
                        ((string= pointer "/unevaluatedProperties") "unevaluated")
                        (t (third triple)))))
              (schema-found "{'unevaluatedProperties':false,'if':true,'then':{'type':'null'},
                              'not':true,'oneOf':[false],'anyOf':[false],'allOf':[{'type':'null'}],
                              '$dynamicRef':'#d','$ref':'#/$defs/r',
                              '$defs':{'r':{'type':'null'},'d':{'$dynamicAnchor':'d','type':'null'}}}"
                            "{'z':1}" :profile :official))))

(defun schema-numbers (count)
  (json-array-from-list (schema-list count (lambda () 1))))

(define-test at-most-sixteen-violations-are-answered-and-they-are-the-first
  (let ((found (schema-triples (validate (schema-json "{'items':{'type':'null'}}") ""
                                         (schema-numbers 40) :fragment))))
    (is = 16 +violation-limit+)
    (is = 16 (length found))
    (is equal '("/0" "/items/type" "type") (first found))
    (is equal '("/15" "/items/type" "type") (car (last found))))
  (is = 16 (length (validate (schema-json "{'allOf':[{'items':{'type':'null'}},
                                                     {'items':{'type':'null'}}]}")
                             "" (schema-numbers 10) :fragment)))
  (is equal '("/5" "/allOf/1/items/type" "type")
      (car (last (schema-triples
                  (validate (schema-json "{'allOf':[{'items':{'type':'null'}},
                                                    {'items':{'type':'null'}}]}")
                            "" (schema-numbers 10) :fragment))))))

;;; Faults met while evaluating

(define-test a-bad-schema-is-signalled-only-when-it-is-reached
  (is eq :unknown-keyword (schema-validate-reason "{'bogus':1}" "1"))
  (is equal '(:unknown-keyword "/properties/a" "bogus")
      (schema-signalled (lambda () (schema-found "{'properties':{'a':{'bogus':1}}}" "{'a':1}"))))
  (is eq :holds (schema-validate-reason "{'properties':{'a':{'bogus':1}}}" "{'b':1}"))
  (is eq :holds (schema-validate-reason "{'items':{'$ref':'#/components/schemas/none'}}" "[]"))
  (is eq :missing-reference
      (schema-validate-reason "{'items':{'$ref':'#/components/schemas/none'}}" "[1]"))
  (is eq :not-a-schema (schema-validate-reason "{'items':5}" "[1]"))
  (is eq :not-a-schema (schema-validate-reason "5" "1"))
  (is eq :missing-reference (schema-validate-reason "{}" "1" :pointer "/none"))
  (is eq :bad-keyword-value (schema-validate-reason "{'minLength':1.0}" "1"))
  (is eq :bad-keyword-value (schema-validate-reason "{'required':5}" "1"))
  (is eq :bad-reference (schema-validate-reason "{'$ref':'other.json#/a'}" "1"))
  (is eq :bad-reference
      (schema-validate-reason "{'$dynamicRef':'#none'}" "1" :profile :official))
  (is eq :bad-keyword-value
      (schema-validate-reason "{'properties':{'a':{'$id':'x'}}}" "{'a':1}" :profile :official)))

(define-test the-arguments-are-checked
  (fail (check-schema 'no "" :fragment) type-error)
  (fail (check-schema :true "a" :fragment) type-error)
  (fail (check-schema :true "/~2" :fragment) type-error)
  (fail (check-schema :true 1 :fragment) type-error)
  (fail (check-schema :true "" :other) type-error)
  (fail (validate :true "" 'no :fragment) type-error)
  (fail (validate 'no "" 1 :fragment) type-error)
  (fail (validate :true nil 1 :fragment) type-error)
  (fail (validate :true "" 1 :other) type-error))

;;; CHECK-SCHEMA

(define-test check-schema-answers-true-for-a-schema-of-the-profile
  (is eq t (schema-judged "true"))
  (is eq t (schema-judged "false"))
  (is eq t (schema-judged "{}"))
  (is eq t (schema-judged "{'$defs':{'a':{'type':'null'}},'$id':'i','$schema':'s'}"
                          :profile :official)))

(define-test check-schema-reasons-and-places
  (is equal '(:missing-reference "/none" nil) (schema-judged "{}" :pointer "/none"))
  (is equal '(:missing-reference "" "$ref")
      (schema-judged "{'$ref':'#/components/schemas/none'}"))
  (is equal '(:not-a-schema "/items" nil) (schema-judged "{'items':5}"))
  (is equal '(:not-a-schema "" nil) (schema-judged "'a'"))
  (is equal '(:not-a-schema "/allOf/1" nil) (schema-judged "{'allOf':[true,null]}"))
  (is equal '(:unknown-keyword "/not" "bogus") (schema-judged "{'not':{'bogus':1}}"))
  (is equal '(:bad-keyword-value "" "type") (schema-judged "{'type':'int'}"))
  (is equal '(:bad-reference "" "$ref") (schema-judged "{'$ref':5}"))
  (is equal '(:bad-pattern "" "pattern") (schema-judged "{'pattern':'\\\\w'}"))
  (is equal '(:bad-pattern "" "patternProperties")
      (schema-judged "{'patternProperties':{'\\\\w':true}}" :profile :official))
  (is equal '(:unknown-format "" "format") (schema-judged "{'format':'int32'}")))

(define-test check-schema-refuses-keyword-values-of-the-wrong-shape
  (is equal '()
      (remove-if
       (lambda (schema) (eq :bad-keyword-value (schema-reason schema)))
       '("{'type':'int'}" "{'type':[]}" "{'type':['string','string']}" "{'type':['string','x']}"
         "{'type':5}" "{'enum':[]}" "{'enum':'a'}" "{'required':'a'}" "{'required':[1]}"
         "{'required':['a','a']}" "{'required':{}}" "{'minLength':-1}" "{'minLength':1.0}"
         "{'maxLength':'1'}" "{'minItems':-1}" "{'maxItems':1.5}" "{'minProperties':null}"
         "{'maxProperties':-2}" "{'allOf':[]}" "{'anyOf':[]}" "{'oneOf':[]}" "{'allOf':{}}"
         "{'anyOf':true}" "{'oneOf':5}" "{'minimum':'1'}" "{'maximum':null}"
         "{'exclusiveMinimum':true}" "{'exclusiveMaximum':[]}" "{'properties':[]}"
         "{'properties':true}" "{'pattern':5}" "{'format':5}" "{'uniqueItems':1}"
         "{'uniqueItems':'true'}")))
  (is equal '()
      (remove-if
       (lambda (schema) (eq :bad-keyword-value (schema-reason schema :profile :official)))
       '("{'patternProperties':[]}" "{'dependentSchemas':[]}" "{'$defs':[]}"
         "{'$defs':{'a':{'$id':'x'}}}" "{'items':{'$schema':'x'}}"
         "{'$defs':{'a':{'$dynamicAnchor':'m'},'b':{'$dynamicAnchor':'m'}}}")))
  (is eq :accepted (schema-reason "{'required':[],'type':['null','object','array','string','number',
                                   'integer','boolean'],'minLength':0,'enum':[null]}")))

(define-test check-schema-reads-references
  (is equal '()
      (remove-if
       (lambda (schema) (eq :bad-reference (schema-reason schema)))
       '("{'$ref':null}" "{'$ref':'#/$defs/a'}" "{'$ref':'#'}" "{'$ref':'a.json'}"
         "{'$ref':'#anchor'}" "{'$ref':'#/components/schemas/a%20b'}"
         "{'$ref':'#/components/schemas/a~2'}" "{'$ref':'/components/schemas/a'}"
         "{'$ref':''}" "{'$ref':'#/components/responses/a'}")))
  (is equal '()
      (remove-if
       (lambda (schema) (eq :bad-reference (schema-reason schema :profile :official)))
       '("{'$ref':'a.json#/x'}" "{'$ref':'#meta'}" "{'$dynamicRef':5}" "{'$dynamicRef':'#'}"
         "{'$dynamicRef':'#none'}" "{'$dynamicRef':'m'}" "{'$dynamicRef':'#/$defs/a'}"
         "{'$ref':'#/a%41'}")))
  ;; a pointer into an array takes a plain index only
  (is equal '()
      (remove-if
       (lambda (token)
         (eq :missing-reference
             (schema-reason (format nil "{'allOf':[true,true],'not':{'$ref':'#/allOf/~A'}}" token)
                            :profile :official)))
       '("2" "01" "-" "-1" "a" "" "+1"))))

(defparameter *schema-fragment-keyword-rows*
  '(("$comment" "'c'") ("$ref" "'#/components/schemas/t'") ("type" "'null'") ("enum" "[1]")
    ("const" "1") ("properties" "{}") ("required" "[]") ("additionalProperties" "true")
    ("minProperties" "0") ("maxProperties" "0") ("items" "true") ("minItems" "0")
    ("maxItems" "0") ("uniqueItems" "true") ("minLength" "0") ("maxLength" "0")
    ("pattern" "'a'") ("format" "'uuid'") ("minimum" "0") ("maximum" "0")
    ("exclusiveMinimum" "0") ("exclusiveMaximum" "0") ("allOf" "[true]") ("anyOf" "[true]")
    ("oneOf" "[true]") ("not" "true") ("title" "'t'") ("description" "'d'") ("default" "1")
    ("example" "1") ("examples" "[1]") ("deprecated" "true") ("readOnly" "true")
    ("writeOnly" "true") ("discriminator" "{}") ("externalDocs" "{}") ("x-anything" "1")))

(defparameter *schema-official-keyword-rows*
  '(("$comment" "'c'") ("$defs" "{}") ("$dynamicAnchor" "'m'") ("$dynamicRef" "'#t'")
    ("$id" "'i'") ("$ref" "'#/$defs/t'") ("$schema" "'s'") ("additionalProperties" "true")
    ("allOf" "[true]") ("anyOf" "[true]") ("const" "1") ("default" "1")
    ("dependentSchemas" "{}") ("description" "'d'") ("else" "true") ("enum" "[1]")
    ("format" "'email'") ("if" "true") ("items" "true") ("maxProperties" "0")
    ("minItems" "0") ("minProperties" "0") ("not" "true") ("oneOf" "[true]")
    ("pattern" "'a'") ("patternProperties" "{}") ("properties" "{}") ("propertyNames" "true")
    ("required" "[]") ("then" "true") ("type" "'null'") ("unevaluatedProperties" "true")))

(defun schema-keyword-reason (name value profile)
  (schema-reason
   (format nil "{'s':{'~A':~A},'components':{'schemas':{'t':true}},~
                '$defs':{'t':{'$dynamicAnchor':'t'}}}"
           name value)
   :profile profile :pointer "/s"))

(defun schema-keyword-reason-at-root (name value profile)
  "As SCHEMA-KEYWORD-REASON, for a keyword allowed at the root only."
  (schema-reason (format nil "{'~A':~A}" name value) :profile profile))

(defun schema-used-keywords (schema)
  "The keywords the schema SCHEMA and the schemas under it use."
  (let ((used (make-hash-table :test 'equal)))
    (labels ((walk (schema)
               (when (json-object? schema)
                 (mapc (lambda (member)
                         (destructuring-bind (name . value) member
                           (setf (gethash name used) t)
                           (cond ((member name '("properties" "$defs" "patternProperties"
                                                 "dependentSchemas")
                                          :test #'string=)
                                  (mapc (lambda (named) (walk (cdr named)))
                                        (json-object-members value)))
                                 ((member name '("allOf" "anyOf" "oneOf") :test #'string=)
                                  (map nil #'walk value))
                                 ((member name '("items" "additionalProperties" "propertyNames"
                                                 "unevaluatedProperties" "not" "if" "then" "else")
                                          :test #'string=)
                                  (walk value)))))
                       (json-object-members schema)))))
      (walk schema)
      (alexandria:hash-table-keys used))))

(defun schema-sorted (names)
  (sort (copy-list names) #'string<))

(defparameter *schema-fragment-keyword-list*
  '("$comment" "$ref" "type" "enum" "const" "properties" "required" "additionalProperties"
    "minProperties" "maxProperties" "items" "minItems" "maxItems" "uniqueItems" "minLength"
    "maxLength" "pattern" "format" "minimum" "maximum" "exclusiveMinimum" "exclusiveMaximum"
    "allOf" "anyOf" "oneOf" "not" "title" "description" "default" "example" "examples"
    "deprecated" "readOnly" "writeOnly" "discriminator" "externalDocs"))

(defparameter *schema-note-keywords*
  '("$comment" "$defs" "$id" "$schema" "$dynamicAnchor" "default" "description" "title"
    "example" "examples" "deprecated" "readOnly" "writeOnly" "discriminator" "externalDocs")
  "The keywords that are not evaluated and hold for everything.")

(define-test each-profile-holds-exactly-its-keywords
  (is equal (schema-sorted (schema-used-keywords (official-schema)))
      (schema-sorted konbini.lib.openapi::*official-keywords*))
  (is equal (schema-sorted *schema-fragment-keyword-list*)
      (schema-sorted konbini.lib.openapi::*fragment-keywords*))
  ;; a keyword is evaluated, or is one of the three evaluated apart, or a note
  (is equal '()
      (set-difference (union konbini.lib.openapi::*official-keywords*
                             konbini.lib.openapi::*fragment-keywords*
                             :test #'string=)
                      (append konbini.lib.openapi::*evaluation-order*
                              '("then" "else" "unevaluatedProperties")
                              *schema-note-keywords*)
                      :test #'string=))
  (is equal '()
      (remove-if (lambda (row)
                   (eq :accepted (schema-keyword-reason (first row) (second row) :fragment)))
                 *schema-fragment-keyword-rows*))
  (is equal '()
      (remove-if (lambda (row)
                   (eq :accepted
                       (if (member (first row) '("$id" "$schema") :test #'string=)
                           (schema-keyword-reason-at-root (first row) (second row) :official)
                           (schema-keyword-reason (first row) (second row) :official))))
                 *schema-official-keyword-rows*))
  (is equal '()
      (remove-if (lambda (name)
                   (eq :unknown-keyword (schema-keyword-reason name "true" :fragment)))
                 '("$id" "$schema" "$anchor" "$anchor-x" "$dynamicRef" "$dynamicAnchor"
                   "$recursiveRef" "$defs" "nullable" "unevaluatedProperties" "patternProperties"
                   "propertyNames" "if" "then" "else" "dependentSchemas" "multipleOf" "bogus"
                   "Type" "x" "X-a")))
  (is equal '()
      (remove-if (lambda (name)
                   (eq :unknown-keyword (schema-keyword-reason name "true" :official)))
                 '("x-anything" "$anchor" "$anchor-x" "$recursiveRef" "nullable" "title"
                   "minLength" "minimum" "maximum" "maxItems" "uniqueItems" "multipleOf"
                   "bogus"))))

(define-test a-keyword-name-is-not-a-keyword-among-the-properties
  (is eq t (schema-judged "{'properties':{'type':{},'$id':{},'bogus':{'type':'null'}}}"))
  (is eq t (schema-judged "{'properties':{'nullable':true},'required':['$defs']}")))

(define-test data-values-are-not-judged-as-schemas
  (is eq t (schema-judged "{'default':{'bogus':1},'example':{'$ref':5},
                            'examples':[{'type':'x'}],'const':{'bogus':1},
                            'enum':[{'$ref':'#/nowhere'}]}")))

(define-test a-ring-through-properties-is-walked-once
  (is eq t (schema-within
            5 (lambda ()
                (schema-judged "{'components':{'schemas':{'t':{'properties':{
                                'l':{'$ref':'#/components/schemas/t'},
                                'r':{'$ref':'#/components/schemas/t'}},
                                'items':{'$ref':'#/components/schemas/t'},
                                'additionalProperties':{'$ref':'#/components/schemas/t'}}}}}"
                               :pointer "/components/schemas/t"))))
  (is eq t (schema-within
            5 (lambda ()
                (schema-judged "{'properties':{'a':{'$ref':'#'}},'items':{'$ref':'#'},
                                 'propertyNames':{'$ref':'#'},
                                 'patternProperties':{'a':{'$ref':'#'}},
                                 'unevaluatedProperties':{'$ref':'#'},
                                 '$defs':{'d':{'allOf':[{'$ref':'#'}]}}}"
                               :profile :official)))))

(defun schema-ring-reason (schema)
  (schema-within 5 (lambda () (schema-reason schema :profile :official))))

(define-test a-ring-that-looks-at-one-value-is-a-reference-loop
  (is equal '()
      (remove-if
       (lambda (schema) (eq :reference-loop (schema-ring-reason schema)))
       '("{'$ref':'#'}"
         "{'allOf':[{'$ref':'#'}]}"
         "{'anyOf':[true,{'$ref':'#'}]}"
         "{'oneOf':[{'$ref':'#'}]}"
         "{'not':{'$ref':'#'}}"
         "{'if':{'$ref':'#'}}"
         "{'if':true,'then':{'$ref':'#'}}"
         "{'if':true,'else':{'$ref':'#'}}"
         "{'dependentSchemas':{'a':{'$ref':'#'}}}"
         "{'$dynamicRef':'#m','$dynamicAnchor':'m'}"
         "{'$ref':'#/$defs/a','$defs':{'a':{'$ref':'#/$defs/b'},'b':{'$ref':'#/$defs/a'}}}"
         "{'properties':{'p':{'$ref':'#/$defs/a'}},'$defs':{'a':{'allOf':[{'$ref':'#/$defs/a'}]}}}")))
  ;; without `if` the other two are notes, and a schema reached twice is no ring
  (is eq :accepted (schema-ring-reason "{'then':{'$ref':'#'},'else':{'$ref':'#'}}"))
  (is eq :accepted (schema-ring-reason
                    "{'allOf':[{'$ref':'#/$defs/a'},{'$ref':'#/$defs/a'}],'$defs':{'a':true}}")))

(define-test references-are-reached-everywhere
  (is equal '(:unknown-keyword "/components/schemas/b" "bogus")
      (schema-judged "{'properties':{'p':{'$ref':'#/components/schemas/a'}},
                       'components':{'schemas':{
                       'a':{'items':{'$ref':'#/components/schemas/b'}},'b':{'bogus':1}}}}"
                     :pointer "/properties/p"))
  (is equal '(:unknown-keyword "/$defs/a/else" "bogus")
      (schema-judged "{'$defs':{'a':{'else':{'bogus':1}}}}" :profile :official))
  (is equal '(:unknown-keyword "/dependentSchemas/a" "bogus")
      (schema-judged "{'dependentSchemas':{'a':{'bogus':1}}}" :profile :official))
  (is equal '(:unknown-keyword "/patternProperties/a~1b" "bogus")
      (schema-judged "{'patternProperties':{'a/b':{'bogus':1}}}" :profile :official)))

;;; Termination

(define-test validate-ends-on-a-reference-loop-it-was-not-warned-of
  (is equal '()
      (remove-if
       (lambda (schema)
         (eq :reference-loop
             (schema-within 5 (lambda ()
                                (schema-validate-reason schema "{'a':1}" :profile :official)))))
       '("{'$ref':'#'}"
         "{'allOf':[{'$ref':'#'}]}"
         "{'not':{'$ref':'#'}}"
         "{'if':{'$ref':'#'}}"
         "{'dependentSchemas':{'a':{'$ref':'#'}}}"
         "{'properties':{'a':{'$ref':'#/$defs/a'}},
           '$defs':{'a':{'anyOf':[true,{'$ref':'#/$defs/b'}]},'b':{'$ref':'#/$defs/a'}}}")))
  (is eq :reference-loop
      (schema-within
       5 (lambda ()
           (schema-validate-reason
            "{'components':{'schemas':{'a':{'$ref':'#/components/schemas/a'}}}}" "1"
            :pointer "/components/schemas/a")))))

(defun schema-nest (depth leaf)
  (if (zerop depth)
      leaf
      (json-object "c" (schema-nest (1- depth) leaf))))

(define-test a-recursive-schema-walks-a-deep-instance
  (let ((tree (schema-json "{'type':'object','properties':{'c':{'$ref':'#'}}}")))
    (is equal '()
        (schema-within 5 (lambda () (validate tree "" (schema-nest 63 (json-object)) :official))))
    (is equal 1
        (schema-within 5 (lambda () (length (validate tree "" (schema-nest 63 1) :official)))))))

(define-test a-schema-that-recurses-twice-at-each-level-ends
  ;; Without keeping what a reference answered, two branches at each of 63
  ;; levels are 2^63 evaluations.
  (let ((tree (schema-json "{'anyOf':[{'properties':{'c':{'$ref':'#'}}},
                                      {'properties':{'c':{'$ref':'#'}}}]}"))
        (chain (schema-json "{'allOf':[{'properties':{'c':{'$ref':'#'}}},
                                       {'properties':{'c':{'$ref':'#'}}}],
                              'unevaluatedProperties':false}")))
    (is equal '() (schema-within 5 (lambda () (validate tree "" (schema-nest 63 1) :official))))
    (is equal '()
        (schema-within 5 (lambda () (validate chain "" (schema-nest 63 (json-object)) :official))))))

(define-test what-a-reference-answered-is-kept-for-that-value-only
  (is equal '(("/b" "/$defs/s/type" "type"))
      (schema-found "{'properties':{'a':{'$ref':'#/$defs/s'},'b':{'$ref':'#/$defs/s'}},
                      '$defs':{'s':{'type':'string'}}}" "{'a':'x','b':1}" :profile :official))
  ;; the name "a" and the value of the member a have the same pointer
  (is equal '(("/a" "/$defs/s/type" "type"))
      (schema-found "{'propertyNames':{'$ref':'#/$defs/s'},
                      'properties':{'a':{'$ref':'#/$defs/s'}},
                      '$defs':{'s':{'type':'string'}}}" "{'a':1}" :profile :official))
  ;; what a reference evaluated is kept too
  (is equal '()
      (schema-found "{'allOf':[{'$ref':'#/$defs/a'},{'$ref':'#/$defs/a','unevaluatedProperties':false}],
                      '$defs':{'a':{'properties':{'a':true}}}}" "{'a':1}" :profile :official)))

(define-test wide-instances-are-walked-without-exhausting-the-stack
  (let ((array (schema-numbers 10000))
        (object (json-object-from-alist
                 (let ((index -1))
                   (schema-list 10000 (lambda ()
                                           (incf index)
                                           (cons (format nil "m~D" index) 1)))))))
    (is equal '() (schema-within
                   10 (lambda () (validate (schema-json "{'items':{'type':'integer'}}") ""
                                           array :fragment))))
    (is equal '() (schema-within
                   10 (lambda () (validate (schema-json "{'additionalProperties':{'type':'integer'}}")
                                           "" object :fragment))))
    (is equal '() (schema-within
                   10 (lambda () (validate (schema-json "{'patternProperties':{'^m':{'type':'integer'}},
                                                          'unevaluatedProperties':false}")
                                           "" object :official))))
    (is equal 16 (schema-within
                  10 (lambda () (length (validate (schema-json "{'additionalProperties':false}")
                                                  "" object :fragment)))))
    (is equal '() (schema-within
                   10 (lambda () (validate (schema-json "{'uniqueItems':true}") ""
                                           (json-array-from-list
                                            (let ((index -1))
                                              (schema-list 10000 (lambda () (incf index)))))
                                           :fragment))))))

;;; Patterns and formats, which src/formats.lisp answers for

(define-test a-pattern-is-searched-for
  (is equal '() (schema-rows '(("{'pattern':'b+'}" "'abbc'" t)
                               ("{'pattern':'^b'}" "'abbc'" nil)
                               ("{'pattern':'b'}" "5" t))))
  (is equal '(("" "/pattern" "pattern")) (schema-found "{'pattern':'z'}" "'a'")))

(define-test pattern-properties-hold-the-members-the-pattern-matches
  (let ((schema "{'patternProperties':{'^a':{'type':'string'},'b$':{'type':'null'}},
                  'additionalProperties':false}"))
    (is equal '() (schema-found schema "{'a1':'x','1b':null}" :profile :official))
    (is equal '(("/ab" "/patternProperties/^a/type" "type")
                ("/ab" "/patternProperties/b$/type" "type")
                ("/c" "/additionalProperties" ""))
        (schema-found schema "{'ab':1,'c':1}" :profile :official))))

(define-test a-format-is-checked-on-strings
  (is equal '() (schema-rows '(("{'format':'date'}" "'2026-02-28'" t)
                               ("{'format':'date'}" "'2026-02-30'" nil)
                               ("{'format':'date'}" "5" t)
                               ("{'format':'uuid'}" "'x'" nil))))
  (is equal '(("" "/format" "format")) (schema-found "{'format':'date'}" "'x'"))
  (is equal '() (schema-found "{'format':'email'}" "'x'" :profile :official))
  (is eq :unknown-format (schema-reason "{'format':'email'}")))

(define-test unevaluated-properties-counts-nothing-of-a-schema-that-failed
  (is equal '("/a" "/a")
      (mapcar #'first
              (schema-found "{'allOf':[{'properties':{'a':{'type':'string'}}}],
                              'unevaluatedProperties':false}" "{'a':1}" :profile :official)))
  ;; `not` holds because its schema fails, and what that schema looked at
  ;; counts for nothing
  (is equal '("/a") (schema-unevaluated "'not':{'properties':{'a':false}}" "{'a':1}")))

(define-test a-dynamic-anchor-is-found-below-a-root-that-is-no-schema
  (let ((document "{'x':{'$dynamicRef':'#m','$defs':{'a':{'$dynamicAnchor':'m','type':'null'}}}}"))
    (is equal '(("" "/x/$defs/a/type" "type"))
        (schema-found document "1" :profile :official :pointer "/x"))
    (is eq :accepted (schema-reason document :profile :official :pointer "/x"))))

;;; The depth bound

(defun schema-chain (count &key (first "{'$ref':'#/$defs/s0'}") (last (json-object)))
  "A document whose root is FIRST and whose $defs s0 to sCOUNT-1 each refer to
the next, the last of them LAST: COUNT same-value references from the root."
  (let ((members '()))
    (dotimes (index count)
      (push (cons (format nil "s~D" index)
                  (if (= index (1- count))
                      last
                      (json-object "$ref" (format nil "#/$defs/s~D" (1+ index)))))
            members))
    (json-object-from-alist
     (append (json-object-members (schema-json first))
             (list (cons "$defs" (json-object-from-alist (nreverse members))))))))

(defun schema-ring (count)
  "A ring of COUNT references through one child step: the last schema of the
chain is properties c, which refers to the first."
  (schema-chain count :last (schema-json "{'properties':{'c':{'$ref':'#/$defs/s0'}}}")))

(defun schema-run (thunk &optional (seconds 20))
  "THUNK's answer, the (REASON KEYWORD) of its SCHEMA-INVALID, :TIMEOUT, or
:STACK-EXHAUSTED."
  (handler-case (sb-ext:with-timeout seconds (funcall thunk))
    (schema-invalid (condition)
      (list (schema-invalid-reason condition) (schema-invalid-keyword condition)))
    (sb-ext:timeout () :timeout)
    (storage-condition () :stack-exhausted)))

(define-test a-ring-longer-than-the-stack-allows-is-refused-not-run
  (let ((ring (schema-ring 200)))
    (is equal '(:too-deep nil)
        (schema-run (lambda () (validate ring "" (schema-nest 40 1) :official))))
    (is equal '(:too-deep nil)
        (schema-run (lambda () (validate ring "" (schema-nest 60 1) :official))))
    ;; the run from the root is as long as any
    (is equal '(:too-deep "" nil)
        (schema-signalled (lambda () (check-schema ring "" :official))))))

(define-test a-run-of-33-same-value-keywords-is-too-deep
  (is eq t (schema-run (lambda () (check-schema (schema-chain 32) "" :official))))
  (is equal '(:too-deep "" nil)
      (schema-signalled (lambda () (check-schema (schema-chain 33) "" :official))))
  ;; keywords of different kinds are counted together
  (is equal '(:too-deep nil)
      (schema-run (lambda ()
                    (check-schema (schema-chain 32 :last (schema-json "{'allOf':[true]}"))
                                  "" :official))))
  ;; the path need not start where the walk does
  (is equal '(:too-deep "/properties/p" nil)
      (schema-signalled
       (lambda ()
         (check-schema (schema-chain 33 :first "{'properties':{'p':{'$ref':'#/$defs/s0'}}}")
                       "" :official))))
  ;; a child step ends a run
  (is eq t (schema-run
            (lambda ()
              (check-schema (schema-chain 32 :first "{'properties':{'p':{'$ref':'#/$defs/s0'}}}")
                            "" :official)))))

(define-test validate-bounds-its-depth-on-a-schema-nobody-checked
  (is equal '() (schema-run (lambda () (validate (schema-chain 32) "" 1 :official))))
  (is equal '(:too-deep nil)
      (schema-run (lambda () (validate (schema-chain 100000) "" 1 :official))))
  (is equal '(:too-deep nil)
      (schema-run (lambda () (check-schema (schema-chain 100000) "" :official)))))

(define-test a-checked-schema-never-reaches-the-limit
  ;; 33 nested evaluations at each of the 65 levels of the deepest instance:
  ;; the reference at properties c, then s0 to s31
  (let* ((schema (schema-chain 32 :last (schema-json "{'properties':{'c':{'$ref':'#/$defs/s0'}}}")))
         (entry "/$defs/s31/properties/c")
         (instance (schema-nest 64 1))
         (limit konbini.lib.openapi::+evaluation-depth-limit+))
    (is = 2145 limit)
    (is eq t (schema-run (lambda () (check-schema schema "" :official))))
    (is eq t (schema-run (lambda () (check-schema schema entry :official))))
    (is equal '() (schema-run (lambda () (validate schema entry instance :official))))
    ;; and it does reach it: with one less allowed it is refused
    (is equal '(:too-deep nil)
        (schema-run
         (lambda ()
           (values (konbini.lib.openapi::%evaluate
                    (konbini.lib.openapi::%make-context schema :official entry (1- limit))
                    (json-object "$ref" "#/$defs/s0") entry instance "" nil 1)))))))

(defun schema-link (kind next)
  "A schema that goes to NEXT, a reference, through the keyword KIND."
  (let ((reference (json-object "$ref" next)))
    (cond ((string= kind "$ref") reference)
          ((string= kind "not") (json-object "not" reference))
          ((string= kind "if") (json-object "if" reference))
          ((string= kind "then") (json-object "if" :true "then" reference))
          ((string= kind "dependentSchemas")
           (json-object "dependentSchemas" (json-object "a" reference)))
          (t (json-object kind (json-array reference))))))

(defun schema-linked (kind count)
  (let ((members '()))
    (dotimes (index count)
      (push (cons (format nil "s~D" index)
                  (if (= index (1- count))
                      (json-object)
                      (schema-link kind (format nil "#/$defs/s~D" (1+ index)))))
            members))
    (json-object "$ref" "#/$defs/s0" "$defs" (json-object-from-alist (nreverse members)))))

(define-test the-stack-holds-at-half-again-the-depth-limit
  ;; The limit is the one thing changed: the same evaluator, given a context
  ;; that allows half as much again, nests that far through each keyword. Not
  ;; twice: the heaviest keywords end the stack at about 2.2 times the limit on
  ;; x86-64, and the test must hold with the runner's own frames and on arm64.
  (let ((limit (floor (* 3 konbini.lib.openapi::+evaluation-depth-limit+) 2))
        (instance (json-object "a" 1)))
    (is equal '()
        (remove-if
         (lambda (kind)
           ;; a keyword with a reference in an array or object is two
           ;; evaluations to the link
           (let* ((count (if (string= kind "$ref") (1- limit) (floor (1- limit) 2)))
                  (document (schema-linked kind count))
                  (context (konbini.lib.openapi::%make-context document :official "" limit)))
             ;; an answer, of violations or of none: not a refusal and not
             ;; the end of the stack
             (let ((answer (schema-run
                            (lambda ()
                              (values (konbini.lib.openapi::%evaluate
                                       context document "" instance "" nil 1))))))
               (and (listp answer) (every #'violation? answer)))))
         '("$ref" "allOf" "anyOf" "oneOf" "not" "if" "then" "dependentSchemas")))))

;;; What the reviewer's mutants showed unpinned

(define-test if-without-then-or-else-keeps-what-it-evaluated
  (is equal '() (schema-found "{'if':{'properties':{'a':true}},'unevaluatedProperties':false}"
                              "{'a':1}" :profile :official)))

(define-test property-names-evaluates-no-member
  (is equal '(("/a" "/unevaluatedProperties" ""))
      (schema-found "{'propertyNames':true,'unevaluatedProperties':false}" "{'a':1}"
                    :profile :official)))

(define-test property-names-judges-the-name-as-written
  (is equal '(("/A" "/propertyNames/pattern" "pattern"))
      (schema-found "{'propertyNames':{'pattern':'^[a-z]$'}}" "{'A':1}" :profile :official)))

(define-test unevaluated-violations-are-cut-to-the-limit
  (let ((found (schema-found "{'required':['r0','r1','r2','r3','r4','r5','r6','r7','r8','r9'],
                               'unevaluatedProperties':false}"
                             "{'a':1,'b':1,'c':1,'d':1,'e':1,'f':1,'g':1,'h':1}"
                             :profile :official)))
    (is = 16 (length found))))

(define-test required-compares-names-as-written
  (is eq :accepted (schema-reason "{'required':['a','A']}"))
  (is eq :bad-keyword-value (schema-reason "{'required':['a','b','a']}")))

(defun schema-failing-places (schema)
  (mapcar #'second (schema-found schema "{'a':1}" :profile :official)))

(define-test a-failing-applied-schema-evaluated-nothing
  (let ((defs "'$defs':{'a':{'properties':{'a':true},'required':['q']}}"))
    (is equal '("/$defs/a/required/0" "/unevaluatedProperties")
        (schema-failing-places
         (format nil "{'$ref':'#/$defs/a','unevaluatedProperties':false,~A}" defs)))
    ;; asked twice: the second answer is the one kept
    (is equal '("/$defs/a/required/0" "/$defs/a/required/0" "/allOf/1/unevaluatedProperties")
        (schema-failing-places
         (format nil "{'allOf':[{'$ref':'#/$defs/a'},~
                       {'$ref':'#/$defs/a','unevaluatedProperties':false}],~A}" defs))))
  (is equal '("/then/required/0" "/unevaluatedProperties")
      (schema-failing-places "{'if':true,'then':{'properties':{'a':true},'required':['q']},
                               'unevaluatedProperties':false}"))
  (is equal '("/dependentSchemas/a/required/0" "/unevaluatedProperties")
      (schema-failing-places
       "{'dependentSchemas':{'a':{'properties':{'a':true},'required':['q']}},
         'unevaluatedProperties':false}")))

(define-test what-a-reference-answered-is-kept-whole
  (is = 4 (length (schema-found "{'allOf':[{'$ref':'#/$defs/s'},{'$ref':'#/$defs/s'}],
                                  '$defs':{'s':{'required':['x','y']}}}"
                                "{}" :profile :official))))

(define-test faults-met-through-references-are-placed
  (let ((ring "{'allOf':[{'$ref':'#/$defs/a'}],
                '$defs':{'a':{'allOf':[{'$ref':'#/$defs/a'}]}}}"))
    (is equal '(:reference-loop "/$defs/a/allOf/0" "$ref")
        (schema-signalled (lambda () (schema-found ring "1" :profile :official))))
    (is equal '(:reference-loop "/$defs/a/allOf/0" "$ref")
        (schema-judged ring :profile :official)))
  (is equal '(:missing-reference "/items" "$ref")
      (schema-signalled
       (lambda () (schema-found "{'items':{'$ref':'#/components/schemas/none'}}" "[1]")))))

(define-test two-anchors-of-one-name
  (is equal '(:bad-keyword-value "" "$dynamicAnchor")
      (schema-judged "{'$dynamicAnchor':'m','$defs':{'a':{'$dynamicAnchor':'m'}}}"
                     :profile :official))
  ;; $dynamicRef takes the last met walking the document, whose own anchor
  ;; then refuses it
  (is equal '(:bad-keyword-value "/$defs/b" "$dynamicAnchor")
      (schema-signalled
       (lambda ()
         (schema-found "{'$dynamicRef':'#m','$defs':{'a':{'$dynamicAnchor':'m'},
                                                     'b':{'$dynamicAnchor':'m'}}}"
                       "1" :profile :official)))))

(define-test validate-stops-looking-at-the-limit
  (let ((schema "{'items':{'if':{'const':'x'},'then':{'bogus':1},'else':false}}"))
    (is = 16 (length (schema-found schema (format nil "[~{~A,~}'x']"
                                                  (schema-list 16 (lambda () 1)))
                                   :profile :official)))
    (is equal '(:unknown-keyword "/items/then" "bogus")
        (schema-signalled
         (lambda () (schema-found schema "[1,'x']" :profile :official))))))

(define-test the-smaller-count-is-asked-first
  (is equal '("minItems" "maxItems")
      (mapcar #'third (schema-found "{'maxItems':0,'minItems':9}" "[1]")))
  (is equal '("minProperties" "maxProperties")
      (mapcar #'third (schema-found "{'maxProperties':0,'minProperties':9}" "{'a':1}"))))

(define-test a-count-of-zero-written-with-a-fraction-is-refused
  (is eq :bad-keyword-value (schema-reason "{'minItems':0.0}")))
