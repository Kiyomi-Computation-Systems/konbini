(in-package #:konbini.lib.openapi.tests)

;;;; The pinned official schema and the structural check (ADR 0008,
;;;; "Validation, artifacts, and publication"; the "structurally valid" half
;;;; of AC 6).

(defun official-document (&key (info "{\"title\":\"Konbini\",\"version\":\"1\"}"))
  "A smallest document the official schema accepts, with INFO as its info."
  (read-source (format nil "{\"openapi\":\"3.1.2\",\"info\":~A,\"paths\":{}}" info)))

(define-test a-document-that-breaks-the-official-schema-behind-a-reference-is-refused
  ;; The root schema says of info only {"$ref": "#/$defs/info"}: an
  ;; evaluator that does not follow the reference accepts any info.
  (let ((good (official-document)))
    (is eq good (check-structure good)))
  (let ((condition (handler-case (progn (check-structure
                                         (official-document :info "{\"title\":\"Konbini\"}"))
                                        nil)
                     (structure-invalid (condition) condition))))
    (true condition)
    (when condition
      (is eq :structure (document-invalid-reason condition))
      (is string= "/info" (document-invalid-pointer condition))
      (is string= "/$defs/info/required/1" (document-invalid-detail condition)))))

;;; The compiled-in copy

(defun schema-sha-256 (octets)
  (format nil "~(~{~2,'0x~}~)" (coerce (ironclad:digest-sequence :sha256 octets) 'list)))

(defun schema-file-octets (name)
  (with-open-file (in (asdf:system-relative-pathname
                       "konbini.lib.openapi" (concatenate 'string "schema/" name))
                      :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(define-test the-compiled-in-schema-is-the-recorded-one
  ;; the compiled-in octets, not a fresh read: a stale fasl shows here
  (is string= +official-schema-digest+
      (schema-sha-256 konbini.lib.openapi::*official-schema-octets*))
  (is string= +official-schema-digest+
      (schema-sha-256 (schema-file-octets +official-schema-name+)))
  (true (search +official-schema-digest+
                (sb-ext:octets-to-string (schema-file-octets "README.org")
                                         :external-format :utf-8)))
  (true (json-equal? (official-schema)
                     (parse-json (schema-file-octets +official-schema-name+)))))

(define-test the-official-schema-is-inside-the-official-profile
  (is eq t (schema-within 20 (lambda () (check-schema (official-schema) "" :official)))))

;;; A document that uses much of OpenAPI

(defparameter *official-valid-document*
  "{'openapi':'3.1.2',
    'info':{'title':'Konbini','version':'1','summary':'s','x-owner':'me',
            'contact':{'name':'n','url':'https://example.org','email':'a@example.org'},
            'license':{'name':'BSD','identifier':'BSD-3-Clause'}},
    'x-root':[1],
    'servers':[{'url':'/api','variables':{'v':{'default':'a','enum':['a','b']}},'x-s':1}],
    'tags':[{'name':'things','externalDocs':{'url':'https://example.org'}}],
    'security':[{'key':[]}],
    'paths':{
      'x-paths':true,
      '/things/{id}':{
        'parameters':[{'name':'id','in':'path','required':true,'schema':{'type':'string'}}],
        'get':{'operationId':'things.get','tags':['things'],'x-op':{},'deprecated':false,
               'parameters':[
                 {'name':'q','in':'query','schema':true,'style':'form','explode':true,
                  'allowReserved':false,'allowEmptyValue':false},
                 {'name':'h','in':'header','schema':{},'style':'simple'},
                 {'name':'c','in':'cookie','content':{'text/plain':{}}},
                 {'$ref':'#/components/parameters/Page','extra':1}],
               'responses':{
                 '200':{'description':'ok',
                        'headers':{'X-A':{'schema':{},'style':'simple'},
                                   'X-B':{'$ref':'#/components/headers/H'}},
                        'content':{'application/json':{'schema':{'$ref':'#/components/schemas/T'},
                                                       'examples':{'one':{'value':1}}},
                                   'text/plain':{'schema':true,'example':'x'}},
                        'links':{'next':{'operationId':'things.get','parameters':{'id':'1'}}},
                        'x-r':1},
                 '2XX':{'$ref':'#/components/responses/R'},
                 'default':{'description':'error'}}},
        'post':{'requestBody':{'required':true,
                               'content':{'application/x-www-form-urlencoded':{
                                  'schema':{},
                                  'encoding':{'a':{'contentType':'text/plain','style':'form',
                                                   'explode':true,
                                                   'headers':{'X-C':{'schema':{}}}}}}}},
                'responses':{'204':{'description':'done'}},
                'callbacks':{'done':{'{$request.body#/url}':{'post':{'responses':{
                                       '200':{'description':'ok'}}}}}},
                'security':[{'oauth':['read']}]}}},
    'webhooks':{'ping':{'post':{'responses':{'200':{'description':'ok'}}}}},
    'components':{
      'schemas':{'T':{'type':'object'},'F':true},
      'responses':{'R':{'description':'r'}},
      'parameters':{'Page':{'name':'page','in':'query','schema':{}}},
      'examples':{'E':{'summary':'s','externalValue':'https://example.org/e'}},
      'requestBodies':{'B':{'content':{'application/json':{}}}},
      'headers':{'H':{'schema':{}}},
      'securitySchemes':{
        'key':{'type':'apiKey','name':'k','in':'header','x-k':1},
        'bearer':{'type':'http','scheme':'Bearer','bearerFormat':'opaque'},
        'basic':{'type':'http','scheme':'basic'},
        'oauth':{'type':'oauth2','flows':{
           'password':{'tokenUrl':'/t','scopes':{'read':'r'}},
           'implicit':{'authorizationUrl':'/a','scopes':{}},
           'clientCredentials':{'tokenUrl':'/t','scopes':{}},
           'authorizationCode':{'authorizationUrl':'/a','tokenUrl':'/t','scopes':{}}}},
        'oidc':{'type':'openIdConnect','openIdConnectUrl':'https://example.org/o'},
        'tls':{'type':'mutualTLS'}},
      'links':{'L':{'operationRef':'#/paths/~1things~1{id}/get'}},
      'callbacks':{'C':{}},
      'pathItems':{'P':{'summary':'p'}},
      'x-c':1}}")

(defun official-changed (value path new)
  "VALUE with NEW at PATH, a list of member names and indices; NEW :REMOVE
takes the member away. A new value is JSON written with ' for the quote."
  (let ((key (first path))
        (rest (rest path)))
    (flet ((replacement ()
             (if (eq new :remove) :remove (schema-json new))))
      (if (stringp key)
          (let ((members (json-object-members value)))
            (json-object-from-alist
             (if (assoc key members :test #'string=)
                 (mapcan (lambda (member)
                           (cond ((string/= (car member) key) (list member))
                                 (rest (list (cons key (official-changed (cdr member) rest new))))
                                 ((eq new :remove) '())
                                 (t (list (cons key (replacement))))))
                         members)
                 (append members (list (cons key (replacement)))))))
          (let ((copy (copy-seq value)))
            (setf (svref copy key)
                  (if rest (official-changed (svref value key) rest new) (replacement)))
            copy)))))

(defun official-answer (document)
  "(POINTER DETAIL) of the refusal of DOCUMENT, or :ACCEPTED."
  (handler-case (progn (check-structure document) :accepted)
    (structure-invalid (condition)
      (list (document-invalid-pointer condition) (document-invalid-detail condition)))))

(define-test a-document-that-uses-much-of-openapi-is-accepted
  (let ((document (schema-json *official-valid-document*)))
    (is eq :accepted (official-answer document))
    (is eq document (check-structure document))))

(defparameter *official-get* '("paths" "/things/{id}" "get"))

(defun official-refusals ()
  "Rows (PATH NEW POINTER DETAIL): one change to the valid document, and the
refusal it must earn."
  (let ((get "/paths/~1things~1{id}/get")
        (ok '("paths" "/things/{id}" "get" "responses" "200"))
        (schemes '("components" "securitySchemes"))
        (scheme "/components/securitySchemes")
        (styles "/$defs/parameter/dependentSchemas/schema/$defs"))
    (flet ((op (&rest more) (append *official-get* more))
           (at (&rest parts) (apply #'concatenate 'string parts)))
      (list
       (list '("info" "version") :remove "/info" "/$defs/info/required/1")
       (list '("openapi") "'3.0.3'" "/openapi" "/properties/openapi/pattern")
       (list '("info" "title") "1" "/info/title" "/$defs/info/properties/title/type")
       (list '("info" "license" "url") "'/l'"
             "/info/license" "/$defs/license/dependentSchemas/identifier/not")
       (list '("info" "contact" "phone") "'1'"
             "/info/contact/phone" "/$defs/contact/unevaluatedProperties")
       (list '("bogus") "1" "/bogus" "/unevaluatedProperties")
       (list '("paths" "things") "{}" "/paths/things" "/$defs/paths/unevaluatedProperties")
       (list '("paths" "/things/{id}" "fetch") "{}"
             "/paths/~1things~1{id}/fetch" "/$defs/path-item/unevaluatedProperties")
       (list (op "bogus") "1" (at get "/bogus") "/$defs/operation/unevaluatedProperties")
       (list (op "operationId") "1" (at get "/operationId")
             "/$defs/operation/properties/operationId/type")
       (list (op "responses") "{}" (at get "/responses") "/$defs/responses/minProperties")
       (list (append ok '("bogus")) "1" (at get "/responses/200/bogus")
             "/$defs/response/unevaluatedProperties")
       (list (append ok '("description")) :remove (at get "/responses/200")
             "/$defs/response/required/0")
       (list (op "responses" "600") "{'description':'d'}" (at get "/responses/600")
             "/$defs/responses/unevaluatedProperties")
       (list (op "responses" "20X") "{'description':'d'}" (at get "/responses/20X")
             "/$defs/responses/unevaluatedProperties")
       (list (op "parameters" 0 "content") "{'text/plain':{}}" (at get "/parameters/0")
             "/$defs/parameter/oneOf")
       (list (op "parameters" 0 "schema") :remove (at get "/parameters/0")
             "/$defs/parameter/oneOf")
       (list (op "parameters" 0 "in") "'body'" (at get "/parameters/0/in")
             "/$defs/parameter/properties/in/enum")
       (list (op "parameters" 0 "style") "'matrix'" (at get "/parameters/0/style")
             (at styles "/styles-for-query/then/properties/style/enum"))
       (list (op "parameters" 1 "allowEmptyValue") "true"
             (at get "/parameters/1/allowEmptyValue") "/$defs/parameter/unevaluatedProperties")
       (list (op "parameters" 1 "style") "'form'" (at get "/parameters/1/style")
             (at styles "/styles-for-header/then/properties/style/const"))
       (list '("paths" "/things/{id}" "parameters" 0 "required") :remove
             "/paths/~1things~1{id}/parameters/0"
             (at styles "/styles-for-path/then/required/0"))
       (list '("paths" "/things/{id}" "parameters" 0 "required") "false"
             "/paths/~1things~1{id}/parameters/0/required"
             (at styles "/styles-for-path/then/properties/required/const"))
       (list (op "parameters" 3 "$ref") "5" (at get "/parameters/3/$ref")
             "/$defs/reference/properties/$ref/type")
       (list (append ok '("headers" "X-A" "style")) "'form'"
             (at get "/responses/200/headers/X-A/style")
             "/$defs/header/dependentSchemas/schema/properties/style/const")
       (list (append ok '("headers" "X-A" "in")) "'header'"
             (at get "/responses/200/headers/X-A/in") "/$defs/header/unevaluatedProperties")
       (list (append ok '("content" "application/json" "example")) "1"
             (at get "/responses/200/content/application~1json") "/$defs/examples/not")
       (list (append ok '("content" "application/json" "bogus")) "1"
             (at get "/responses/200/content/application~1json/bogus")
             "/$defs/media-type/unevaluatedProperties")
       (list (append ok '("links" "next" "operationRef")) "'#/x'"
             (at get "/responses/200/links/next") "/$defs/link/oneOf")
       (list '("paths" "/things/{id}" "post" "requestBody" "content") :remove
             "/paths/~1things~1{id}/post/requestBody" "/$defs/request-body/required/0")
       (list '("servers") "{'url':'/'}" "/servers" "/properties/servers/type")
       (list '("servers" 0 "url") :remove "/servers/0" "/$defs/server/required/0")
       (list '("servers" 0 "variables" "v" "enum") "[]" "/servers/0/variables/v/enum"
             "/$defs/server-variable/properties/enum/minItems")
       (list '("tags" 0 "name") :remove "/tags/0" "/$defs/tag/required/0")
       (list '("security" 0 "key") "'all'" "/security/0/key"
             "/$defs/security-requirement/additionalProperties/type")
       (list '("components" "schemas" "a b") "{}" "/components/schemas/a b"
             (at "/$defs/components/patternProperties/^(?:schemas|responses|parameters|examples|"
                 "requestBodies|headers|securitySchemes|links|callbacks|pathItems)$/"
                 "propertyNames/pattern"))
       (list '("components" "schemas" "T") "1" "/components/schemas/T" "/$defs/schema/type")
       (list '("components" "bogus") "{}" "/components/bogus"
             "/$defs/components/unevaluatedProperties")
       (list (append schemes '("basic" "scheme")) :remove (at scheme "/basic")
             "/$defs/security-scheme/$defs/type-http/then/required/0")
       (list (append schemes '("key" "name")) :remove (at scheme "/key")
             "/$defs/security-scheme/$defs/type-apikey/then/required/0")
       (list (append schemes '("key" "bearerFormat")) "'x'" (at scheme "/key/bearerFormat")
             "/$defs/security-scheme/unevaluatedProperties")
       (list (append schemes '("basic" "bearerFormat")) "'x'" (at scheme "/basic/bearerFormat")
             "/$defs/security-scheme/unevaluatedProperties")
       (list (append schemes '("oauth" "flows" "password" "tokenUrl")) :remove
             (at scheme "/oauth/flows/password")
             "/$defs/oauth-flows/$defs/password/required/0")
       (list (append schemes '("oidc" "openIdConnectUrl")) :remove (at scheme "/oidc")
             "/$defs/security-scheme/$defs/type-oidc/then/required/0")
       (list '("components" "examples" "E" "value") "1" "/components/examples/E"
             "/$defs/example/not")))))

(define-test each-change-that-breaks-the-document-is-refused-where-it-breaks
  (let ((document (schema-json *official-valid-document*)))
    (is equal '()
        (mapcan (lambda (row)
                  (destructuring-bind (path new pointer detail) row
                    (let ((found (official-answer (official-changed document path new))))
                      (if (equal found (list pointer detail))
                          '()
                          (list (list path new found))))))
                (official-refusals)))))

(define-test a-document-without-paths-components-or-webhooks-is-refused
  (is equal '("" "/anyOf")
      (official-answer (schema-json "{'openapi':'3.1.2','info':{'title':'t','version':'1'}}")))
  (is eq :accepted
      (official-answer (schema-json "{'openapi':'3.1.2','info':{'title':'t','version':'1'},
                                     'webhooks':{}}"))))

(define-test check-structure-takes-a-transport-value
  (fail (check-structure 'no) type-error)
  (is equal '("" "/type") (official-answer 1)))

(define-test the-report-of-a-refusal-writes-the-pointer-as-it-is
  (let ((condition (handler-case (progn (check-structure
                                         (official-changed (schema-json *official-valid-document*)
                                                           (append *official-get* '("operationId"))
                                                           "5"))
                                        nil)
                     (structure-invalid (condition) condition))))
    (true condition)
    (when condition
      (true (search "/$defs/operation/properties/operationId/type"
                    (princ-to-string condition)))))
  (let ((text (handler-case (progn (check-schema (schema-json "{'properties':{'aB':{'bogus':1}}}")
                                                 "" :fragment)
                                   "")
                (schema-invalid (condition) (princ-to-string condition)))))
    (true (search "/properties/aB" text))
    (true (search "unknown-keyword" text))
    (true (search "bogus" text))))
