(in-package #:konbini.app.tests)

;;;; The document of the accounts against the records (Phase 3 plan, WP39): its operations are those of
;;;; ADR 0014 and no other, its collections have plural names, its identifiers one form, no pattern of a
;;;; schema is for the text of a request but the one that is listed, and no closed schema is a part of an
;;;; allOf. Pure: the record is read, nothing is served. The helpers are prefixed KDO-.

(defparameter *kdo-operations*
  '((:post "/sessions" "createSession" :none)
    (:get "/sessions" "listSessions" :any)
    (:get "/sessions/current" "getCurrentSession" :session)
    (:post "/sessions/current/rotation" "rotateSession" :session)
    (:delete "/sessions/{session_id}" "deleteSession" :session)
    (:get "/me" "getOwnAccount" :any)
    (:patch "/me" "updateOwnAccount" :any)
    (:put "/me/password" "changePassword" :session)
    (:post "/me/deletion" "deleteOwnAccount" :session)
    (:post "/password-setups/redemption" "redeemPasswordSetup" :none)
    (:get "/api-tokens" "listApiTokens" :any)
    (:post "/api-tokens" "createApiToken" :session)
    (:get "/api-tokens/{token_id}" "getApiToken" :any)
    (:post "/api-tokens/{token_id}/rotation" "rotateApiToken" :session)
    (:delete "/api-tokens/{token_id}" "deleteApiToken" :session))
  "ADR 0014, \"Public API\": the method, the path, the operation's name and the column Auth.")

(defparameter *kdo-administration-operations*
  '((:get "/subjects" "listSubjects")
    (:post "/subjects" "createSubject")
    (:get "/subjects/{subject_id}" "getSubject")
    (:patch "/subjects/{subject_id}" "updateSubject")
    (:put "/subjects/{subject_id}/state" "replaceSubjectState")
    (:post "/subjects/{subject_id}/password-setups" "createPasswordSetup")
    (:post "/subjects/{subject_id}/deletion" "requestDeletion")
    (:get "/subjects/{subject_id}/sessions" "listSubjectSessions")
    (:delete "/subjects/{subject_id}/sessions/{session_id}" "deleteSubjectSession")
    (:get "/subjects/{subject_id}/api-tokens" "listSubjectApiTokens")
    (:delete "/subjects/{subject_id}/api-tokens/{token_id}" "deleteSubjectApiToken")
    (:get "/deletion-operations" "listDeletionOperations")
    (:get "/deletion-operations/{operation_id}" "getDeletionOperation")
    (:post "/deletion-operations/{operation_id}/resumption" "resumeDeletion")
    (:get "/audit-events" "listAuditEvents"))
  "ADR 0014, \"Administration API\": the method, the path and the operation's name.")

;;; The record

(defun kdo-record-tables ()
  "(HEADING . ROWS) of each table of ADR 0014 whose first column is \"Method and path\", ROWS the cells
of each row without Org's marks. A file that is not there is an error."
  (mapcar (lambda (table)
            (cons (konbini.lib.test-support:org-heading-text
                   (konbini.lib.test-support:org-table-heading table))
                  (mapcar (lambda (row)
                            (mapcar #'konbini.lib.test-support:plain-text
                                    (konbini.lib.test-support:org-row-cells row)))
                          (konbini.lib.test-support:org-table-rows table))))
          (remove-if-not
           (lambda (table)
             (let ((header (konbini.lib.test-support:org-table-header table)))
               (and header
                    (string= "Method and path"
                             (konbini.lib.test-support:plain-text
                              (first (konbini.lib.test-support:org-row-cells header)))))))
           (konbini.lib.test-support:document-tables
            (konbini.lib.test-support:read-org-document
             "ADR 0014"
             (uiop:read-file-string
              (asdf:system-relative-pathname
               "konbini.app"
               "../../.plans/decisions/0014-accounts-capability-provisioning-and-api.org")
              :external-format :utf-8))))))

(defun kdo-route (text)
  "(METHOD PATH) of TEXT, as the record writes them: a method, a space and a path."
  (let ((space (position #\Space text)))
    (list (intern (subseq text 0 space) :keyword) (subseq text (1+ space)))))

;;; The fragments

(defun kdo-fragment (octets) (konbini.lib.json:parse-json octets))

(defun kdo-public-fragment () (kdo-fragment (konbini.service.koseki.http:koseki-fragment)))
(defun kdo-administration-fragment ()
  (kdo-fragment (konbini.service.koseki.http:koseki-administration-fragment)))

(defun kdo-members (object)
  (and (konbini.lib.json:json-object? object) (konbini.lib.json:json-object-members object)))

(defun kdo-elements (array)
  "The elements of ARRAY, a JSON array, as a list."
  (and (vectorp array) (not (stringp array)) (coerce array 'list)))

(defun kdo-authentication (operation)
  "What the security of OPERATION says: :NONE, :SESSION, :ANY (a session or a token), or the schemes."
  (let ((schemes (mapcar (lambda (entry) (mapcar #'car (kdo-members entry)))
                         (kdo-elements (oa-at operation "security")))))
    (cond ((null schemes) :none)
          ((equal '(("sessionCookie")) schemes) :session)
          ((equal '(("sessionCookie") ("bearerToken")) schemes) :any)
          (t schemes))))

(defun kdo-fragment-operations (document)
  "(METHOD PATH ID AUTHENTICATION) of each operation in the paths of DOCUMENT. A member of a path that is
neither a method nor the parameters of all of them is one too."
  (mappend (lambda (path)
             (mapcar (lambda (entry)
                       (list (intern (string-upcase (car entry)) :keyword) (car path)
                             (oa-at (cdr entry) "operationId") (kdo-authentication (cdr entry))))
                     (remove "parameters" (kdo-members (cdr path)) :key #'car :test #'string=)))
           (kdo-members (oa-at document "paths"))))

(defun kdo-differences (expected found)
  "(:MISSING ...) and (:EXTRA ...) of what only EXPECTED or only FOUND has, or more often. NIL when neither."
  (flet ((beyond (one other)
           (remove-if (lambda (entry)
                        (<= (count entry one :test #'equal) (count entry other :test #'equal)))
                      one)))
    (append (mapcar (lambda (entry) (cons :missing entry)) (beyond expected found))
            (mapcar (lambda (entry) (cons :extra entry)) (beyond found expected)))))

(define-test the-fragment-has-exactly-the-operations-of-adr-0014
  ;; ADR 0014 AC 60: "The Accounts OpenAPI fragment under ADR 0008 contains exactly the operations in this
  ;; record." AC 1: "No HTTP operation creates an account for an unauthenticated caller": the two without
  ;; authentication are the sign-in and the redemption.
  ;; WATCHED: an operation more in the fragment; one fewer; a row more in the record
  (let ((tables (kdo-record-tables)))
    (is equal '("Public API" "Administration API") (mapcar #'car tables))
    (is equal '(15 15) (mapcar (lambda (table) (length (cdr table))) tables))
    (destructuring-bind (public administration) (mapcar #'cdr tables)
      ;; the tables of this file are the record's
      (is equal '()
          (kdo-differences (mapcar (lambda (row)
                                     (append (kdo-route (first row))
                                             (list (intern (string-upcase (second row)) :keyword))))
                                   public)
                           (mapcar (lambda (row) (list (first row) (second row) (fourth row)))
                                   *kdo-operations*)))
      (is equal '()
          (kdo-differences (mapcar (lambda (row) (kdo-route (first row))) administration)
                           (mapcar (lambda (row) (list (first row) (second row)))
                                   *kdo-administration-operations*)))))
  ;; and the fragments have these
  (flet ((identified (row) (concatenate 'string "accounts." (third row))))
    (is equal '()
        (kdo-differences (mapcar (lambda (row)
                                   (list (first row) (second row) (identified row) (fourth row)))
                                 *kdo-operations*)
                         (kdo-fragment-operations (kdo-public-fragment))))
    (is equal '()
        (kdo-differences (mapcar (lambda (row) (list (first row) (second row) (identified row)))
                                 *kdo-administration-operations*)
                         (mapcar (lambda (row) (subseq row 0 3))
                                 (kdo-fragment-operations (kdo-administration-fragment)))))
    ;; nobody is an administrator without a credential
    (is equal '()
        (remove-if (lambda (row) (member (fourth row) '(:any :session)))
                   (kdo-fragment-operations (kdo-administration-fragment))))))

(define-test a-difference-from-the-record-is-told-in-both-directions
  (is equal '() (kdo-differences '((1) (2)) '((2) (1))))
  (is equal '((:missing 1) (:extra 3)) (kdo-differences '((1) (2)) '((2) (3))))
  (is equal '((:extra 1) (:extra 1)) (kdo-differences '((1)) '((1) (1)))))

;;; Names and identifiers: ADR 0003 AC 6, "Paths use lowercase kebab-case, no trailing slash, plural
;;; resources, and stable string identifiers", and AC 7, "New public resource identifiers use opaque UUIDv7
;;; strings". What a program can judge; the rest was read once.

(defparameter *kdo-single-resources*
  '("current" "deletion" "me" "password" "redemption" "resumption" "rotation" "state")
  "The segments of the accounts that name one thing and no collection: the caller's own account and session,
and what there is once under a resource. A new one is added here when it has been judged.")

(defun kdo-path-findings (paths single)
  "(PATH SEGMENT REASON) for each segment of PATHS that is not lowercase kebab-case, or that is neither
plural nor one of SINGLE, or that is one of SINGLE and has an identifier after it."
  (mappend
   (lambda (path)
     (let ((segments (rest (uiop:split-string path :separator "/"))))
       (mapcan (lambda (segment next)
                 (flet ((parameter? (text) (and (plusp (length text)) (char= #\{ (char text 0)))))
                   (cond ((parameter? segment) '())
                         ((not (and (plusp (length segment))
                                    (every (lambda (character)
                                             (or (char<= #\a character #\z) (char= #\- character)))
                                           segment)))
                          (list (list path segment :not-kebab-case)))
                         ((member segment single :test #'string=)
                          (if (and next (parameter? next))
                              (list (list path segment :single-with-identifier))
                              '()))
                         ((char/= #\s (char segment (1- (length segment))))
                          (list (list path segment :not-plural)))
                         (t '()))))
               segments (append (rest segments) (list nil)))))
   paths))

(define-test every-collection-of-the-accounts-has-a-plural-name
  ;; WATCHED: /api-token for /api-tokens in the fragment
  (is equal '((:get "/session" :not-plural) (:get "/me/{id}" :single-with-identifier)
              (:get "/apiTokens" :not-kebab-case) (:get "/sessions/" :not-kebab-case))
      (mapcar (lambda (finding) (list :get (first finding) (third finding)))
              (kdo-path-findings '("/session" "/me/{id}" "/apiTokens" "/sessions/" "/sessions/{id}")
                                 *kdo-single-resources*)))
  (let ((paths (mappend (lambda (document) (mapcar #'car (kdo-members (oa-at document "paths"))))
                        (list (kdo-public-fragment) (kdo-administration-fragment)))))
    (is = 24 (length paths))
    (is equal '() (kdo-path-findings paths *kdo-single-resources*))
    ;; and each of the single ones is there
    (dolist (single *kdo-single-resources*)
      (true (some (lambda (path) (member single (uiop:split-string path :separator "/") :test #'string=))
                  paths)
            "~A" single))))

(defun kdo-composed ()
  "The document that the full profile serves."
  (compose-profile-document (konbini.app.full:make-full-profile)
                            '(:koseki :fake-akaibu :fake-shimbun :fake-tenki) "0.0.0-dev"))

(defun kdo-walk (function value &optional (trail '()))
  "Call FUNCTION with each JSON object in VALUE and its TRAIL, the names and the indices that lead to it,
innermost first. What stands under example, examples, const, enum or default is data and no schema."
  (cond ((konbini.lib.json:json-object? value)
         (funcall function value trail)
         (dolist (member (kdo-members value))
           (unless (and (member (car member) '("example" "examples" "const" "enum" "default")
                                :test #'string=)
                        (not (equal "properties" (first trail))))
             (kdo-walk function (cdr member) (cons (car member) trail)))))
        ((kdo-elements value)
         (let ((index -1))
           (dolist (element (kdo-elements value))
             (kdo-walk function element (cons (incf index) trail)))))))

(defun kdo-collect (value function)
  "The values other than NIL of FUNCTION for the objects that KDO-WALK finds in VALUE, in order."
  (let ((found '()))
    (kdo-walk (lambda (object trail)
                (let ((answer (funcall function object trail)))
                  (when answer (push answer found))))
              value)
    (nreverse found)))

(alexandria:define-constant +kdo-uuid+ "#/components/schemas/Uuid" :test #'string=)

(defun kdo-identifier-findings (document)
  "(NAME TRAIL) for each parameter in a path, and each property that is named id or ends in _id, whose schema
is not the one of a UUID. TRAIL leads to it, outermost first."
  (flet ((identifier? (name)
           (or (string= "id" name) (alexandria:ends-with-subseq "_id" name))))
    (apply #'append
           (kdo-collect
            document
            (lambda (object trail)
              (append
               (and (equal "path" (oa-at object "in"))
                    (not (and (identifier? (oa-at object "name"))
                              (equal +kdo-uuid+ (oa-at object "schema" "$ref"))))
                    (list (list (oa-at object "name") (reverse trail))))
               (and (equal "properties" (first trail))
                    (mapcan (lambda (member)
                              (and (identifier? (car member))
                                   (not (equal +kdo-uuid+ (oa-at (cdr member) "$ref")))
                                   (not (kdo-nullable-uuid? (cdr member)))
                                   (list (list (car member) (reverse trail)))))
                            (kdo-members object)))))))))

(defun kdo-nullable-uuid? (schema)
  "True when SCHEMA is a UUID or null."
  (let ((type (oa-at schema "type")))
    (and (equal "uuid" (oa-at schema "format"))
         (= 2 (length type))
         (null (set-exclusive-or (coerce type 'list) '("string" "null") :test #'equal)))))

(define-test every-identifier-of-the-accounts-is-the-one-kind-of-uuid
  ;; The one that is not: a participant's word, which is no resource of the accounts (ADR 0012). An identifier
  ;; that may be null, as those of an audit event, says its type and format itself (ADR 0008).
  ;; WATCHED: the identifier in a path a plain string; the format of a member of an audit event left out
  (flet ((schema (name &rest more) (list* "components" "schemas" name more)))
    (is equal '() (kdo-identifier-findings (kdo-public-fragment)))
    (is equal '()
        (kdo-differences
         (list (list "id" (schema "accounts.DeletionOperation" "properties" "participants" "items"
                                  "properties")))
         (kdo-identifier-findings (kdo-administration-fragment)))))
  (let ((uuid (oa-at (kdo-composed) "components" "schemas" "Uuid")))
    (is equal '("string" "uuid") (list (oa-at uuid "type") (oa-at uuid "format")))))

;;; Patterns and closed schemas

(defun kdo-patterns (document)
  "(TRAIL PATTERN) of every pattern in DOCUMENT, a name in patternProperties among them."
  (apply #'append
         (kdo-collect document
                      (lambda (object trail)
                        (and (not (equal "properties" (first trail)))
                             (append (let ((pattern (oa-at object "pattern")))
                                       (and pattern (list (list (reverse trail) pattern))))
                                     (mapcar (lambda (member) (list (reverse trail) (car member)))
                                             (kdo-members (oa-at object "patternProperties")))))))))

(define-test the-only-pattern-of-the-document-is-that-of-the-idempotency-key
  ;; AGENTS.md, of cl-ppcre: "Never run it over request text" (FL-OAS-02). The pattern of the key tells a
  ;; client what to send: konbini.lib.http judges the header with code of its own, and THE-WHOLE-LIFE
  ;; holds that no request reaches the evaluator of schemas. A pattern added to the document is judged first.
  ;; WATCHED: a pattern on the login name
  (is equal '() (kdo-patterns (kdo-public-fragment)))
  (is equal '() (kdo-patterns (kdo-administration-fragment)))
  (is equal '((("components" "parameters" "IdempotencyKey" "schema") "^[!-~]+$"))
      (kdo-patterns (kdo-composed))))

(defun kdo-resolved (document schema &optional (seen '()))
  "SCHEMA, or what its $ref leads to in DOCUMENT; NIL for a reference that leads round."
  (let ((reference (oa-at schema "$ref")))
    (cond ((null reference) schema)
          ((member reference seen :test #'string=) nil)
          (t (kdo-resolved document
                           (apply #'oa-at document
                                  (rest (uiop:split-string reference :separator "/")))
                           (cons reference seen))))))

(defun kdo-closed-parts (document)
  "(TRAIL REASON) of each schema with an allOf in DOCUMENT that is closed itself (:CLOSED-WHOLE) or has a
closed schema among its parts, at any depth and through any reference (:CLOSED-PART). Closed is
additionalProperties or unevaluatedProperties false: the one part then refuses the members of the others."
  (labels ((closed? (schema)
             (some (lambda (name) (eq :false (oa-at schema name)))
                   '("additionalProperties" "unevaluatedProperties")))
           (closed-part? (schema depth)
             (let ((schema (kdo-resolved document schema)))
               (or (closed? schema)
                   (and (plusp depth)
                        (some (lambda (part) (closed-part? part (1- depth)))
                              (kdo-elements (oa-at schema "allOf"))))))))
    (apply #'append
           (kdo-collect document
                        (lambda (object trail)
                          (let ((parts (and (not (equal "properties" (first trail)))
                                            (kdo-elements (oa-at object "allOf")))))
                            (append (and parts (closed? object)
                                         (list (list (reverse trail) :closed-whole)))
                                    (and (some (lambda (part) (closed-part? part 20)) parts)
                                         (list (list (reverse trail) :closed-part))))))))))

(define-test no-closed-schema-is-a-part-of-an-allof
  ;; The plan, WP39: "closed schema built with allOf". Such a schema admits nothing that the other part asks
  ;; for. WATCHED: additionalProperties false on accounts.CredentialMember
  (flet ((document (whole part)
           (konbini.lib.json:parse-json
            (sb-ext:string-to-octets
             (format nil "{\"components\":{\"schemas\":{\"A\":{\"allOf\":[{\"$ref\":\"#/components/schemas/B\"},{\"type\":\"object\"}]~A},\"B\":{\"allOf\":[{\"$ref\":\"#/components/schemas/C\"}]},\"C\":{\"type\":\"object\"~A}}}}"
                     whole part)
             :external-format :utf-8))))
    (is equal '() (kdo-closed-parts (document "" "")))
    (is equal '() (kdo-closed-parts (document "" ",\"additionalProperties\":{\"type\":\"string\"}")))
    (is equal '((("components" "schemas" "A") :closed-whole))
        (kdo-closed-parts (document ",\"unevaluatedProperties\":false" "")))
    (is equal '((("components" "schemas" "A") :closed-part) (("components" "schemas" "B") :closed-part))
        (kdo-closed-parts (document "" ",\"additionalProperties\":false"))))
  (let ((document (kdo-composed)))
    ;; there are schemas of this kind to judge
    (true (<= 3 (length (kdo-collect document (lambda (object trail)
                                                (declare (ignore trail))
                                                (kdo-elements (oa-at object "allOf")))))))
    (is equal '() (kdo-closed-parts document))))
