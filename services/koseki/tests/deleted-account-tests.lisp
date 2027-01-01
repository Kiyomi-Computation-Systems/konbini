(in-package #:konbini.service.koseki.tests)

;;;; A deleted account in the lists and the answers (WP36): src/account-records.lisp and
;;;; src/http/account-body.lisp. A tombstone is a value of its own, a DELETED-ACCOUNT, so that no code can
;;;; take it for an ACCOUNT. The helpers are prefixed DELETED-; those with CONFORMING- are of
;;;; idempotency-conformance-tests.lisp.

(defun deleted-add! (connection number deleted-at)
  "What is left of the deleted account NUMBER: its operation and its tombstone."
  (let ((operation (invariant-uuid (+ 500 number))))
    (deletion-add! connection :id operation :subject (invariant-uuid number) :state "completed"
                              :participants '())
    (execute! connection "INSERT INTO tombstones (subject, operation, deleted_at_ms) VALUES (?, ?, ?)"
              (invariant-uuid number) operation deleted-at)))

(defun deleted-listed (connection &rest arguments)
  "What LIST-ACCOUNTS answers: the number of each account, and (NUMBER DELETED-AT) for a deleted one."
  (flet ((number-of (subject) (parse-integer subject :start 24)))
    (mapcar (lambda (item)
              (if (typep item 'deleted-account)
                  (list (number-of (deleted-account-subject item)) (deleted-account-deleted-at item))
                  (number-of (konbini.service.koseki:account-subject item))))
            (apply #'list-accounts connection arguments))))

(define-test accounts-and-tombstones-are-one-list-newest-first
  ;; ADR 0014 AC 52; the owner's answer 1A. The tombstone is the middle one of three.
  ;; WATCHED: the two lists joined end to end; one more than the limit
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :subject (invariant-uuid 1) :login-name "hana")
      (store-account! connection :subject (invariant-uuid 3) :login-name "ren")
      (deleted-add! connection 2 5)
      (flet ((listed (&rest arguments) (apply #'deleted-listed connection arguments)))
        (is equal '(3 (2 5) 1) (listed :limit 5))
        (is equal '(3 (2 5)) (listed :limit 2))
        (is equal '(1) (listed :after (invariant-uuid 2) :limit 5))
        ;; a name finds no tombstone
        (is equal '(1) (listed :login-name "hana" :limit 5))))))

(define-test each-state-and-each-position-finds-its-deleted-accounts
  ;; ADR 0014, "Accounts in every state". WATCHED: the position asked of the accounts alone;
  ;; a state that lists the deleted too; the deleted answered for a login name
  (with-database (path)
    (with-connection (connection path)
      (replacement-accounts! connection '((1 "a" "active" "admin") (4 "d" "disabled" "admin")
                                          (6 "f" "deletion-pending")))
      (dolist (row '((2 20) (3 10) (5 30)))
        (deleted-add! connection (first row) (second row)))
      (flet ((listed (&rest arguments)
               (apply #'deleted-listed connection (append arguments '(:limit 9)))))
        (is equal '(6 (5 30) 4 (3 10) (2 20) 1) (listed))
        (is equal '((5 30) (3 10) (2 20)) (listed :state :deleted))
        (is equal '((3 10) (2 20)) (listed :state :deleted :after (invariant-uuid 5)))
        (is equal '((3 10) (2 20) 1) (listed :after (invariant-uuid 4)))
        (is equal '(1) (listed :state :active))
        (is equal '(4) (listed :state :disabled))
        (is equal '(6) (listed :state :deletion-pending))
        (is equal '() (listed :state :deleted :login-name "a"))
        ;; three pages of two, each after the last of the one before
        (is equal '((6 (5 30)) (4 (3 10)) ((2 20) 1))
            (mapcar (lambda (after) (deleted-listed connection :limit 2
                                                               :after (and after (invariant-uuid after))))
                    '(nil 5 3)))
        ;; an account with its permissions, in the middle of the deleted
        (is equal '(() (:admin) (:admin))
            (mapcar #'konbini.service.koseki:account-permissions
                    (remove-if (lambda (item) (typep item 'deleted-account))
                               (list-accounts connection :limit 9))))))))

(define-test the-one-list-costs-one-statement-and-no-sorting
  ;; WATCHED: the order asked outside alone, so that both tables are read whole
  (with-database (path)
    (with-connection (connection path)
      (is = 1 (replacement-statements (lambda () (list-accounts connection :limit 2))))
      (is = 0 (replacement-statements (lambda () (list-accounts connection :limit 2 :state :deleted
                                                                           :login-name "a"))))
      (flet ((steps (&rest options)
               (plan-of path (lambda () (apply #'list-accounts connection :limit 2 options)))))
        (is equal '()
            (remove-if-not (lambda (step) (search "TEMP B-TREE" step))
                           (append (steps) (steps :after (invariant-uuid 2)) (steps :state :deleted))))
        (dolist (state '(nil :deleted))
          (true (member "SCAN tombstones USING INDEX sqlite_autoindex_tombstones_1"
                        (steps :state state) :test #'string=)
                "~S" (steps :state state))
          (true (member "SEARCH tombstones USING INDEX sqlite_autoindex_tombstones_1 (subject<?)"
                        (steps :state state :after (invariant-uuid 2)) :test #'string=)
                "~S" (steps :state state :after (invariant-uuid 2))))))))

;;; Through the operations

(defun deleted-send (world operation-id subject &key parameters query headers body (key nil))
  "One request of the administrator Ada about SUBJECT, through the stages of its operation: (STATUS HEADERS
BODY), the body as an alist of its members, or the code of the refusal."
  (let* ((route (conforming-route operation-id))
         (operation (konbini.lib.http:route-operation route))
         (octets (and body (utf-8 body)))
         (if-match (cdr (assoc "if-match" headers :test #'string=))))
    (multiple-value-bind (outcome result)
        (konbini.lib.http:run-request-stages
         (conforming-application-stages +store-other-subject+)
         (konbini.lib.http:make-request-head
          :content-length (and octets (length octets))
          :content-type (ecase (konbini.lib.http:operation-body operation)
                          (:none nil)
                          (:json "application/json")
                          (:merge-patch "application/merge-patch+json"))
          :if-match if-match :idempotency-key key)
         :found
         :route route
         :request (list :method (konbini.lib.http:operation-method operation)
                        :path (format nil "/api/v1/admin/accounts/subjects~@[/~A~]" subject)
                        :path-parameters (append (and subject (list (cons "subject_id" subject)))
                                                 parameters)
                        :query query :headers headers :request-id +store-request-id+)
         :operation-stages (deleted-stages (world-service world) operation)
         :max-body-bytes 100000
         :read-chunk (lambda () (prog1 octets (setf octets nil))))
      (cond ((or (eq :refused outcome) (typep result 'konbini.lib.http:refusal))
             (konbini.lib.http:refusal-code result))
            ((eq :replayed outcome) :replayed)
            (t (destructuring-bind (status headers body) result
                 (list status headers
                       (and body (konbini.lib.json:json-object-members
                                  (parse-json (utf-8 (write-json body))))))))))))

(defun deleted-stages (service operation)
  (funcall (konbini.lib.http:operation-handler-factory operation) service
           (list :url-builder (lambda (path) (concatenate 'string "/api/v1/admin/accounts" path))
                 :cursor-key (konbini.lib.http:make-cursor-key
                             (make-array 32 :element-type '(unsigned-byte 8) :initial-element 9))
                 :wall-clock (constantly +store-now+))))

(defun deleted-member (answer name)
  (cdr (assoc name (third answer) :test #'string=)))

(defmacro with-deleted-world ((world connection) &body body)
  "BODY with a started service whose administrator is Ada, +STORE-OTHER-SUBJECT+."
  `(with-sign-in-world (,world)
     (let ((,connection (world-connection ,world)))
       (world-account! ,world :subject +store-other-subject+ :login-name "ada" :permissions '("admin"))
       (store-session! ,connection (koseki-verifier-keys (world-service ,world))
                       (store-credential (conforming-session +store-other-subject+))
                       :subject +store-other-subject+)
       ,@body)))

(defun deleted-shape (name)
  "(REQUIRED PROPERTIES STATES ADDITIONAL) of the schema NAME of administration.yaml, as it is published."
  (flet ((at (value &rest names) (reduce #'json-object-get names :initial-value value)))
    (let ((schema (at (parse-json (konbini.service.koseki.http:koseki-administration-fragment))
                      "components" "schemas" name)))
      (list (coerce (at schema "required") 'list)
            (sort (mapcar #'car (konbini.lib.json:json-object-members (at schema "properties")))
                  #'string<)
            (coerce (at schema "properties" "state" "enum") 'list)
            (at schema "additionalProperties")))))

(define-test a-deleted-account-is-read-as-three-members-without-an-entity-tag
  ;; ADR 0014 AC 52, "has no ETag". The ledger counts statuses alone, so the body is held to the schema
  ;; here. WATCHED: 404; an ETag; a member more
  (with-deleted-world (world connection)
    (deleted-add! connection 1 +store-now+)
    (let ((body (list (cons "id" (invariant-uuid 1)) (cons "state" "deleted")
                      (cons "deleted_at" "2026-09-13T14:25:31.482Z"))))
      (is equal (list 200 '() body) (deleted-send world "accounts.getSubject" (invariant-uuid 1)))
      ;; nothing that a client has kept is still good
      (is equal (list 200 '() body)
          (deleted-send world "accounts.getSubject" (invariant-uuid 1)
                        :headers (list (cons "if-none-match"
                                             (account-entity-tag
                                              (store-make-account :subject (invariant-uuid 1)))))))
      (is equal (list (mapcar #'car body) '("deleted_at" "id" "state") '("deleted") :false)
          (deleted-shape "accounts.DeletedAccount")))
    (is equal "not_found" (deleted-send world "accounts.getSubject" (invariant-uuid 9)))))

(define-test a-deleted-account-is-in-the-pages-of-the-administration
  ;; WATCHED: state=deleted an empty page, as before WP36; the cursor of a tombstone made from
  ;; an account's subject alone
  (with-deleted-world (world connection)
    (deleted-add! connection 1 1)
    (deleted-add! connection 2 2)
    (flet ((page (&rest query)
             (let* ((answer (deleted-send world "accounts.listSubjects" nil :query query)))
               (is eql 200 (first answer))
               (list (map 'list (lambda (item)
                                  (list (json-object-get item "id") (json-object-get item "state")))
                          (deleted-member answer "items"))
                     (json-object-get (deleted-member answer "page") "next_cursor"))))
           (gone (number) (list (invariant-uuid number) "deleted")))
      (let ((ada (list +store-other-subject+ "active")))
        ;; Ada's identifier is the newest
        (is equal (list (list ada (gone 2) (gone 1)) :null) (page))
        (is equal (list (list (gone 2) (gone 1)) :null) (page '("state" . "deleted")))
        (is equal (list (list ada) :null) (page '("state" . "active")))
        (is equal (list '() :null) (page '("state" . "deleted") '("login_name" . "ada")))
        ;; the last one shown is a deleted one, and the next page goes on after it
        (destructuring-bind (items cursor) (page '("limit" . "2"))
          (is equal (list ada (gone 2)) items)
          (is equal (list (list (gone 1)) :null)
              (page '("limit" . "2") (cons "cursor" cursor))))))))

(define-test what-cannot-be-done-to-a-deleted-account-is-refused-as-the-record-says
  ;; ADR 0014: "a change of its profile or state fails the precondition with 412 precondition_failed; its
  ;; setup tokens are still 409 conflict". A subject that never was is 404 in each.
  ;; WATCHED: the tombstone not looked for, in each of the three
  (with-deleted-world (world connection)
    (deleted-add! connection 1 1)
    (let ((tag (list (cons "if-match" (account-entity-tag
                                       (store-make-account :subject (invariant-uuid 1))))))
          (before (finalization-database (world-path world) connection)))
      (flet ((answers (number)
               (let ((subject (invariant-uuid number)))
                 (list (deleted-send world "accounts.updateSubject" subject
                                     :headers tag :body "{\"display_name\":\"x\"}")
                       (deleted-send world "accounts.updateSubject" subject :headers tag :body "{}")
                       (deleted-send world "accounts.replaceSubjectState" subject
                                     :headers tag :body "{\"state\":\"active\"}")
                       (deleted-send world "accounts.createPasswordSetup" subject)
                       (deleted-send world "accounts.createPasswordSetup" subject :key "one")
                       (deleted-send world "accounts.listSubjectSessions" subject)
                       (deleted-send world "accounts.listSubjectApiTokens" subject)
                       (deleted-send world "accounts.deleteSubjectApiToken" subject
                                     :parameters (list (cons "token_id" (invariant-uuid 7))))))))
        (is equal '("precondition_failed" "precondition_failed" "precondition_failed" "conflict"
                    "conflict" "not_found" "not_found" "not_found")
            (answers 1))
        (is equal (make-list 8 :initial-element "not_found") (answers 9))
        ;; no record of a key either
        (is equalp before (finalization-database (world-path world) connection))))))

(define-test no-credential-of-a-deleted-account-opens-anything
  ;; ADR 0012 AC 2, the model's invariant 2. Each worked before the deletion began.
  ;; WATCHED: the API tokens revoked and not deleted, which the foreign key refuses
  (with-deleted-world (world connection)
    (let* ((keys (koseki-verifier-keys (world-service world)))
           (session (store-credential (invariant-uuid 20)))
           (token (store-token-credential :api-token (invariant-uuid 21))))
      (world-account! world)
      (store-session! connection keys session)
      (store-api-token! connection keys token)
      (redemption-token! world)
      (flet ((opened ()
               (list (sign-in-outcome (lambda () (world-attempt! world "hana" *store-password*)))
                     (values (authenticate-session! connection session
                                                    :keys keys :now +store-now+ :absolute-ms 90000000
                                                    :idle-ms 90000000 :csrf-passes? t))
                     (values (authenticate-api-token! connection token :keys keys
                                                                       :now +store-now+)))))
        (is equal '(:signed-in :pass :pass) (opened))
        (execute! connection "UPDATE accounts SET state = 'deletion-pending' WHERE subject = ?"
                  +store-subject+)
        (deletion-add! connection :participants '())
        (deletion-lease! connection)
        (is eq :completed (finalization! connection :build '()))
        (is equal '(:failed :refuse :refuse) (opened))
        (is equal '(nil) (multiple-value-list
                          (redemption-attempt! world (redemption-text) *redemption-new-password*)))
        ;; Ada is not concerned
        (is eq :signed-in (sign-in-outcome (lambda () (world-attempt! world "ada" *store-password*))))))))

;;; The whole life, through the routes

(define-test a-person-is-made-deleted-and-made-again-with-the-same-name-as-somebody-else
  ;; ADR 0012 AC 49 and 50; MD-LIF-109 (3). The requests go through the stages of their operations, the
  ;; claim and the finalization are the store's calls that the worker makes, with no participant.
  ;; WATCHED: the record of the creation kept: the key answers with the old person
  (with-deleted-world (world connection)
    (let ((body "{\"login_name\":\"canary-login\",\"display_name\":\"Canary Display\",\"permissions\":[]}")
          (policy (deletion-test-policy)))
      (labels ((create () (deleted-send world "accounts.createSubject" nil :key "one" :body body))
               (ask (subject key) (deleted-send world "accounts.requestDeletion" subject :key key)))
        (let* ((made (create))
               (old (deleted-member made "id")))
          (is eql 201 (first made))
          (is eq :replayed (create))
          (is eql 201 (first (deleted-send world "accounts.createPasswordSetup" old :key "two")))
          (let* ((asked (ask old "three"))
                 (operation (deleted-member asked "operation_id")))
            (is eql 202 (first asked))
            ;; the name is held until the end
            (is equal "conflict" (deleted-send world "accounts.createSubject" nil :key "four" :body body))
            (is equal operation
                (with-write-transaction (connection)
                  (claim-deletion! connection policy :build '() :token +deletion-token+
                                                     :generation "generation-1" :now +store-now+
                                                     :claims-open? (constantly t))))
            (is eq :completed (finalization! connection :operation operation :build '()
                                                        ;; after every identifier of now
                                                        :event-id "ffffffff-ffff-7fff-bfff-ffffffffffff"
                                                        :now (+ 5 +store-now+)))
            ;; the records that the routes themselves have stored, by their paths and their answers.
            ;; A request made later, as the two below, stores one that names an identifier for a day
            (is equal '() (set-difference (finalization-places (world-path world) connection old)
                                          +finalization-keeps+ :test #'equal))
            (is equal "deleted" (deleted-member (deleted-send world "accounts.getSubject" old) "state"))
            ;; asked once more, with the key of before and with a new one: the one operation there is
            (dolist (key '("three" "five"))
              (is equal operation (deleted-member (ask old key) "operation_id") "~A" key))
            (dolist (name '("canary-login" "Canary Display"))
              (is equal '() (finalization-places (world-path world) connection name) "~A" name))
            ;; the same key and the same body, and another person
            (let* ((again (create))
                   (new (deleted-member again "id")))
              (is eql 201 (first again))
              (false (equal old new))
              (is equal '("active" "canary-login")
                  (let ((answer (deleted-send world "accounts.getSubject" new)))
                    (list (deleted-member answer "state") (deleted-member answer "login_name"))))
              (is equal '("account_provisioned")
                  (map 'list (lambda (item) (json-object-get item "kind"))
                       (deleted-member (deleted-send world "accounts.listAuditEvents" nil
                                                     :query (list (cons "subject_id" new)))
                                       "items")))
              (is equal (list "deletion_finalized" "deletion_requested" "setup_token_issued"
                              "account_provisioned")
                  (map 'list (lambda (item) (json-object-get item "kind"))
                       (deleted-member (deleted-send world "accounts.listAuditEvents" nil
                                                     :query (list (cons "subject_id" old)))
                                       "items")))
              (is eq nil (find-subject-deletion connection new))
              (is equal (list old) (mapcar #'first (deletion-table connection "tombstones"))))))))))

;;; The arguments

(define-test what-is-no-deleted-account-is-refused-and-not-shown
  (redaction-each
    (konbini.service.koseki.http::deleted-account-body m 1)
    (konbini.service.koseki.http::deleted-account-body (invariant-uuid 1) m)
    (konbini.service.koseki.http::listed-account-body m)))
