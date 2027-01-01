(in-package #:konbini.app.tests)

;;;; Which test holds each operation of the accounts to its documented answers (the Phase 3 plan,
;;;; WP27). The ledger of `full` leaves the accounts to the KOSEKI-*-TESTS files, which run against
;;;; KS-PROFILE; this file shows that nothing falls between the two. The helpers are prefixed KSL-.

(alexandria:define-constant +ks-ledger-owners+
    '(("accounts.changePassword"
       . every-documented-answer-of-the-password-change-is-given-and-no-other)
      ("accounts.createApiToken"
       . every-documented-answer-of-the-operations-on-tokens-is-given-and-no-other)
      ("accounts.createPasswordSetup"
       . every-documented-answer-of-the-setup-tokens-is-given-and-no-other)
      ("accounts.createSession" . every-documented-answer-of-the-sign-in-is-given-and-no-other)
      ("accounts.createSubject"
       . every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other)
      ("accounts.deleteApiToken"
       . every-documented-answer-of-the-operations-on-tokens-is-given-and-no-other)
      ("accounts.deleteOwnAccount" . every-documented-answer-of-the-deletions-is-given-and-no-other)
      ("accounts.deleteSession"
       . every-documented-answer-of-the-operations-on-sessions-is-given-and-no-other)
      ("accounts.deleteSubjectApiToken"
       . every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other)
      ("accounts.deleteSubjectSession"
       . every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other)
      ("accounts.getApiToken"
       . every-documented-answer-of-the-operations-on-tokens-is-given-and-no-other)
      ("accounts.getCurrentSession"
       . every-documented-answer-of-the-operations-on-sessions-is-given-and-no-other)
      ("accounts.getDeletionOperation" . every-documented-answer-of-the-deletions-is-given-and-no-other)
      ("accounts.getOwnAccount" . every-documented-answer-on-accounts-is-given-and-no-other)
      ("accounts.getSubject" . every-documented-answer-on-accounts-is-given-and-no-other)
      ("accounts.listApiTokens"
       . every-documented-answer-of-the-operations-on-tokens-is-given-and-no-other)
      ("accounts.listAuditEvents"
       . every-documented-answer-of-the-audit-events-is-given-and-no-other)
      ("accounts.listDeletionOperations" . every-documented-answer-of-the-deletions-is-given-and-no-other)
      ("accounts.listSessions"
       . every-documented-answer-of-the-operations-on-sessions-is-given-and-no-other)
      ("accounts.listSubjectApiTokens"
       . every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other)
      ("accounts.listSubjectSessions"
       . every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other)
      ("accounts.listSubjects" . every-documented-answer-on-accounts-is-given-and-no-other)
      ("accounts.redeemPasswordSetup"
       . every-documented-answer-of-the-setup-tokens-is-given-and-no-other)
      ("accounts.replaceSubjectState"
       . every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other)
      ("accounts.requestDeletion" . every-documented-answer-of-the-deletions-is-given-and-no-other)
      ("accounts.resumeDeletion" . every-documented-answer-of-the-deletions-is-given-and-no-other)
      ("accounts.rotateApiToken"
       . every-documented-answer-of-the-operations-on-tokens-is-given-and-no-other)
      ("accounts.rotateSession"
       . every-documented-answer-of-the-operations-on-sessions-is-given-and-no-other)
      ("accounts.updateOwnAccount" . every-documented-answer-on-accounts-is-given-and-no-other)
      ("accounts.updateSubject" . every-documented-answer-on-accounts-is-given-and-no-other))
  :test #'equal
  :documentation "(OPERATION-ID . TEST), one for each operation of Koseki: the test that asks the
ledger for every status, media type and code of that operation (KS-LEDGER-FINDINGS). The pointer
lists of those tests come from here (KSL-OWNED-POINTERS).")

(defun ksl-operations ()
  "The identifiers of the operations of Koseki, of both manifests, sorted."
  (sort (alexandria:mappend (lambda (data)
                              (mapcar #'konbini.lib.http:operation-id
                                      (konbini.lib.http:manifest-operations
                                       (konbini.lib.http:read-route-manifest data))))
                            (list (konbini.service.koseki.http:koseki-manifest)
                                  (konbini.service.koseki.http:koseki-administration-manifest)))
        #'string<))

;;; The two documents

(defun ksl-document (profile ids)
  (ct-recorder-document
   (make-ct-recorder :document (compose-profile-document profile ids "0.0.0-dev"))))

(defun ksl-full-document ()
  (ksl-document (konbini.app.full:make-full-profile)
                '(:koseki :fake-akaibu :fake-shimbun :fake-tenki)))

(defun ksl-tests-document () (ksl-document (ks-profile) '(:koseki :vault)))

(defun ksl-escaped (text)
  "TEXT as a token of a JSON pointer."
  (with-output-to-string (out)
    (map nil (lambda (character)
               (case character
                 (#\~ (write-string "~0" out))
                 (#\/ (write-string "~1" out))
                 (t (write-char character out))))
         text)))

(defun ksl-pointers-of (document)
  "(OPERATION-ID . POINTER) of each operation of DOCUMENT, POINTER as a finding of the ledger has
it."
  (alexandria:mappend
   (lambda (path)
     (mapcan (lambda (entry)
               (let ((id (and (konbini.lib.json:json-object? (cdr entry))
                              (konbini.lib.json:json-object-get (cdr entry) "operationId"))))
                 (when id
                   (list (cons id (format nil "/paths/~A/~A" (ksl-escaped (car path))
                                          (car entry)))))))
             (konbini.lib.json:json-object-members (cdr path))))
   (konbini.lib.json:json-object-members (oa-at document "paths"))))

(defun ksl-accounts-pointers (document)
  "Those of KSL-POINTERS-OF that are operations of the accounts."
  (remove-if-not (lambda (entry) (alexandria:starts-with-subseq "accounts." (car entry)))
                 (ksl-pointers-of document)))

(defun ksl-owned-pointers (test)
  "The pointers of the operations that TEST owns, for KS-LEDGER-FINDINGS: at least one."
  (let ((pointers (ksl-pointers-of (ksl-tests-document)))
        (owned (remove test +ks-ledger-owners+ :key #'cdr :test-not #'eq)))
    (true owned "~A owns no operation" test)
    (mapcar (lambda (row) (cdr (assoc (car row) pointers :test #'string=))) owned)))

;;; The table

(define-test every-operation-of-the-accounts-has-one-test-that-owns-its-answers
  ;; A row left out, or one of an operation that is gone, fails. WATCHED: the row of getSubject gone
  (is equal (ksl-operations) (sort (mapcar #'car +ks-ledger-owners+) #'string<))
  ;; and the document has the operations of the manifests
  (is equal (ksl-operations)
      (sort (mapcar #'car (ksl-accounts-pointers (ksl-full-document))) #'string<)))

(defun ksl-test-forms ()
  "The DEFINE-TEST forms of the files whose tests may own an operation, read and not evaluated."
  (let ((*package* (find-package '#:konbini.app.tests))
        (*read-eval* nil))
    (alexandria:mappend
     (lambda (file)
       (remove 'define-test (remove-if-not #'consp (uiop:read-file-forms file))
               :key #'first :test-not #'eq))
     (uiop:directory-files (asdf:system-relative-pathname "konbini.app/tests" "tests/")
                           "koseki-*-tests.lisp"))))

(defun ksl-within? (part tree)
  "True when PART, compared by EQUAL, stands somewhere in TREE."
  (or (equal part tree)
      (and (consp tree)
           (or (ksl-within? part (car tree)) (ksl-within? part (cdr tree))))))

(defun ksl-starts? (parts tree)
  "True when the elements of TREE, which may be a dotted list, begin with PARTS."
  (or (endp parts)
      (and (consp tree)
           (equal (first parts) (car tree))
           (ksl-starts? (rest parts) (cdr tree)))))

(defun ksl-empty-ledger? (tree)
  "True when TREE has (IS EQUAL '() (KS-LEDGER-FINDINGS ...))."
  (and (consp tree)
       (or (and (ksl-starts? '(is equal '()) tree)
                (ksl-starts? '(ks-ledger-findings) (car (cdddr tree))))
           (ksl-empty-ledger? (car tree))
           (ksl-empty-ledger? (cdr tree)))))

(defun ksl-names-its-pointers? (owner form)
  "True when FORM, the test OWNER, takes its pointers from the table or writes every one out."
  (or (ksl-within? `(ksl-owned-pointers ',owner) form)
      (every (lambda (pointer) (ksl-within? pointer form)) (ksl-owned-pointers owner))))

(define-test an-owner-asks-the-ledger-for-what-it-owns
  ;; A name in the table is no promise: the test is there, asks for the operations that it owns, and
  ;; says that the ledger lacks nothing of them.
  ;; WATCHED: the test of the password change content with a ledger that lacks something
  (let ((forms (ksl-test-forms)))
    (dolist (owner (remove-duplicates (mapcar #'cdr +ks-ledger-owners+)))
      (let ((form (find owner forms :key #'second)))
        (true form "~A is no test of these files" owner)
        (true (ksl-names-its-pointers? owner form) "~A does not ask for what it owns" owner)
        (true (ksl-empty-ledger? form) "~A does not end with an empty ledger" owner)))))

(define-test the-ledger-of-the-full-profile-demands-the-answers-of-each-owner
  ;; The statuses, media types and codes that an empty ledger of `full` lacks, by owner. The tests
  ;; hold the same numbers over KS-PROFILE.
  ;; WATCHED: getOwnAccount given to the test of the tokens; a 404 more of updateOwnAccount
  (let ((recorder (make-ct-recorder :document (ksl-full-document))))
    (dolist (row '((every-documented-answer-on-accounts-is-given-and-no-other . 62)
                   (every-documented-answer-of-the-operations-on-tokens-is-given-and-no-other . 59)
                   (every-documented-answer-of-the-operations-on-sessions-is-given-and-no-other
                    . 41)
                   (every-documented-answer-of-the-setup-tokens-is-given-and-no-other . 24)
                   (every-documented-answer-of-the-password-change-is-given-and-no-other . 11)
                   (every-documented-answer-of-the-administration-of-accounts-is-given-and-no-other
                    . 72)
                   (every-documented-answer-of-the-sign-in-is-given-and-no-other . 11)
                   (every-documented-answer-of-the-audit-events-is-given-and-no-other . 10)
                   (every-documented-answer-of-the-deletions-is-given-and-no-other . 59)))
      (is = (cdr row) (length (ks-ledger-findings recorder (ksl-owned-pointers (car row))))
          "~A" (car row)))))

;;; The coverage carries over: the accounts are one contract in both documents

(defun ksl-references (value)
  "The texts of every $ref in VALUE."
  (cond ((konbini.lib.json:json-object? value)
         (alexandria:mappend (lambda (member)
                               (if (and (string= "$ref" (car member)) (stringp (cdr member)))
                                   (list (cdr member))
                                   (ksl-references (cdr member))))
                             (konbini.lib.json:json-object-members value)))
        ((and (vectorp value) (not (stringp value)))
         (alexandria:mappend #'ksl-references (coerce value 'list)))
        (t '())))

(defun ksl-at (document reference)
  "What REFERENCE, #/components/KIND/NAME, names in DOCUMENT."
  (apply #'oa-at document (rest (uiop:split-string reference :separator "/"))))

(defun ksl-reached (document values)
  "The references that VALUES reach in DOCUMENT, through one another, sorted."
  (serapeum:nlet next ((pending (alexandria:mappend #'ksl-references values)) (seen '()))
    (cond ((endp pending) (sort seen #'string<))
          ((member (first pending) seen :test #'string=) (next (rest pending) seen))
          (t (next (append (ksl-references (ksl-at document (first pending))) (rest pending))
                   (cons (first pending) seen))))))

(defun ksl-contract (document)
  "(NAME . JSON) of each operation of the accounts in DOCUMENT, of each component that they reach
and of the security schemes."
  (flet ((json (value) (konbini.lib.json:write-json value)))
    (let* ((paths (konbini.lib.json:json-object-members (oa-at document "paths")))
           (items (remove-if-not (lambda (path)
                                   (some (lambda (entry)
                                           (alexandria:starts-with-subseq
                                            (format nil "/paths/~A/" (ksl-escaped (car path)))
                                            (cdr entry)))
                                         (ksl-accounts-pointers document)))
                                 paths)))
      (append (mapcar (lambda (path) (cons (car path) (json (cdr path)))) items)
              (mapcar (lambda (reference) (cons reference (json (ksl-at document reference))))
                      (ksl-reached document (mapcar #'cdr items)))
              (list (cons "securitySchemes"
                          (json (oa-at document "components" "securitySchemes"))))))))

(define-test the-accounts-are-one-contract-in-the-full-profile-and-in-the-tests-profile
  ;; WATCHED: a tests profile that describes Koseki by itself, without the administration group
  (let ((full (ksl-contract (ksl-full-document)))
        (tests (ksl-contract (ksl-tests-document))))
    ;; a component is reached through another one, so the walk goes on past the first
    (true (assoc "#/components/schemas/accounts.AuditEventKind" full :test #'string=))
    (is equal (mapcar #'car full) (mapcar #'car tests))
    (dolist (row full)
      (is equal (cdr row) (cdr (assoc (car row) tests :test #'string=)) "~A" (car row)))))
