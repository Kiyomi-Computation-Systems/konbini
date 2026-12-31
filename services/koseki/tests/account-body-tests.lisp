(in-package #:konbini.service.koseki.tests)

;;;; The representation Account, and its entity tag. The helpers are prefixed ACCOUNT-BODY-.

(define-test an-account-is-shown-by-exactly-these-members
  ;; ADR 0014, "Public API"; AC 56: no password, hash or verifier.
  ;; WATCH IT FAIL: the stored text "deletion-pending" written for the state; a member left out or
  ;; added, the revision above all
  (is equalp (list (cons "id" +store-subject+) (cons "login_name" "hana")
                   (cons "display_name" "Hana") (cons "permissions" (vector "admin"))
                   (cons "state" "deletion_pending")
                   (cons "created_at" "2026-09-13T14:25:31.482Z")
                   (cons "updated_at" "2026-09-13T14:25:32.482Z"))
      (konbini.lib.json:json-object-members
       (account-body (store-make-account :permissions '(:admin) :state :deletion-pending
                                         :updated-at (+ 1000 +store-now+))))))

(define-test each-state-has-its-word-on-the-wire-and-an-account-may-hold-nothing
  ;; WATCHED: a state left out of the table
  (dolist (row '((:active "active") (:disabled "disabled")
                 (:deletion-pending "deletion_pending")))
    (let ((body (account-body (store-make-account :state (first row)))))
      (is equal (second row) (json-object-get body "state"))
      ;; an empty array, and no null
      (is equalp (vector) (json-object-get body "permissions")))))

(define-test every-permission-has-its-word-on-the-wire
  ;; The words are those of the core's +STORED-PERMISSIONS+. WATCHED: a permission added to the
  ;; vocabulary alone
  (is equalp (map 'vector (lambda (permission) (string-downcase (redaction-opaque permission)))
                  konbini.lib.identity:+permissions+)
      (json-object-get (account-body (store-make-account
                                      :permissions (copy-list konbini.lib.identity:+permissions+)))
                       "permissions")))

(define-test the-tag-of-an-account-names-its-subject-and-revision-and-nothing-else
  ;; WATCHED: the revision left out; the subject left out; the time of the change put in
  (let ((tag (account-entity-tag (store-make-account))))
    (is equal (konbini.lib.http:make-entity-tag "accounts.account" +store-subject+ 1) tag)
    (is equal tag (account-entity-tag (store-make-account :updated-at 5 :login-name "ren")))
    (false (equal tag (account-entity-tag (store-make-account :revision 2))))
    (false (equal tag (account-entity-tag
                       (store-make-account :subject +store-other-subject+))))))

(define-test what-is-no-account-is-refused-and-not-shown
  (redaction-each
    (account-body m)
    (account-entity-tag m)
    (account-body w)))
