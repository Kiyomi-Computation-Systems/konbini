(in-package #:konbini.service.koseki.tests)

;;;; The end of a deletion (WP36): src/deletion-finalization.lisp.

(defun finalization! (connection &key (build +deletion-build+) (now (1+ +store-now+)))
  "FINALIZE-DELETION! of the operation of a test, in a transaction."
  (with-write-transaction (connection)
    (finalize-deletion! connection (deletion-test-policy)
                        :operation +deletion-id+ :build build :token +deletion-token+
                        :event-id +store-event-id+ :now now)))

(define-test a-participant-of-the-build-that-has-not-confirmed-keeps-everything
  ;; ADR 0012 AC 17; FL-KOS-DEL-01. Three rows, two of them settled, and a build of two.
  ;; THE DEFECT TO PLANT: the settled rows counted and compared with the length of the build. A second:
  ;; an identifier of the build that the operation lacks is not looked for
  (dolist (participants '((("archives" "acknowledged" 0 1) ("gone" "acknowledged" 0 1) "reader")
                          (("archives" "acknowledged" 0 1))))
    (with-deletion-database (connection)
      (deletion-add! connection :participants participants)
      (deletion-lease! connection)
      (let ((before (list (deletion-table connection "accounts") (deletion-row connection))))
        (is eq :not-permitted (finalization! connection))
        (is equal before (list (deletion-table connection "accounts") (deletion-row connection))))
      (is equal '() (deletion-table connection "tombstones")))))

(defun finalization-tables (path)
  "((TABLE COLUMN) ...): each column of the schema at PATH that can hold the identifier of an account: it
refers to accounts, or its name says so. The library refuses a pragma, so the binding asks."
  (sb-int:with-float-traps-masked (:overflow :invalid :divide-by-zero :inexact)
    (sqlite:with-open-database (database path)
      (sqlite:execute-to-list
       database
       "SELECT t.name, c.name FROM sqlite_schema AS t, pragma_table_info(t.name) AS c WHERE t.type = 'table' AND (c.name IN ('subject', 'about_subject', 'actor') OR EXISTS (SELECT 1 FROM pragma_foreign_key_list(t.name) AS k WHERE k.\"table\" = 'accounts' AND k.\"from\" = c.name)) ORDER BY 1, 2"))))

(alexandria:define-constant +finalization-keeps+ '("audit_events" "deletion_operations" "tombstones")
  :test #'equal
  :documentation "The tables that may name a deleted account: they hold identifiers alone.")

(define-test no-table-names-a-deleted-account-but-the-three-that-may
  ;; ADR 0012 AC 49; the plan, 1.4: a table of a later migration that nobody added to FINALIZE-DELETION!
  ;; fails here, by the schema and not by a list. WP36 adds a row in every one of these tables first.
  ;; THE DEFECT TO PLANT: api_token_permissions skipped
  (with-database (path)
    (with-connection (connection path)
      (let ((keys (store-keys)))
        (store-account! connection :state "deletion-pending" :permissions '("admin") :phc "phc")
        (store-session! connection keys (store-credential))
        (store-api-token! connection keys (store-token-credential :api-token (invariant-uuid 1))
                          :permissions '("admin"))
        (store-setup-token! connection keys
                            (store-token-credential :setup-token (invariant-uuid 2))))
      (deletion-add! connection :participants '(("archives" "acknowledged" 0 1)
                                                ("reader" "not_in_build" 0 1)))
      (deletion-lease! connection)
      (is eq :completed (finalization! connection :build '("archives")))
      (let ((tables (finalization-tables path)))
        (true (member '("sessions" "subject") tables :test #'equal))
        (is equal +finalization-keeps+
            (remove-duplicates
             (mapcar #'first
                     (remove-if (lambda (place)
                                  (zerop (query-value
                                          connection
                                          (format nil "SELECT count(*) FROM ~A WHERE ~A = ?"
                                                  (first place) (second place))
                                          +store-subject+)))
                                tables))
             :test #'string=)))
      (is = 0 (query-value connection "SELECT count(*) FROM api_token_permissions"))
      (is equal (list (list +store-subject+ +deletion-id+ (1+ +store-now+)))
          (deletion-table connection "tombstones")))))
