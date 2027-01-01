;;;; konbini purge-unknown-subjects, and what restore says of a database with the accounts (WP38; ADR 0012,
;;;; "Limits after restoring Koseki"; ADR 0005, "Operator command lock"). The databases are those of
;;;; reconciliation-tests.lisp. The command beside a real `serve` is the built executable's. The helpers are
;;;; prefixed US-.

(in-package #:konbini.app.tests)

(defun us-run (directory arguments &rest keys &key more (factory #'rc-profile) &allow-other-keys)
  "SC-RUN of the command line ARGUMENTS for RC-PROFILE, or for FACTORY's, with its databases in DIRECTORY; MORE,
\(KEY . TEXT) of configuration, comes before the keys of RC-PAIRS, and the other KEYS go to SC-RUN."
  (apply #'sc-run arguments
         (st-entries (append (mapcar (lambda (pair) (format nil "~A=~A" (car pair) (cdr pair)))
                                     (append (pt-environment
                                              (remove-duplicates (append more (rc-pairs directory))
                                                                 :key #'car :test #'equal :from-end t))
                                             *ks-secrets*))))
         :factory factory (alexandria:remove-from-plist keys :more :factory)))

(defun us-files (directory)
  "The digest of every database file in DIRECTORY and of its log, by name."
  (mapcar (lambda (path) (cons path (konbini.lib.sqlite:file-sha-256 path)))
          (remove-if-not #'probe-file
                         (mappend (lambda (path) (list path (concatenate 'string path "-wal")))
                                  (list (rc-koseki directory) (rc-archives directory)
                                        (rc-reader directory))))))

(defun us-refused? (lines reason)
  "True when LINES are one, a command_failed of this command for REASON."
  (and (= 1 (length lines))
       (sv-line-with lines "command_failed")
       (op-field? (first lines) "command" "\"purge-unknown-subjects\"")
       (op-field? (first lines) "reason" (format nil "\"~A\"" reason))))

(defun us-numbers (lines code)
  "(PARTICIPANT . NUMBER) of each line CODE of LINES, in order; PARTICIPANT is NIL where the line has none."
  (mappend (lambda (line)
             (and (sv-line-with (list line) code)
                  (let ((object (konbini.lib.json:parse-json (sb-ext:string-to-octets line :external-format :utf-8))))
                    (list (cons (konbini.lib.json:json-object-get object "participant")
                                (konbini.lib.json:json-object-get object "subjects"))))))
           lines))

(define-test without-confirm-the-command-counts-and-changes-no-file
  ;; the owner's answer 9A; ADR 0012 AC 37. WATCHED: the pass run first
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     ;; a pass would repair this one
     (rc-purge! (rc-reader directory) +rc-subject+)
     (let ((before (us-files directory)))
       (multiple-value-bind (status lines err) (us-run directory '("purge-unknown-subjects"))
         (is = 0 status)
         (is equal "" err)
         ;; the last line, one for each participant, and the two of what a pass would repair
         (is = 5 (length lines))
         (true (op-field? (sv-line-with lines "purge_planned") "subjects" "1")))
       (is equal before (us-files directory))))))

(define-test without-confirm-the-command-says-what-it-would-do-with-it
  ;; No run says 0 alone while it changes something, or would: a pass runs first, which purges what a recorded
  ;; deletion lacks and deletes again whom a receipt names. RC-DISAGREE! has an account with a receipt; a
  ;; receipt that nobody knows, whose subject the archives have data of, so it is no unknown subject when the
  ;; pass is over; two deletions that are recorded; and one unknown subject.
  ;; WATCHED: the lines of the recorded ones omitted; the subjects of step 1 counted as unknown
  (rc-call
   (lambda (directory)
     (rc-disagree! directory)
     (flet ((said (confirm? &rest codes)
              (multiple-value-bind (status lines)
                  (us-run directory (list* "purge-unknown-subjects" (and confirm? '("--confirm"))))
                (is = 0 status)
                (is = (length lines) (reduce #'+ codes :key (lambda (code) (length (us-numbers lines code)))))
                (mapcar (lambda (code) (us-numbers lines code)) codes))))
       (let ((expected '((("archives" . 1) ("reader" . 0)) (("archives" . 3) ("reader" . 2)) ((nil . 2)) ((nil . 1))))
             (nothing '((("archives" . 0) ("reader" . 0)) () () ((nil . 0))))
             (planned '("unknown_subjects_counted" "recorded_subjects_counted" "unrecorded_deletions_counted"
                        "purge_planned"))
             (done '("unknown_subjects_purged" "recorded_subjects_purged" "unrecorded_deletions_recorded"
                     "purge_completed")))
         (is equal expected (apply #'said nil planned))
         (is equal expected (apply #'said t done))
         ;; and then there is nothing
         (is equal nothing (apply #'said nil planned))
         (is equal nothing (apply #'said t done)))))))

(defun us-listing (directory)
  "The name and the digest of every file in DIRECTORY but the locks and the shared memory of a log."
  (mapcar (lambda (path) (cons (file-namestring path)
                               (konbini.lib.sqlite:file-sha-256 (sb-ext:native-namestring path))))
          (remove-if (lambda (path) (or (alexandria:ends-with-subseq "lock" (file-namestring path))
                                        (alexandria:ends-with-subseq "-shm" (file-namestring path))))
                     (uiop:directory-files directory))))

(defun us-kill! (path statement &rest values)
  "Leave the database at PATH as a killed process does, with its last commit, STATEMENT with VALUES, in the
log alone."
  (let ((copies (mapcar (lambda (suffix) (cons (concatenate 'string path suffix)
                                               (concatenate 'string path ".killed" suffix)))
                        '("" "-wal"))))
    (pp-with-database
     path
     (lambda (connection)
       (apply #'konbini.lib.sqlite:execute! connection statement values)
       (dolist (copy copies) (uiop:copy-file (car copy) (cdr copy)))))
    (dolist (copy copies) (rename-file (cdr copy) (car copy)))))

(define-test without-confirm-the-log-of-a-killed-serve-stays-as-it-is
  ;; ADR 0005: what only reads a database never checkpoints. One item is in the log of the archives alone, and
  ;; is counted; one account is in that of Koseki alone, and its data is not.
  ;; WATCHED: a :WORKER connection on the participants' databases, whose close moves the log into the file; one
  ;; on Koseki's
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-reader directory) +rc-third+)
     (us-kill! (rc-archives directory)
               "INSERT INTO items (id, subject, title, revision, created_at) VALUES ('k', ?, 't', 1, 't')"
               +rc-other+)
     (us-kill! (rc-koseki directory)
               "INSERT INTO accounts VALUES (?, 'hana', 'Hana', 'active', 1, 1, 1)" +rc-third+)
     (dolist (path (list (rc-archives directory) (rc-koseki directory)))
       (true (plusp (konbini.app::%file-size (concatenate 'string path "-wal")))))
     (let ((before (us-listing directory)))
       (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects"))
         (is = 0 status)
         (is equal '(("archives" . 1) ("reader" . 0)) (us-numbers lines "unknown_subjects_counted")))
       ;; the reader, which had no log, has none now either
       (is equal before (us-listing directory))))))

(define-test with-confirm-the-data-is-gone-and-a-second-run-finds-nothing
  ;; ADR 0012 AC 37, 40; ADR 0005 AC 21. WATCHED: the purge run for the participants that hold data alone
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (dolist (found '("1" "0"))
       (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects" "--confirm"))
         (is = 0 status)
         (true (op-field? (sv-line-with lines "purge_completed") "subjects" found) "~S" lines)
         (false (search +rc-other+ (format nil "~A" lines))))
       ;; every participant has its receipt when the command ends, not only at a later pass
       (is equal '(1 1) (mapcar (lambda (path) (length (second (pp-data path))))
                                (list (rc-archives directory) (rc-reader directory)))
           "~A" found))
     (let ((operation (second (first (ks-rows (rc-koseki directory)
                                              "SELECT subject, operation FROM tombstones")))))
       (dolist (path (list (rc-archives directory) (rc-reader directory)))
         (is equal (list '() (list (cons +rc-other+ operation))) (pp-data path)))))))

(define-test a-held-lock-of-any-participant-refuses-the-command-and-names-the-service
  ;; ADR 0005: "names the service whose database is locked"; ADR 0012 AC 37. WATCHED: no lock taken for a
  ;; participant
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (let ((before (us-files directory)))
       (dolist (arguments '(("purge-unknown-subjects") ("purge-unknown-subjects" "--confirm")))
         (multiple-value-bind (status lines)
             (us-run directory arguments
                     :lock-function (lambda (path)
                                      (when (string= path (rc-reader directory))
                                        (error 'database-lock-held :path path))
                                      path))
           (is = 1 status)
           (is = 1 (length lines))
           (true (us-refused? lines "operator_lock_held"))
           (true (op-field? (first lines) "service" "\"fake-reader\""))))
       (is equal before (us-files directory))))))

(define-test the-lines-and-the-status-are-decided-in-one-place
  ;; question 2 of the plan of WP38, its recommended option A. WATCHED: a
  ;; subject that two participants hold counted twice; 1 answered when somebody was found; the line of the
  ;; recorded subjects omitted
  (flet ((report (lists confirmed? &rest repairs)
           (let* ((output (make-string-output-stream))
                  (status (apply #'konbini.app::report-unknown-subjects!
                                 (konbini.app::%make-sink
                                  (konbini.lib.logging:make-stream-writer output) :info)
                                 lists confirmed? repairs)))
             (list* status
                    (mapcar (lambda (line)
                              (subseq line (search "\"event\"" line) (position #\} line)))
                            (sv-lines output))))))
    ;; two strings, as two databases answer them
    (let ((lists (list '("archives" "s1" "s2") (list "reader" (copy-seq "s1")) '("weather"))))
      (is equal '(0 "\"event\":\"unknown_subjects_counted\",\"participant\":\"archives\",\"subjects\":2"
                  "\"event\":\"unknown_subjects_counted\",\"participant\":\"reader\",\"subjects\":1"
                  "\"event\":\"unknown_subjects_counted\",\"participant\":\"weather\",\"subjects\":0"
                  "\"event\":\"purge_planned\",\"confirmed\":false,\"subjects\":2")
          (report lists nil))
      (is equal '(0 "\"event\":\"unknown_subjects_purged\",\"participant\":\"archives\",\"subjects\":2"
                  "\"event\":\"unknown_subjects_purged\",\"participant\":\"reader\",\"subjects\":1"
                  "\"event\":\"unknown_subjects_purged\",\"participant\":\"weather\",\"subjects\":0"
                  "\"event\":\"purge_completed\",\"subjects\":2")
          (report lists t)))
    (let ((repairs '(:unrecorded 3 :recorded (("archives" . 0) ("reader" . 2)))))
      (is equal '(0 "\"event\":\"unknown_subjects_counted\",\"participant\":\"reader\",\"subjects\":0"
                  "\"event\":\"recorded_subjects_counted\",\"participant\":\"reader\",\"subjects\":2"
                  "\"event\":\"unrecorded_deletions_counted\",\"subjects\":3"
                  "\"event\":\"purge_planned\",\"confirmed\":false,\"subjects\":0")
          (apply #'report '(("reader")) nil repairs))
      (is equal '(0 "\"event\":\"unknown_subjects_purged\",\"participant\":\"reader\",\"subjects\":0"
                  "\"event\":\"recorded_subjects_purged\",\"participant\":\"reader\",\"subjects\":2"
                  "\"event\":\"unrecorded_deletions_recorded\",\"subjects\":3"
                  "\"event\":\"purge_completed\",\"subjects\":0")
          (apply #'report '(("reader")) t repairs)))
    (is equal '(0 "\"event\":\"purge_planned\",\"confirmed\":false,\"subjects\":0") (report '() nil))))

(define-test a-profile-without-the-accounts-has-nobody-to-ask
  ;; the command is the application's, so every build lists it
  (multiple-value-bind (status lines)
      (sc-run '("purge-unknown-subjects" "--confirm") (st-entries '())
              :factory (lambda () (make-profile :id :none :services '())))
    (is = 1 status)
    (true (us-refused? lines "unknown_command"))
    (false (op-field? (first lines) "service" ""))))

;; WATCHED: said of every service; the notice of the next start said of the accounts alone, or after what is to be
;; repeated
(define-test a-restore-of-the-accounts-says-that-later-deletions-are-to-be-repeated
  ;; ADR 0005, restore, case 2, and "It prints a notice that the next start will"; ADR 0012, "Limits after
  ;; restoring Koseki"
  (rc-call
   (lambda (directory)
     (dolist (row '(("koseki" t) ("fake-akaibu" nil)))
       (destructuring-bind (service told?) row
         (let ((copy (format nil "~A~A.copy" directory service))
               (before (format nil "~A~A.before" directory service)))
           (is = 0 (us-run directory (list "backup" service copy)))
           (flet ((codes (&rest more)
                    (multiple-value-bind (status lines)
                        (us-run directory (list* "restore" service copy "--backup" before more))
                      (is = 0 status)
                      (let ((line (sv-line-with lines "deletions_to_repeat"))
                            (notice (sv-line-with lines "reconciliation_at_next_start")))
                        (when line
                          (true (op-field? line "level" "\"warn\""))
                          (true (op-field? line "service" "\"koseki\""))
                          (true (op-field? line "instruction"
                                           "\"Repeat every deletion made since this backup was taken.\""))
                          (true (< (or (position notice lines :test #'equal) (length lines))
                                   (position line lines :test #'equal))))
                        (when notice
                          (true (op-field? notice "level" "\"info\""))
                          (true (op-field? notice "service" (format nil "\"~A\"" service)))
                          (true (op-field? notice "notice" "\"The next start reconciles deletions.\"")))
                        (list (and (sv-line-with lines "restore_completed") t) (and notice t)
                              (and line t))))))
             (is equal '(nil nil nil) (codes) "~A" service)
             (is equal (list t t told?) (codes "--confirm") "~A" service))))))))

;;; What the command refuses, and what it does not reach

(defun us-reader-path (directory) (rc-reader directory))

(defun us-profile (&key (purge #'konbini.service.fake-akaibu:purge-items!)
                        (record #'konbini.service.koseki:record-tombstone!)
                        (reader? t))
  "A function that makes RC-PROFILE with the reader's :DELETION-PURGE replaced by PURGE, Koseki's operation
:RECORD-TOMBSTONE by RECORD, and without the reader when not READER?."
  (lambda ()
    (let* ((base (rc-profile))
           (koseki (profile-service base :koseki))
           (reconciliation (copy-list (service-spec-reconciliation koseki))))
      (setf (getf reconciliation :record-tombstone) record)
      (make-profile
       :id :reconciliation-test
       :services
       (append
        (list (make-service-spec
               :id :koseki :required? t :database? t
               :migration-registry #'konbini.service.koseki:koseki-registry
               :constructor #'konbini.service.koseki:make-koseki-service
               :authenticator (service-spec-authenticator koseki)
               :capabilities (service-spec-capabilities koseki)
               :declarations (konbini.service.koseki:koseki-declarations "koseki")
               :rules (konbini.service.koseki:koseki-rules "koseki")
               :stall-thresholds-seconds
               (konbini.service.koseki:koseki-stall-thresholds-seconds "koseki")
               :reconciliation reconciliation
               :after-reconciliation #'konbini.service.koseki:warn-without-administrator!)
              (profile-service base :fake-akaibu))
        (and reader?
             (list (make-service-spec
                    :id :fake-reader :database? t :depends-on '(:koseki)
                    :migration-registry #'konbini.service.fake-akaibu:fake-akaibu-registry
                    :constructor #'konbini.service.fake-akaibu:make-fake-akaibu
                    :deletion-participant "reader"
                    :deletion-purge purge
                    :deletion-receipts #'konbini.service.fake-akaibu:item-receipts
                    :deletion-subjects #'konbini.service.fake-akaibu:item-subjects))))))))

(defun us-add-account! (directory subject state)
  (kss-execute! (rc-koseki directory)
                "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES (?, ?, ?, ?, 1, 1, 1)"
                subject (format nil "login-canary-~A" (subseq subject 30))
                (format nil "Display Canary ~A" (subseq subject 30)) state))

(defun us-rows (directory)
  "Every row of Koseki's accounts, operations and tombstones, and the items and receipts of both participants."
  (list (ks-rows (rc-koseki directory) "SELECT * FROM accounts ORDER BY subject")
        (ks-rows (rc-koseki directory) "SELECT * FROM deletion_operations ORDER BY subject")
        (ks-rows (rc-koseki directory) "SELECT * FROM tombstones ORDER BY subject")
        (ks-rows (rc-archives directory) "SELECT * FROM items ORDER BY subject")
        (ks-rows (rc-reader directory) "SELECT * FROM items ORDER BY subject")))

(defun us-count (lines code)
  "The \"subjects\" field of the line CODE of LINES, as text."
  (let ((line (sv-line-with lines code)))
    (and line
         (let* ((start (+ (search "\"subjects\":" line) (length "\"subjects\":")))
                (end (position-if-not #'digit-char-p line :start start)))
           (subseq line start end)))))

(define-test every-known-subject-keeps-its-rows-and-only-the-unknown-is-purged
  ;; ADR 0012, "unknown": no account in any state and no tombstone. A pending deletion is known too.
  ;; WATCHED: the purge run for every subject that a participant holds
  (rc-call
   (lambda (directory)
     (let ((active "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c11")
           (disabled "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c12")
           (pending +fixture-subject-id+))
       (us-add-account! directory active "active")
       (us-add-account! directory disabled "disabled")
       (pp-ask-for-deletion! (rc-koseki directory))
       (dolist (subject (list active disabled pending +rc-other+))
         (rc-add-item! (rc-archives directory) subject)
         (rc-add-item! (rc-reader directory) subject))
       (let ((before (us-rows directory)))
         (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects" "--confirm"))
           (is = 0 status)
           (is equal "1" (us-count lines "purge_completed") "~S" lines)
           (false (search "Canary" (format nil "~A" lines)))
           (false (search "login-canary" (format nil "~A" lines)))
           (false (search "0199d0c5" (format nil "~A" lines))))
         (let ((after (us-rows directory))
               (known (list active disabled pending)))
           (flet ((of-known (rows column)
                    (remove-if-not (lambda (row) (member (nth column row) known :test #'equal)) rows)))
             ;; accounts and operations as they were, items of the known as they were
             (is equal (first before) (first after))
             (is equal (of-known (second before) 1) (of-known (second after) 1))
             (is equal (of-known (fourth before) 1) (of-known (fourth after) 1))
             (is equal (of-known (fifth before) 1) (of-known (fifth after) 1))
             (is = 3 (length (fourth after)))
             (is = 3 (length (fifth after)))
             (is equal (list +rc-other+) (mapcar #'first (third after)))
             ;; the audit of each tombstone, with the operation
             (is equal (list (list +rc-other+ (second (first (third after)))))
                 (ks-rows (rc-koseki directory)
                          "SELECT subject, resource FROM audit_events WHERE kind = 'tombstone_recorded'")))))))))

(define-test a-tombstoned-subject-is-not-counted-and-the-pass-alone-purges-its-data
  ;; ADR 0012 AC 37; a tombstone is KNOWN. WATCHED: the purge of the pass left out of --confirm
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (us-run directory '("purge-unknown-subjects" "--confirm"))
     ;; the reader restored from before
     (kss-execute! (rc-reader directory) "DELETE FROM deletion_receipts")
     (rc-add-item! (rc-reader directory) +rc-other+)
     (let ((before (us-files directory)))
       (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects"))
         (is = 0 status)
         (is equal "0" (us-count lines "purge_planned"))
         (is equal before (us-files directory))))
     (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects" "--confirm"))
       (is = 0 status)
       (is equal "0" (us-count lines "purge_completed"))
       (is equal '() (first (pp-data (rc-reader directory))))))))

(define-test the-spine-build-refuses-the-command
  ;; the command is listed in every build
  (dolist (arguments '(("purge-unknown-subjects") ("purge-unknown-subjects" "--confirm")))
    (multiple-value-bind (status lines)
        (sc-run arguments (st-entries (list (format nil "KONBINI_SPINE_STORE_DATABASE_PATH=/nowhere/app.db")))
                :factory #'konbini.app.spine:make-spine-profile)
      (is = 1 status)
      (is = 1 (length lines) "~S" lines)
      (true (us-refused? lines "unknown_command")))))

(define-test the-locks-of-every-database-come-before-any-database-is-read
  ;; ADR 0005, "Operator command lock": also a disabled participant, and before Koseki's history is looked at.
  ;; WATCHED: the participants left unlocked; the disabled ones filtered out
  (rc-call
   (lambda (directory)
     (let ((taken '()))
       (multiple-value-bind (status)
           (us-run directory '("purge-unknown-subjects")
                   :more '(("application.service.fake-akaibu.enabled" . "false"))
                   :lock-function (lambda (path) (push path taken) path))
         (is = 0 status))
       (dolist (path (list (rc-koseki directory) (rc-archives directory) (rc-reader directory)))
         (true (member path taken :test #'string=) "~A" path)))
     (kss-execute! (rc-koseki directory) "DELETE FROM schema_migrations")
     (dolist (held (list (cons (rc-koseki directory) "koseki") (cons (rc-archives directory) "fake-akaibu")))
       (multiple-value-bind (status lines)
           (us-run directory '("purge-unknown-subjects" "--confirm")
                   :lock-function (lambda (path)
                                    (when (string= path (car held))
                                      (error 'database-lock-held :path path))
                                    path))
         (is = 1 status)
         (true (us-refused? lines "operator_lock_held") "~S" lines)
         (true (op-field? (first lines) "service" (format nil "\"~A\"" (cdr held)))))))))

(define-test a-database-of-the-accounts-that-is-not-current-is-refused-and-none-is-made
  ;; WATCHED: %REQUIRE-CURRENT! left out
  (call-with-spine-directory
   (lambda (directory)
     (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects" "--confirm"))
       (is = 1 status)
       (true (us-refused? lines "database_not_migrated") "~S" lines)
       (true (op-field? (first lines) "detail" "\"fresh\"")))
     (false (probe-file (rc-koseki directory)))
     (false (probe-file (rc-archives directory))))
   *rc-directory-name*))

(define-test a-participant-that-cannot-be-used-fails-the-command-by-name
  ;; ADR 0012, "Rules". WATCHED: a failed list taken for an empty one
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (kss-execute! (rc-reader directory) "DELETE FROM schema_migrations WHERE id = '0003-deletion-receipts'")
     (dolist (arguments '(("purge-unknown-subjects") ("purge-unknown-subjects" "--confirm")))
       (multiple-value-bind (status lines) (us-run directory arguments)
         (is = 1 status)
         (true (us-refused? lines "deletion_reconciliation_failed") "~S" lines)
         (true (op-field? (first lines) "participant" "\"reader\""))
         (true (op-field? (first lines) "detail" "\"database_not_migrated\""))))
     (is equal (list (list +rc-other+) '()) (pp-data (rc-archives directory)))
     (is equal '() (ks-rows (rc-koseki directory) "SELECT * FROM tombstones")))))

(define-test a-disabled-participant-is-counted-and-purged-as-any-other
  ;; ADR 0012: enabled or not. WATCHED: the participants filtered by the enablement
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (let ((off '(("application.service.fake-akaibu.enabled" . "false"))))
       (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects") :more off)
         (is = 0 status)
         (is = 3 (length lines))
         (true (op-field? (sv-line-with lines "unknown_subjects_counted") "participant" "\"archives\"")))
       (is = 0 (us-run directory '("purge-unknown-subjects" "--confirm") :more off))
       (is equal '() (first (pp-data (rc-archives directory))))))))

(define-test a-participant-not-in-the-build-is-not-opened-and-has-no-line
  ;; ADR 0012, AC 18. WATCHED: the connection of the command left open
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-reader directory) +rc-other+)
     (let ((before (us-files directory)))
       (multiple-value-bind (status lines)
           (sc-run '("purge-unknown-subjects" "--confirm")
                   (st-entries (append (mapcar (lambda (pair) (format nil "~A=~A" (car pair) (cdr pair)))
                                               (append (pt-environment
                                                        (remove "fake-reader.database.path" (rc-pairs directory)
                                                                :key #'car :test #'string=))
                                                       *ks-secrets*))))
                   :factory (us-profile :reader? nil))
         (is = 0 status)
         (is = 2 (length lines) "~S" lines)
         (false (search "reader" (format nil "~A" lines))))
       (is equal (list (list +rc-other+) '()) (pp-data (rc-reader directory)))
       (is = (length before) (length (us-files directory)))))))

(define-test a-participant-without-a-directory-has-no-line-and-none-is-made
  ;; "a participant whose directory does not exist has no lock and no data, as at a start".
  ;; WATCHED: the lock taken for a directory that takes none
  (rc-call
   (lambda (directory)
     (let ((nowhere (concatenate 'string directory "nowhere/")))
       (rc-add-item! (rc-archives directory) +rc-other+)
       (multiple-value-bind (status lines)
           (us-run directory '("purge-unknown-subjects" "--confirm")
                   :more (list (cons "fake-reader.database.path" (concatenate 'string nowhere "reader.db"))))
         (is = 0 status)
         (is = 2 (length lines) "~S" lines)
         (false (search "reader" (format nil "~A" lines))))
       (false (probe-file nowhere))))))

;;; Cut off

(define-test a-purge-that-fails-leaves-every-tombstone-and-the-next-run-finishes-and-says-so
  ;; the plan of WP38, 3.3, and case 1 of the skeleton's unsettled ones. WATCHED: a failed purge ignored; the
  ;; line of the recorded subjects omitted
  (rc-call
   (lambda (directory)
     (let* ((another "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c03")
            (broken (list t))
            (factory (us-profile
                      :purge (lambda (connection &rest keys)
                               (when (car broken)
                                 (error 'fk-error))
                               (apply #'konbini.service.fake-akaibu:purge-items! connection keys)))))
       (dolist (subject (list +rc-other+ another))
         (rc-add-item! (rc-reader directory) subject))
       (multiple-value-bind (status lines)
           (us-run directory '("purge-unknown-subjects" "--confirm") :factory factory)
         (is = 1 status)
         (is = 2 (length lines) "~S" lines)
         (is equal '((nil . 2)) (us-numbers lines "unknown_subjects_recorded"))
         (true (us-refused? (last lines) "deletion_reconciliation_failed") "~S" lines)
         (true (op-field? (car (last lines)) "participant" "\"reader\"")))
       (is = 2 (length (ks-rows (rc-koseki directory) "SELECT * FROM tombstones")))
       (is = 2 (length (first (pp-data (rc-reader directory)))))
       (setf (car broken) nil)
       ;; the data stands. They have tombstones, so none is unknown, and they have a line of their own
       (multiple-value-bind (status lines)
           (us-run directory '("purge-unknown-subjects") :factory factory)
         (is = 0 status)
         (is equal "0" (us-count lines "purge_planned") "~S" lines)
         (is equal '(("reader" . 2)) (us-numbers lines "recorded_subjects_counted")))
       (is = 2 (length (first (pp-data (rc-reader directory)))))
       ;; the pass of --confirm purges them
       (multiple-value-bind (status lines)
           (us-run directory '("purge-unknown-subjects" "--confirm") :factory factory)
         (is = 0 status)
         (is equal "0" (us-count lines "purge_completed") "~S" lines)
         (is equal '(("reader" . 2)) (us-numbers lines "recorded_subjects_purged")))
       (is equal '() (first (pp-data (rc-reader directory))))))))

(define-test a-tombstone-that-cannot-be-written-stops-before-any-purge
  ;; the plan of WP38, 3.3: "A failure after a tombstone is command_failed with the cause's reason".
  ;; WATCHED: the purges run one subject at a time behind its tombstone
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (rc-add-item! (rc-archives directory) "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c03")
     (let ((calls (list 0)))
       (multiple-value-bind (status lines)
           (us-run directory '("purge-unknown-subjects" "--confirm")
                   :factory (us-profile
                             :record (lambda (service connection &rest keys)
                                       (when (= 2 (incf (car calls)))
                                         (error 'konbini.lib.sqlite:database-busy))
                                       (apply #'konbini.service.koseki:record-tombstone!
                                              service connection keys))))
         (is = 1 status)
         (is = 2 (length lines) "~S" lines)
         (is equal '((nil . 1)) (us-numbers lines "unknown_subjects_recorded"))
         (true (us-refused? (last lines) "database_busy") "~S" lines)))
     (is = 2 (length (first (pp-data (rc-archives directory))))))))

(define-test a-subject-that-two-participants-hold-gets-one-tombstone-operation
  ;; "for each different subject of the LISTS". WATCHED: the subjects of the LISTS not deduplicated
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (rc-add-item! (rc-reader directory) +rc-other+)
     (let ((calls (list 0)))
       (multiple-value-bind (status lines)
           (us-run directory '("purge-unknown-subjects" "--confirm")
                   :factory (us-profile
                             :record (lambda (service connection &rest keys)
                                       (incf (car calls))
                                       (apply #'konbini.service.koseki:record-tombstone!
                                              service connection keys))))
         (is = 0 status)
         (is equal "1" (us-count lines "purge_completed") "~S" lines))
       (is = 1 (car calls))))))

(define-test a-subject-that-has-an-account-after-all-is-never-purged
  ;; no writer can make one while the locks are held; should Koseki answer it, nothing is purged.
  ;; WATCHED: :HAS-ACCOUNT purged
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (multiple-value-bind (status lines)
         (us-run directory '("purge-unknown-subjects" "--confirm")
                 :factory (us-profile :record (lambda (&rest arguments)
                                                (declare (ignore arguments))
                                                (values :has-account nil))))
       (is = 1 status)
       (true (us-refused? lines "deletion_reconciliation_failed") "~S" lines))
     (is equal (list +rc-other+) (first (pp-data (rc-archives directory)))))))

(define-test the-connection-of-the-command-is-closed-when-it-fails
  ;; WATCHED: the connection left open
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (let ((opened '())
           (closed '()))
       (sb-int:encapsulate 'konbini.lib.sqlite:open-connection! 'us-open
                           (lambda (next &rest arguments)
                             (let ((connection (apply next arguments)))
                               (push connection opened)
                               connection)))
       (sb-int:encapsulate 'konbini.lib.sqlite:close-connection! 'us-close
                           (lambda (next connection &rest arguments)
                             (push connection closed)
                             (apply next connection arguments)))
       (unwind-protect
            (is = 1 (us-run directory '("purge-unknown-subjects" "--confirm")
                            :factory (us-profile :record (lambda (&rest arguments)
                                                           (declare (ignore arguments))
                                                           (values :has-account nil)))))
         (sb-int:unencapsulate 'konbini.lib.sqlite:open-connection! 'us-open)
         (sb-int:unencapsulate 'konbini.lib.sqlite:close-connection! 'us-close))
       (true (consp opened))
       (is equal '() (set-difference opened closed))))))

(defun us-failing-purge (times condition &rest arguments)
  "A :DELETION-PURGE of the reader that purges TIMES times and then signals an error of CONDITION and ARGUMENTS."
  (let ((calls 0))
    (lambda (connection &rest keys)
      (when (< times (incf calls))
        (apply #'error condition arguments))
      (apply #'konbini.service.fake-akaibu:purge-items! connection keys))))

(defun us-codes (lines)
  "The value of \"event\" of each of LINES, in order."
  (mapcar (lambda (line)
            (konbini.lib.json:json-object-get
             (konbini.lib.json:parse-json (sb-ext:string-to-octets line :external-format :utf-8)) "event"))
          lines))

(define-test a-purge-that-is-cut-off-says-what-it-did-before-it-says-that-it-failed
  ;; No run changes something and reports nothing. The archives hold data of one unknown subject and the reader
  ;; of two; the reader's purge fails at once, or after it has purged the first of its own, by an error or by a
  ;; signal. WATCHED: the lines dropped on failure
  (dolist (row '((0 fk-error () 1 "command_failed" (("archives" . 1)))
                 (2 fk-error () 1 "command_failed" (("archives" . 1) ("reader" . 1)))
                 (2 konbini.app::command-interrupted (:signal-number 15) 143 "command_interrupted"
                  (("archives" . 1) ("reader" . 1)))))
    (destructuring-bind (times condition arguments expected-status last-code purged) row
      (rc-call
       (lambda (directory)
         (rc-add-item! (rc-archives directory) +rc-other+)
         (rc-add-item! (rc-reader directory) +rc-third+)
         (rc-add-item! (rc-reader directory) "0199d0c5-7a10-7c3e-9f10-2b8e6a4d3c04")
         (multiple-value-bind (status lines)
             (us-run directory '("purge-unknown-subjects" "--confirm")
                     :factory (us-profile :purge (apply #'us-failing-purge times condition arguments)))
           (is = expected-status status)
           (is equal (append (mapcar (constantly "unknown_subjects_purged") purged)
                             (list "unknown_subjects_recorded" last-code))
               (us-codes lines))
           (is equal purged (us-numbers lines "unknown_subjects_purged"))
           (is equal '((nil . 3)) (us-numbers lines "unknown_subjects_recorded"))))))))

(define-test a-pass-of-the-command-that-is-cut-off-says-what-it-repaired
  ;; the archives lack three purges and two deletions are unrecorded; the reader's first purge fails, in the
  ;; pass. WATCHED: the lines dropped on failure
  (rc-call
   (lambda (directory)
     (rc-disagree! directory)
     (multiple-value-bind (status lines)
         (us-run directory '("purge-unknown-subjects" "--confirm")
                 :factory (us-profile :purge (us-failing-purge 0 'fk-error)))
       (is = 1 status)
       (is equal '("recorded_subjects_purged" "unrecorded_deletions_recorded" "command_failed") (us-codes lines))
       (is equal '(("archives" . 3)) (us-numbers lines "recorded_subjects_purged"))
       (is equal '((nil . 2)) (us-numbers lines "unrecorded_deletions_recorded"))))))

(define-test a-malformed-record-of-the-accounts-refuses-the-command-before-any-write
  ;; a tombstone whose operation is no UUIDv7, planted; the archives have data of its subject and no receipt.
  ;; WATCHED: the accounts' lists checked after the purge
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-subject+)
     (rc-add-operation! directory +rc-subject+ "op-7" "completed" t)
     (flet ((participants ()
              (mapcar #'konbini.lib.sqlite:file-sha-256
                      (list (rc-archives directory) (rc-reader directory)))))
       (let ((files (participants))
             (rows (rc-everything directory)))
         (dolist (arguments '(("purge-unknown-subjects") ("purge-unknown-subjects" "--confirm")))
           (multiple-value-bind (status lines) (us-run directory arguments)
             (is = 1 status)
             (true (us-refused? lines "deletion_reconciliation_failed") "~S" lines)
             (true (op-field? (first lines) "detail" "\"record_invalid\""))
             (true (op-field? (first lines) "service" "\"koseki\""))
             (false (search "\"participant\"" (first lines)))
             (is equal files (participants))
             (is equal rows (rc-everything directory))))))
     (rc-mend-operation! directory +rc-subject+)
     (is = 0 (us-run directory '("purge-unknown-subjects" "--confirm")))
     (is equal '() (first (pp-data (rc-archives directory)))))))
