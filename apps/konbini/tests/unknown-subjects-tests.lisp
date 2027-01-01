;;;; konbini purge-unknown-subjects, and what restore says of a database with the accounts (WP38; ADR 0012,
;;;; "Limits after restoring Koseki"; ADR 0005, "Operator command lock"). The databases are those of
;;;; reconciliation-tests.lisp. The command beside a real `serve` is the built executable's. The helpers are
;;;; prefixed US-.

(in-package #:konbini.app.tests)

(defun us-run (directory arguments &rest keys)
  "SC-RUN of the command line ARGUMENTS for RC-PROFILE with its databases in DIRECTORY; KEYS go to it."
  (apply #'sc-run arguments
         (st-entries (append (mapcar (lambda (pair) (format nil "~A=~A" (car pair) (cdr pair)))
                                     (append (pt-environment (rc-pairs directory)) *ks-secrets*))))
         :factory #'rc-profile keys))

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

(define-test without-confirm-the-command-counts-and-changes-no-file
  ;; the owner's answer 9A; ADR 0012 AC 37. TO WATCH: the pass run first
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     ;; a pass would repair this one
     (rc-purge! (rc-reader directory) +rc-subject+)
     (let ((before (us-files directory)))
       (multiple-value-bind (status lines err) (us-run directory '("purge-unknown-subjects"))
         (is = 0 status)
         (is equal "" err)
         (is = 3 (length lines))
         (true (op-field? (sv-line-with lines "purge_planned") "subjects" "1")))
       (is equal before (us-files directory))))))

(define-test with-confirm-the-data-is-gone-and-a-second-run-finds-nothing
  ;; ADR 0012 AC 37, 40; ADR 0005 AC 21. TO WATCH: the purge run for the participants that hold data alone
  (rc-call
   (lambda (directory)
     (rc-add-item! (rc-archives directory) +rc-other+)
     (dolist (found '("1" "0"))
       (multiple-value-bind (status lines) (us-run directory '("purge-unknown-subjects" "--confirm"))
         (is = 0 status)
         (true (op-field? (sv-line-with lines "purge_completed") "subjects" found) "~S" lines)
         (false (search +rc-other+ (format nil "~A" lines)))))
     (let ((operation (second (first (ks-rows (rc-koseki directory)
                                              "SELECT subject, operation FROM tombstones")))))
       (dolist (path (list (rc-archives directory) (rc-reader directory)))
         (is equal (list '() (list (cons +rc-other+ operation))) (pp-data path)))))))

(define-test a-held-lock-of-any-participant-refuses-the-command-and-names-the-service
  ;; ADR 0005: "names the service whose database is locked"; ADR 0012 AC 37. TO WATCH: the locks taken one
  ;; after the other as the databases are opened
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
  ;; question 2 of the plan of WP38, its recommended option A; the owner has not answered it. WATCHED: a
  ;; subject that two participants hold counted twice; 1 answered when somebody was found
  (flet ((report (lists confirmed?)
           (let* ((output (make-string-output-stream))
                  (status (konbini.app::report-unknown-subjects!
                           (konbini.app::%make-sink
                            (konbini.lib.logging:make-stream-writer output) :info)
                           lists confirmed?)))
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
    (is equal '(0 "\"event\":\"purge_planned\",\"confirmed\":false,\"subjects\":0") (report '() nil))))

(define-test a-profile-without-the-accounts-has-nobody-to-ask
  ;; the command is the application's, so every build lists it
  (multiple-value-bind (status lines)
      (sc-run '("purge-unknown-subjects" "--confirm") (st-entries '())
              :factory (lambda () (make-profile :id :none :services '())))
    (is = 1 status)
    (true (us-refused? lines "unknown_command"))
    (false (op-field? (first lines) "service" ""))))

(define-test a-restore-of-the-accounts-says-that-later-deletions-are-to-be-repeated
  ;; ADR 0005, restore, case 2; ADR 0012, "Limits after restoring Koseki". WATCHED: said of every service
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
                      (let ((line (sv-line-with lines "deletions_to_repeat")))
                        (when line
                          (true (op-field? line "level" "\"warn\""))
                          (true (op-field? line "service" "\"koseki\""))
                          (true (op-field? line "instruction"
                                           "\"Repeat every deletion made since this backup was taken.\"")))
                        (list (and (sv-line-with lines "restore_completed") t) (and line t))))))
             (is equal '(nil nil) (codes) "~A" service)
             (is equal (list t told?) (codes "--confirm") "~A" service))))))))
