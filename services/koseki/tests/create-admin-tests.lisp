(in-package #:konbini.service.koseki.tests)

;;;; The command create-admin as the application calls it (WP22). Helpers are prefixed
;;;; CREATE-ADMIN-.

(defun create-admin-run (path recorder &rest options)
  "The values of CREATE-ADMIN! in a service on PATH that is constructed and not started."
  (call-with-opening
   #'open-and-fake
   (lambda ()
     (with-connection (connection path)
       (apply #'create-admin! (service-of (slice-for path) :log-event (recorder-function recorder))
              connection options)))))

(define-test create-admin-for-a-login-name-already-held-writes-nothing
  ;; The starting test of WP22. WATCHED: look for the claim after the insert
  (with-database (path)
    (let ((recorder (make-log-recorder)))
      (flet ((create! (login-name)
               (multiple-value-list
                (create-admin-run path recorder :login-name login-name
                                                :password-ref (secret *store-password*)))))
        (is equal '(:done) (create! "Hana"))
        (is equal '("admin_created") (mapcar #'event-code (recorded-events recorder)))
        (with-connection (connection path :verifier)
          (let ((before (accounts-in-database connection)))
            (is equal '(("hana" "hana" ("admin") :active))
                (mapcar (lambda (account)
                          (list (getf account :login-name) (getf account :display-name)
                                (getf account :permissions) (getf account :state)))
                        before))
            (is equal '(:refused "login_name_conflict") (create! "HANA"))
            (is equal before (accounts-in-database connection))
            (is = 1 (length (store-audit-rows connection)))))))))

;;; One run, with everything that could be asked of it afterwards

(defstruct (create-admin-end (:conc-name create-admin-end-) (:copier nil))
  "How a run ended: VALUES, or the CONDITION it signalled; its log's RECORDER; the FAKE that hashed;
and the PASSWORDS it made."
  (values '() :read-only t)
  (condition nil :read-only t)
  (recorder nil :read-only t)
  (fake nil :read-only t)
  (passwords '() :read-only t))

(defun create-admin-end-of (path &key (login-name "hana") (password *store-password*) display-name
                                   (make-fake (lambda (connection)
                                                (declare (ignore connection))
                                                (make-fake-argon2))))
  "The CREATE-ADMIN-END of a run on the database at PATH. MAKE-FAKE makes the FAKE-ARGON2, of the
connection of the run."
  (let ((recorder (make-log-recorder))
        (passwords '()))
    (sb-int:encapsulate 'make-password 'create-admin-made
                        (lambda (function text)
                          (let ((password (funcall function text)))
                            (push password passwords)
                            password)))
    (unwind-protect
         (with-connection (connection path)
           (let ((fake (funcall make-fake connection)))
             (flet ((end (&rest more)
                      (apply #'make-create-admin-end :recorder recorder :fake fake
                                                     :passwords passwords more)))
               (handler-case
                   (call-with-opening
                    (lambda (open) (declare (ignore open)) (fake-argon2-value fake))
                    (lambda ()
                      (multiple-value-list
                       (create-admin! (service-of (slice-for path)
                                                  :log-event (recorder-function recorder))
                                      connection :login-name login-name
                                      :password-ref (secret password)
                                      :display-name display-name))))
                 (:no-error (values) (end :values values))
                 (error (condition) (end :condition condition))))))
      (sb-int:unencapsulate 'make-password 'create-admin-made))))

(defun create-admin-rows (path)
  "ACCOUNT-STORE-ROWS of the database at PATH."
  (with-connection (connection path :verifier) (account-store-rows connection)))

(define-test create-admin-writes-one-account-its-hash-and-one-event-without-an-actor
  ;; ADR 0014, "First administrator", 5; ADR 0012: the actor "is absent when no account acted: an
  ;; operator command such as create-admin". WATCHED: the actor written; the password stored
  (with-database (path)
    (let* ((end (create-admin-end-of path :login-name "HaNa"))
           (fields (event-fields (first (recorded-events (create-admin-end-recorder end))))))
      (is equal '(:done) (create-admin-end-values end))
      (destructuring-bind (accounts permissions passwords sessions events) (create-admin-rows path)
        (let ((subject (first (first accounts)))
              (phc (second (first passwords))))
          (true (uuidv7? subject))
          (is equal (list (list subject "hana" "hana" "active" 1 +store-now+ +store-now+))
              accounts)
          (is equal (list (list subject "admin")) permissions)
          (is equal (list (list subject phc 1)) passwords)
          (is equal '() sessions)
          (is equal '(:hash) (fake-argon2-calls (create-admin-end-fake end)))
          ;; what the hasher made, and nothing else
          (true (nth-value 1 (gethash phc (fake-argon2-hashes (create-admin-end-fake end)))))
          (is eq :current (phc-standing phc))
          (is = 1 (length events))
          (is equal (list "account_provisioned" "succeeded" subject nil nil nil +store-now+)
              (rest (first events)))
          (true (uuidv7? (first (first events))))
          (false (equal subject (first (first events))))
          ;; "prints the new subject-id"
          (is equal (list (cons "subject_id" subject)) fields)
          (is equal '(("admin_created" :info))
              (mapcar (lambda (event) (list (event-code event) (event-level event)))
                      (recorded-events (create-admin-end-recorder end)))))))))

(define-test a-display-name-that-is-given-is-kept-as-it-was-written
  (with-database (path)
    (create-admin-end-of path :display-name "Hana Sato")
    (is equal '("hana" "Hana Sato") (subseq (first (first (create-admin-rows path))) 1 3))))

(define-test every-refusal-of-create-admin-has-its-word-and-writes-nothing
  ;; ADR 0014, AC 2. WATCHED: the policy asked after the write; two of the words exchanged
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection :subject +store-other-subject+ :login-name "ren"))
    (let ((before (create-admin-rows path)))
      (dolist (row (list '("login_name_invalid" 0 :login-name "ha na")
                         '("login_name_invalid" 0 :login-name "")
                         (list "login_name_invalid" 0
                               :login-name (make-string 65 :initial-element #\a))
                         '("display_name_invalid" 0 :display-name "")
                         (list "display_name_invalid" 0 :display-name (format nil "Hana~%Sato"))
                         '("password_too_short" 0 :password "fourteen chars")
                         (list "password_too_long" 0
                               :password (make-string 257 :initial-element #\x))
                         (list "password_blocked" 0 :password *blocklist-line*)
                         (list "password_blocked" 0 :password (string-upcase *blocklist-line*))
                         '("login_name_conflict" 1 :login-name "Ren")
                         ;; the first that holds
                         '("login_name_invalid" 0 :login-name "ha na" :display-name ""
                           :password "short")
                         '("display_name_invalid" 0 :login-name "ren" :display-name ""
                           :password "short")
                         '("password_too_short" 0 :login-name "ren" :password "short")))
        (destructuring-bind (reason hashes &rest options) row
          (let ((end (apply #'create-admin-end-of path options)))
            (is equal (list :refused reason) (create-admin-end-values end) "~A" reason)
            (is = hashes (length (fake-argon2-calls (create-admin-end-fake end))) "~A" reason)
            (is equal '() (recorded-events (create-admin-end-recorder end)) "~A" reason)
            (is equal before (create-admin-rows path) "~A" reason)))))))

(define-test the-longest-and-the-shortest-password-are-taken
  (dolist (length '(15 256))
    (with-database (path)
      (is equal '(:done) (create-admin-end-values
                          (create-admin-end-of path :password (make-string length
                                                                           :initial-element #\x)))
          "~D" length))))

(define-test create-admin-hashes-before-its-transaction-opens
  ;; WATCHED: the hash made inside the transaction
  (with-database (path)
    (let ((open? '()))
      (create-admin-end-of
       path :make-fake (lambda (connection)
                         (make-fake-argon2
                          :before (lambda (call)
                                    (declare (ignore call))
                                    (push (konbini.lib.sqlite:connection-in-transaction?
                                           connection)
                                          open?)))))
      (is equal '(nil) open?))))

(defun create-admin-failing-end (path)
  "The end of a run whose hash fails as an allocation does."
  (create-admin-end-of path :make-fake (lambda (connection)
                                         (declare (ignore connection))
                                         (make-fake-argon2 :code -22))))

(defun create-admin-interrupted-end (path)
  "The end of a run that fails between the account and its event."
  (account-store-call-at-failpoint (lambda () (create-admin-end-of path))))

(define-test the-password-is-wiped-however-create-admin-ends
  ;; WATCHED: WIPE-PASSWORD! called on :DONE alone
  (with-database (path)
    (let ((empty (create-admin-rows path)))
      (dolist (row (list (list 'argon2-failed #'create-admin-failing-end)
                         (list 'operation-aborted #'create-admin-interrupted-end)
                         (list :refused (lambda (path)
                                          (create-admin-end-of path :password "short")))
                         (list :done #'create-admin-end-of)
                         ;; the name is taken now
                         (list :refused #'create-admin-end-of)))
        (destructuring-bind (expected run) row
          (when (eq :done expected)
            (is equal empty (create-admin-rows path) "a failure wrote something"))
          (let ((end (funcall run path)))
            (is eq expected (if (create-admin-end-condition end)
                                (type-of (create-admin-end-condition end))
                                (first (create-admin-end-values end))))
            (is = 1 (length (create-admin-end-passwords end)) "~A" expected)
            (dolist (password (create-admin-end-passwords end))
              (true (redaction-wiped? (lambda ()
                                        (password-problem password (make-blocklist ""))))
                    "~A" expected))
            (is eq (eq :done expected)
                (and (recorded-events (create-admin-end-recorder end)) t))))))))

(define-test nothing-of-create-admin-holds-the-password-the-hash-or-the-login-name
  ;; WATCHED: the password planted in the event; the login name in the event
  (with-database (path)
    ;; a connection that stays open keeps the write-ahead log
    (with-connection (keeper path)
      (is = 0 (query-value keeper "SELECT count(*) FROM accounts"))
      (let ((search (make-canary-search (koseki-canaries))))
        ;; the last one is refused, since the name is taken
        (dolist (run (list #'create-admin-failing-end #'create-admin-interrupted-end
                           #'create-admin-end-of #'create-admin-end-of))
          (let* ((end (funcall run path))
                 (condition (create-admin-end-condition end))
                 (hashes (alexandria:hash-table-keys
                          (fake-argon2-hashes (create-admin-end-fake end))))
                 (unshown (make-canary-search (list* (make-canary "login-name" "hana")
                                                     (mapcar (lambda (phc) (make-canary "phc" phc))
                                                             hashes)))))
            (dolist (search (list search unshown))
              (is equal '() (search-log search (create-admin-end-recorder end)))
              (is equal '()
                  (search-content search "values" (prin1-to-string (create-admin-end-values end))))
              (when condition
                (is equal '() (search-condition search condition))))))
        (is = 1 (length (first (create-admin-rows path))))
        (true (store-log-held? path))
        (is equal '() (search-database search path))
        ;; an audit event holds neither: the login name stands in ACCOUNTS alone
        (with-connection (connection path :verifier)
          (is equal '() (search-content (make-canary-search (list (make-canary "login-name" "hana")))
                                        "audit events"
                                        (prin1-to-string (store-audit-rows connection)))))))))

(define-test create-admin-shows-no-argument-in-the-wrong-place
  ;; the password itself where its handle belongs is the likely mistake
  (with-database (path)
    (with-connection (connection path)
      (let ((service (service-of (slice-for path)))
            (good (secret *store-password*)))
        (call-with-opening
         #'open-and-fake
         (lambda ()
           (redaction-each
             (create-admin! m connection :login-name "hana" :password-ref good)
             (create-admin! service m :login-name "hana" :password-ref good)
             (create-admin! service connection :login-name w :password-ref good)
             (create-admin! service connection :login-name "hana" :password-ref m)
             (create-admin! service connection :login-name "hana" :password-ref good
                                               :display-name w)))))
      (is equal '(0 0 0 0 0) (mapcar #'length (account-store-rows connection))))))

(define-test the-names-are-stored-normalized-not-as-they-were-typed
  ;; the owner's rule: after NFC. WATCHED: the typed form stored
  (let ((typed (format nil "rene~C" (code-char #x301)))
        (composed (format nil "ren~C" (code-char #xE9))))
    (with-database (path)
      (create-admin-end-of path :login-name "hana" :display-name typed)
      (is equal (list "hana" composed) (subseq (first (first (create-admin-rows path))) 1 3)))
    ;; with no display name it is the login name, normalized
    (with-database (path)
      (create-admin-end-of path :login-name (string-upcase typed))
      (is equal (list composed composed) (subseq (first (first (create-admin-rows path))) 1 3)))))
