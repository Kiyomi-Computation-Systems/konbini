(in-package #:konbini.app.tests)

;;;; The effective-config command (ADR 0009, "Secret handling and inspection"
;;;; and the acceptance criterion "Effective configuration includes every
;;;; declaration and redacts secret, sensitive, and credentialed-URL values
;;;; and references"). The built executable's case is in
;;;; scripts/tests/runtime-test.sh: no key of the spine profile is a secret, so
;;;; the secret reference is shown here.

(defparameter *ec-payload* "EC_PAYLOAD_8d1f"
  "The name of the variable that holds the secret.")
(defparameter *ec-secret* "ec-resolved-secret-77aa")
(defparameter *ec-sensitive* "ec-sensitive-value-3c")
(defparameter *ec-url* "https://user:ec-url-password@host/path")

(defun ec-declaration (key owner type &rest arguments)
  (apply #'konbini.lib.config:make-declaration key
         :owner owner :type type
         :applicable? (lambda (activation) (konbini.app::service-enabled? activation owner))
         arguments))

(defun ec-profile ()
  "The store, a service \"vault\" with a secret, a sensitive and a public key,
and a disabled service \"attic\" with one key, which therefore does not apply."
  (flet ((never (&rest keys)
           (declare (ignore keys))
           (error "effective-config constructs no service")))
    (make-profile
     :id :spine
     :services
     (list (first (profile-services (op-profile)))
           (make-service-spec
            :id :vault :default-enabled? t :constructor #'never
            :declarations
            (list (ec-declaration "vault.test.token" "vault" :secret-reference)
                  (ec-declaration "vault.test.note" "vault" :string
                                  :sensitivity :sensitive :default "none")
                  (ec-declaration "vault.test.url" "vault" :string :default "none")))
           (make-service-spec
            :id :attic :default-enabled? nil :constructor #'never
            :declarations
            (list (ec-declaration "attic.test.depth" "attic" '(:integer 0 9) :default 3)))))))

(defun ec-entries (&rest more)
  (append (list (format nil "~A=~A" *ec-payload* *ec-secret*)
                (format nil "KONBINI_VAULT_TEST_TOKEN=env:~A" *ec-payload*)
                (format nil "KONBINI_VAULT_TEST_NOTE=~A" *ec-sensitive*)
                (format nil "KONBINI_VAULT_TEST_URL=~A" *ec-url*)
                "KONBINI_SPINE_STORE_DATABASE_PATH=/nonexistent/ec/app.db"
                "KONBINI_APPLICATION_PUBLIC_ORIGIN=https://konbini.example")
          more))

(defun ec-run (entries &key (profile (ec-profile)))
  "The status of effective-config for ENTRIES, the lines written and the whole
text."
  (let* ((output (make-string-output-stream))
         (status (konbini.app:run-effective-config!
                  profile :environment (lambda () entries) :output output))
         (text (get-output-stream-string output)))
    (values status (sv-lines text) text)))

(defun ec-fields (line)
  "The fields of the event LINE as a list: key, owner, applicable, origin and
value."
  (let ((object (konbini.lib.json:parse-json
                 (sb-ext:string-to-octets line :external-format :utf-8))))
    (mapcar (lambda (name) (values (konbini.lib.json:json-object-get object name)))
            '("key" "owner" "applicable" "origin" "value"))))

(define-test effective-config-the-library-report-holds-no-secret
  "Shown first: what KONBINI.LIB.CONFIG:EFFECTIVE-CONFIG-REPORT puts in a row."
  (let* ((entries (ec-entries))
         (configuration
           (st-assemble-profile-configuration
            (ec-profile)
            :reader (make-environment-reader (lambda () entries))
            :resolver (make-secret-resolver (lambda () entries))))
         (rows (konbini.lib.config:effective-config-report configuration))
         (values (mapcar #'konbini.lib.config:report-row-value rows)))
    (is string= *ec-secret*
        (konbini.lib.config:reveal-secret
         (konbini.lib.config:config-value configuration "vault.test.token")))
    (dolist (row rows)
      (when (member (konbini.lib.config:report-row-key row)
                    '("vault.test.token" "vault.test.note" "vault.test.url") :test #'string=)
        (is string= "<redacted>" (konbini.lib.config:report-row-value row))))
    (dolist (hidden (list *ec-payload* *ec-secret* *ec-sensitive* "ec-url-password"))
      (false (find hidden values :test (lambda (hidden value) (search hidden value)))
             hidden))))

(define-test effective-config-is-one-event-for-each-declaration-sorted-by-key
  (multiple-value-bind (status lines text) (ec-run (ec-entries))
    (is = 0 status)
    (true (every #'sv-json-line? lines))
    (true (every (lambda (line) (search "\"event\":\"configuration_key\"" line)) lines))
    (false (find #\Tab text))
    (let* ((rows (mapcar #'ec-fields lines))
           (keys (mapcar #'first rows))
           (declared (mapcar #'konbini.lib.config:report-row-key
                             (konbini.lib.config:effective-config-report
                              (st-assemble-profile-configuration
                               (ec-profile)
                               :reader (make-environment-reader (lambda () (ec-entries)))
                               :resolver (make-secret-resolver (lambda () (ec-entries))))))))
      (is equal (sort (copy-list declared) #'string<) keys)
      (flet ((row (key) (rest (find key rows :key #'first :test #'string=))))
        (is equal '("vault" :true "environment" "<redacted>") (row "vault.test.token"))
        (is equal '("vault" :true "environment" "<redacted>") (row "vault.test.note"))
        (is equal '("vault" :true "environment" "<redacted>") (row "vault.test.url"))
        (is equal '("attic" :false "none" "") (row "attic.test.depth"))
        (is equal '("application" :true "default" "5000") (row "application.listener.port"))
        (is equal '("spine-store" :true "environment" "/nonexistent/ec/app.db")
            (row "spine-store.database.path"))))
    (dolist (hidden (list *ec-payload* *ec-secret* *ec-sensitive* "ec-url-password" "env:"))
      (false (search hidden text) hidden))))

(define-test effective-config-a-refused-configuration-names-keys-and-no-value
  (dolist (entry (list "KONBINI_APPLICATION_LISTENER_PORT=ec-bad-value"
                       (format nil "KONBINI_APPLICATION_LISTENER_PORT=env:~A" *ec-payload*)
                       "KONBINI_EC_UNKNOWN=ec-bad-value"))
    (multiple-value-bind (status lines text) (ec-run (ec-entries entry))
      (is = 1 status entry)
      (true (sv-line-with lines "configuration_invalid") entry)
      (true (sv-line-with lines "configuration_problem") entry)
      (false (sv-line-with lines "configuration_key") entry)
      (dolist (hidden (list "ec-bad-value" *ec-payload* *ec-secret* *ec-sensitive*
                            "ec-url-password"))
        (false (search hidden text) "~A: ~A" entry hidden))))
  ;; a reference that cannot be resolved
  (multiple-value-bind (status lines text) (ec-run (rest (ec-entries)))
    (declare (ignore lines))
    (is = 1 status)
    (true (search "unresolvable-secret" text))
    (false (search *ec-payload* text))))

(define-test effective-config-touches-no-database-and-takes-no-lock
  (with-op-directory (directory)
    (let ((path (op-database directory)))
      (is = 0 (ec-run (ec-entries) :profile (ec-profile)))
      (is = 0 (ec-run (list* (format nil "KONBINI_SPINE_STORE_DATABASE_PATH=~A" path)
                             (remove-if (lambda (entry) (search "DATABASE_PATH" entry))
                                        (ec-entries)))))
      (is equal '() (directory (concatenate 'string directory "live/*.*"))))))

(define-test effective-config-a-sensitive-key-at-its-default-is-redacted
  (multiple-value-bind (status lines)
      (ec-run (remove-if (lambda (entry) (search "VAULT_TEST_NOTE" entry)) (ec-entries)))
    (is = 0 status)
    (is equal '("vault.test.note" "vault" :true "default" "<redacted>")
        (find "vault.test.note" (mapcar #'ec-fields lines) :key #'first :test #'string=))))

(define-test effective-config-prints-its-rows-whatever-the-log-level
  (multiple-value-bind (status lines)
      (ec-run (ec-entries "KONBINI_APPLICATION_LOG_LEVEL=error"))
    (is = 0 status)
    (is = (length (nth-value 1 (ec-run (ec-entries)))) (length lines))
    (true (plusp (length lines)))))

(define-test effective-config-shows-the-transport-keys-in-clear
  (multiple-value-bind (status lines)
      (ec-run (ec-entries "KONBINI_APPLICATION_PROXY_TRUSTED_ADDRESSES=10.0.0.0/8, ::1"
                          "KONBINI_APPLICATION_TRANSPORT_ALLOW_INSECURE=true"))
    (is eql 0 status)
    (let ((rows (mapcar #'ec-fields (remove-if-not (lambda (line) (search "\"key\":" line))
                                                   lines))))
      (flet ((row (key)
               (rest (find key rows :key #'first :test #'equal))))
        (is equal '("application" :true "environment" "10.0.0.0/8, ::1")
            (row "application.proxy.trusted-addresses"))
        (is equal '("application" :true "environment" "true")
            (row "application.transport.allow-insecure"))))))
