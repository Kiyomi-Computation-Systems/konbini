(in-package #:konbini.app.tests)

;;;; Koseki in a profile that the tests build (Phase 3 plan, WP22 to WP24), until WP27 puts it into
;;;; `full`. Beside it stands VAULT, the approach plan's "small protected test service": it holds
;;;; nothing and answers who called. The tests are here and not in services/koseki/, since a service
;;;; may use nothing of the application (`make check-boundaries`). Helpers are prefixed KS-.

(defparameter *ks-password* "canary~~~password~~~"
  "The password of every account of these tests: no answer and no line may hold it.")

(defparameter *ks-secrets*
  (list (cons "KS_SESSION_KEY" (make-string 64 :initial-element #\a))
        (cons "KS_TOKEN_KEY" (make-string 64 :initial-element #\b))
        (cons "KS_BLOCKLIST" "canary~~~blocklisted~~~")
        (cons "KS_PASSWORD" *ks-password*))
  "What the references of the configuration and of the command line resolve to.")

(defun ks-pairs (directory)
  "The configuration of Koseki with its database in DIRECTORY, (KEY . TEXT)."
  (list (cons "koseki.database.path" (concatenate 'string directory "koseki.db"))
        (cons "koseki.session-verifier-key-ref" "env:KS_SESSION_KEY")
        (cons "koseki.session-verifier-key-label" "s1")
        (cons "koseki.token-verifier-key-ref" "env:KS_TOKEN_KEY")
        (cons "koseki.token-verifier-key-label" "t1")
        (cons "koseki.password-blocklist-ref" "env:KS_BLOCKLIST")))

;;; The profile

(defun ks-caller (context request input)
  "VAULT's handler: the subject and the permissions it was given."
  (declare (ignore request input))
  (list 200 '() (konbini.lib.json:json-object-from-alist
                 (list (cons "subject_id" (context-subject-id context))
                       (cons "admin" (if (konbini.lib.identity:context-has-permission?
                                          context :admin)
                                         :true
                                         :false))))))

(defun ks-cookie (context request input)
  "VAULT's public handler that sets the session cookie, as a sign-in does."
  (declare (ignore context request input))
  (list 200 (list :set-cookie (konbini.service.koseki.http:session-cookie "abc_-9" 300))
        (konbini.lib.json:json-object-from-alist '())))

(defun ks-vault-operations ()
  (list (bd-operation "caller" :get "/caller" :kind :normal :capability "vault"
                                              :authentication :required
                                              :stages (list :handler #'ks-caller))
        (bd-operation "mark" :post "/mark" :kind :normal :capability "vault"
                                           :authentication :required
                                           :stages (list :handler #'ks-caller))
        (bd-operation "cookie" :get "/cookie" :kind :normal :capability "vault"
                                              :stages (list :handler #'ks-cookie))))

(defun ks-profile ()
  "Koseki, as WP27 will compose it, and VAULT."
  (make-profile
   :id :koseki-test
   :services
   (list (make-service-spec
          :id :koseki :required? t :database? t
          :migration-registry #'konbini.service.koseki:koseki-registry
          :constructor #'konbini.service.koseki:make-koseki-service
          :authenticator #'konbini.service.koseki.http:koseki-authenticator
          :declarations (konbini.service.koseki:koseki-declarations "koseki")
          :rules (konbini.service.koseki:koseki-rules "koseki")
          :capabilities
          (list (make-capability-spec
                 :id :accounts :default-mount "/api/v1/accounts"
                 :manifest #'konbini.service.koseki.http:koseki-manifest
                 :fragment #'konbini.service.koseki.http:koseki-fragment
                 :administration
                 (make-administration-group
                  :manifest #'konbini.service.koseki.http:koseki-administration-manifest
                  :fragment #'konbini.service.koseki.http:koseki-administration-fragment)))
          :commands
          (list (make-operator-command
                 :id :create-admin
                 :options (list (make-command-option :id :login-name :placeholder "NAME"
                                                     :required? t)
                                (make-command-option :id :password-ref :placeholder "REFERENCE"
                                                     :required? t :secret? t)
                                (make-command-option :id :display-name :placeholder "TEXT"))
                 :description "create an administrator; REFERENCE is env:NAME or file:/absolute/path"
                 :writes? t
                 :function #'konbini.service.koseki:create-admin!)))
         (make-service-spec
          :id :vault :depends-on '(:koseki) :constructor #'sw-make-vault
          :capabilities (list (make-test-capability
                               :id :vault :default-mount "/api/v1/vault"
                               :manifest (lambda () (list :operations (ks-vault-operations)))))))))

;;; An application, and the command line

(defvar *ks-directory-name* (spine-directory-name)
  "The one directory of KS-CALL-WITH-APPLICATION, empty at each call.")

(defun ks-call-with-application (function &optional pairs authenticator)
  "Call FUNCTION with a started application of KS-PROFILE on a real listener, its port, the reader
of its events and the path of Koseki's migrated database. The start makes one real hash.
AUTHENTICATOR takes the place of Koseki's own: ST-AUTHENTICATE, whose tokens need no row.
One call at a time: they have one directory in turn."
  (call-with-spine-directory
   (lambda (directory)
     (let ((path (ctf-migrate! directory "koseki" (konbini.service.koseki:koseki-registry))))
       (multiple-value-bind (on-event events) (bz-events-recorder)
         (ct-call-with-served-application
          (ks-profile)
          (lambda (port)
            (let ((variables (mapcar (lambda (pair)
                                       (cons (konbini.lib.config:environment-name (car pair))
                                             (cdr pair)))
                                     (append (st-allowing-insecure pairs) (ks-pairs directory)
                                             (list (cons "application.listener.port"
                                                         (princ-to-string port)))))))
              (st-assemble-profile-configuration
               (ks-profile)
               :reader (lambda () variables)
               :resolver (lambda (reference &rest options)
                           (declare (ignore options))
                           (cdr (assoc (konbini.lib.config:secret-reference-payload reference)
                                       *ks-secrets* :test #'string=))))))
          (lambda (application port) (funcall function application port events path))
          :on-event on-event :authenticator authenticator))))
   *ks-directory-name*))

(defun ks-run (directory &rest arguments)
  "SC-RUN of the command line ARGUMENTS with Koseki's database in DIRECTORY."
  (sc-run arguments
          (st-entries (append (mapcar (lambda (pair)
                                        (format nil "~A=~A"
                                                (konbini.lib.config:environment-name (car pair))
                                                (cdr pair)))
                                      (ks-pairs directory))
                              (mapcar (lambda (secret)
                                        (format nil "~A=~A" (car secret) (cdr secret)))
                                      *ks-secrets*)))
          :factory #'ks-profile))

;;; Rows, by the tests' own SQL

(alexandria:define-constant +ks-subject+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c01" :test #'string=)
(alexandria:define-constant +ks-session+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05" :test #'string=)
(alexandria:define-constant +ks-nobody+ "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1cff" :test #'string=
  :documentation "An identifier that no row of these tests has.")

(defun ks-rows (path statement)
  "Every row of STATEMENT on the database at PATH."
  (let ((connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect (konbini.lib.sqlite:query-rows connection statement)
      (konbini.lib.sqlite:close-connection! connection))))

(defun ks-add-session! (application path)
  "Put an account and one session of it, issued now, into the database at PATH, and return the
session's credential."
  (let ((credential (konbini.service.koseki:make-credential
                     :session +ks-session+
                     (make-array 32 :element-type '(unsigned-byte 8) :initial-element 9)))
        (now (funcall (konbini.app::application-runtime-wall-clock application)))
        (connection (konbini.lib.sqlite:open-connection! path :worker)))
    (unwind-protect
         (multiple-value-bind (verifier generation)
             (konbini.service.koseki:make-verifier
              (konbini.service.koseki:koseki-verifier-keys (spine-service application "koseki"))
              credential)
           (konbini.lib.sqlite:execute!
            connection "INSERT INTO accounts VALUES (?, 'hana', 'Hana', 'active', 1, 1, 1)"
            +ks-subject+)
           (konbini.lib.sqlite:execute!
            connection
            "INSERT INTO sessions (id, subject, verifier, generation, issued_at_ms, last_used_at_ms) VALUES (?, ?, ?, ?, ?, ?)"
            +ks-session+ +ks-subject+ verifier generation now now))
      (konbini.lib.sqlite:close-connection! connection))
    credential))

(defun ks-cookie-header (credential)
  (cons "Cookie" (concatenate 'string "__Host-konbini_session="
                              (konbini.service.koseki:credential-text credential))))

;;; Requests of a signed-in client and of a token, for the operations on sessions and accounts

(defun ks-request (port method target &key headers body (media-type "application/json"))
  "The status, the headers and the text of the body of one request. BODY is a string or NIL, of
MEDIA-TYPE."
  (hc-parse-response
   (hc-exchange port
                (ct-request-text method target
                                 (if body (cons (cons "Content-Type" media-type) headers) headers)
                                 body)
                :timeout 30)))

(defun ks-session-headers (port login-name &optional (password *ks-password*))
  "Sign LOGIN-NAME in over HTTP and return the headers that its requests carry: the cookie, the
X-CSRF-Token of the session and the Origin."
  (multiple-value-bind (status headers body)
      (ks-request port :post "/api/v1/accounts/sessions"
                  :body (format nil "{\"login_name\":\"~A\",\"password\":\"~A\"}" login-name password))
    (is eql 201 status)
    (let ((cookie (cdr (assoc "set-cookie" headers :test #'string=)))
          (session (konbini.lib.json:parse-json
                    (sb-ext:string-to-octets body :external-format :utf-8))))
      (list (cons "Cookie" (subseq cookie 0 (position #\; cookie)))
            (cons "X-CSRF-Token" (konbini.lib.json:json-object-get session "csrf_token"))
            (ct-origin)))))

(defun ks-token-headers (subject &key admin?)
  "The headers of an API token of SUBJECT, for an application whose authenticator is ST-AUTHENTICATE.
Koseki's own takes the token of KS-ADD-API-TOKEN!. A session of that authenticator (ST-COOKIE) has
no private value, so its operations on the current session are not reached this way."
  (list (cons "Authorization" (st-bearer subject :admin? admin?))))

(defun ks-ledger-findings (recorder operation-pointers)
  "What RECORDER's ledger lacks or has too much of for the operations at OPERATION-POINTERS, such as
\"/paths/~1api~1v1~1accounts~1me/get\": a documented status, media type or code that no request was
answered with, and the other way round."
  (remove-if-not (lambda (finding)
                   (some (lambda (pointer) (alexandria:starts-with-subseq pointer (second finding)))
                         operation-pointers))
                 (ct-findings-text (konbini.lib.openapi:ledger-findings
                                    (ct-recorder-document recorder)
                                    (ct-recorder-observations recorder)))))

;;; Tokens and keys, for the tests of WP28 to WP30

(defun ks-add-api-token! (application path &key (subject +ks-subject+) (id +ks-session+) (octet 7)
                                             (permissions '()) expires-at revoked-at)
  "Put an API token of SUBJECT, issued now, into the database at PATH, with the grant PERMISSIONS,
texts as they are stored, and return the headers of a request that presents it to Koseki's own
authenticator."
  (let ((credential (konbini.service.koseki:make-credential
                     :api-token id
                     (make-array 32 :element-type '(unsigned-byte 8) :initial-element octet)))
        (now (funcall (konbini.app::application-runtime-wall-clock application))))
    (multiple-value-bind (verifier generation)
        (konbini.service.koseki:make-verifier
         (konbini.service.koseki:koseki-verifier-keys (spine-service application "koseki"))
         credential)
      (kss-execute! path
                    "INSERT INTO api_tokens (id, subject, verifier, generation, issued_at_ms, expires_at_ms, revoked_at_ms) VALUES (?, ?, ?, ?, ?, ?, ?)"
                    id subject verifier generation now expires-at revoked-at))
    (dolist (permission permissions)
      (kss-execute! path "INSERT INTO api_token_permissions (token, permission) VALUES (?, ?)"
                    id permission))
    (ks-bearer-headers (konbini.service.koseki:credential-text credential))))

(defun ks-bearer-headers (text)
  "The headers of a request that presents TEXT, the member token of a 201."
  (list (cons "Authorization" (concatenate 'string "Bearer " text))))

(defun ks-keyed (key headers)
  "HEADERS with the Idempotency-Key KEY."
  (cons (cons "Idempotency-Key" key) headers))

(defun ks-database-holds? (path text)
  "True when the database at PATH or its write-ahead log holds the octets of TEXT, which is ASCII."
  (let ((octets (sb-ext:string-to-octets text :external-format :utf-8)))
    (flet ((holds? (file)
             (and (probe-file file)
                  (with-open-file (stream file :element-type '(unsigned-byte 8))
                    (let ((read (make-array (file-length stream) :element-type '(unsigned-byte 8))))
                      (read-sequence read stream)
                      (search octets read))))))
      (and (or (holds? path) (holds? (concatenate 'string path "-wal"))) t))))
