(in-package #:konbini.app.tests)

;;;; The last sweep of the canary search (Phase 3 plan, WP39): one whole life of a `full` application, with
;;;; the real Koseki and the archives as its participant, and then a search of everything that it showed or
;;;; kept. leak-support.lisp takes it down and searches it. The helpers are prefixed LKW-.

;;; The secrets and the person. Each value stands nowhere else.

(defparameter *lkw-passwords*
  '(:admin "canary~~~administrator~~~" :wrong "canary~~~wrong~password~~~"
    :listed "canary~~~listed~password~~~" :first "canary~~~first~password~~~"
    :second "canary~~~second~password~~~" :changed "canary~~~changed~password~~~"
    :malformed-key "canary~~~malformed~key~~~")
  "Every password that is typed, right or not, and a key that is none.")

(defun lkw-password (name) (getf *lkw-passwords* name))

(defun lkw-key (name)
  "A verifier key as the configuration gives it, 64 digits."
  (sb-ext:octets-to-string (hex-text (sha-256 (utf-8 name)) nil) :external-format :ascii))

(defparameter *lkw-secrets*
  (list (cons "KS_SESSION_KEY" (lkw-key "session")) (cons "KS_TOKEN_KEY" (lkw-key "token"))
        (cons "KS_CURSOR_KEY" (lkw-key "cursor")) (cons "KS_OTHER_KEY" (lkw-key "other"))
        (cons "KS_BLOCKLIST" (lkw-password :listed)) (cons "KS_PASSWORD" (lkw-password :admin)))
  "What the references of the configuration and of the command line resolve to.")

(defparameter *lkw-names*
  '(:login "canary-person" :display "Canary Person" :login-2 "canary-renamed" :display-2 "Canary Renamed")
  "The names of the person who is deleted in the end, before and after they are changed.")

(defun lkw-name (name) (getf *lkw-names* name))

(defun lkw-given-canaries ()
  "The canaries of what the life is given: every password, and each key as its text and as its octets."
  (append
   (mapcar (lambda (entry) (make-canary (format nil "password ~(~A~)" (car entry)) (cdr entry) :ends? t))
           (alexandria:plist-alist *lkw-passwords*))
   (mappend (lambda (name)
              (list (make-canary (format nil "~A key" name) (lkw-key name))
                    (make-canary (format nil "~A key, its octets" name) (sha-256 (utf-8 name)))))
            '("session" "token" "cursor" "other"))))

(defun lkw-name-canaries ()
  (mapcar (lambda (entry) (make-canary (format nil "the person's ~(~A~)" (car entry)) (cdr entry)))
          (alexandria:plist-alist *lkw-names*)))

;;; The operations, from the record's own list (accounts-document-tests.lisp)

(defun lkw-filled (path)
  "PATH with the identifier of nobody for each parameter."
  (format nil "~{~A~^/~}"
          (mapcar (lambda (segment) (if (search "{" segment) +ks-nobody+ segment))
                  (uiop:split-string path :separator "/"))))

;; a setup token as one is written, which nobody issued
(alexandria:define-constant +lkw-unknown-token+
    (format nil "konbini_setup_~A_~A" +ks-nobody+ (make-string 43 :initial-element #\A))
  :test #'string=)

(defun lkw-body (name)
  "A body that the document allows for the operation NAME, or NIL when it has none."
  (let ((body (assoc name
                     (list (cons "createSession"
                                 (format nil "{\"login_name\":\"ada\",\"password\":\"~A\"}" (lkw-password :wrong)))
                           (cons "changePassword"
                                 (format nil "{\"current_password\":\"~A\",\"new_password\":\"~A\"}"
                                         (lkw-password :wrong) (lkw-password :second)))
                           (cons "deleteOwnAccount" (ksx-body (lkw-password :wrong)))
                           (cons "redeemPasswordSetup" (ksu-redemption-body +lkw-unknown-token+ (lkw-password :second)))
                           (cons "createApiToken" "{\"permissions\":[]}")
                           (cons "createSubject" (ksc-body "nobody"))
                           (cons "updateOwnAccount" "{}") (cons "updateSubject" "{}")
                           (cons "replaceSubjectState" *ksd-disabled*))
                     :test #'string=)))
    (cdr body)))

(defstruct (lkw-request (:copier nil))
  (method :get :read-only t) (target "" :read-only t) (name "" :read-only t) (public? nil :read-only t)
  (headers '() :read-only t) (body nil :read-only t))

(defun lkw-requests (session)
  "One LKW-REQUEST for each operation of ADR 0014, good but for an identifier of nobody, a stale entity tag or
a wrong password, with the headers SESSION of an administrator."
  (flet ((request (prefix row public?)
           (destructuring-bind (method path name &rest more) row
             (declare (ignore more))
             (let ((body (lkw-body name)))
               (make-lkw-request
                :method method :target (concatenate 'string prefix (lkw-filled path)) :name name
                :public? public? :body body
                :headers (append (and body
                                      (list (cons "Content-Type"
                                                  (if (eq :patch method) +ksa-patch+ "application/json"))))
                                 (and (member name '("updateOwnAccount" "updateSubject" "replaceSubjectState")
                                              :test #'string=)
                                      (list (cons "If-Match" "\"stale\"")))
                                 (and (not public?) session)))))))
    (append (mapcar (lambda (row) (request "/api/v1/accounts" row (eq :none (fourth row)))) *kdo-operations*)
            (mapcar (lambda (row) (request "/api/v1/admin/accounts" row nil))
                    *kdo-administration-operations*))))

(defun lkw-ask! (port expected method target &key headers body)
  "Send one request, whose status is to be EXPECTED. The headers and the body of its answer."
  (multiple-value-bind (status answered text)
      (hc-parse-response (hc-exchange port (ct-request-text method target headers body) :timeout 30))
    (is eql expected status "~A ~A" method target)
    (values answered text)))

(defun lkw-send! (port expected request &key (target (lkw-request-target request))
                                          (headers (lkw-request-headers request))
                                          (body (lkw-request-body request)))
  (lkw-ask! port expected (lkw-request-method request) target :headers headers :body body))

(defun lkw-without (name headers) (remove name headers :key #'car :test #'string=))

;;; The life, in its parts. Each takes the DIRECTORY of the two databases.

(defun lkw-run! (witness directory status &rest arguments)
  "Run the command line ARGUMENTS of the full profile, which is to end with STATUS."
  (multiple-value-bind (ended lines err)
      (sc-run arguments (sc-entries directory "KONBINI_APPLICATION_CURSOR_KEY_REF=env:KS_CURSOR_KEY"))
    (is eql status ended "~A" (first arguments))
    (true (plusp (+ (length lines) (length err))) "~A says nothing" (first arguments))
    (lks-output! witness (first arguments) lines err)
    lines))

(defun lkw-show-configuration! (witness directory status)
  "Run `effective-config`, which is to end with STATUS. Its lines."
  (let* ((output (make-string-output-stream))
         (errors (make-string-output-stream))
         (ended (sc-catching-errors
                 errors
                 (lambda ()
                   (run-effective-config!
                    (konbini.app.full:make-full-profile)
                    :environment (lambda ()
                                   (sc-entries directory
                                               "KONBINI_APPLICATION_CURSOR_KEY_REF=env:KS_CURSOR_KEY"
                                               "KONBINI_APPLICATION_PUBLIC_ORIGIN=https://konbini.example"))
                    :output output))))
         (lines (sv-lines output)))
    (is eql status ended)
    (true (consp lines))
    (lks-output! witness "effective-config" lines (get-output-stream-string errors))
    lines))

(defun lkw-start (witness hasher directory pairs function)
  "Call FUNCTION with an application started on the databases in DIRECTORY, and its port; then stop it."
  (ctf-call-with-application directory
                             (append pairs '(("application.cursor-key-ref" . "env:KS_CURSOR_KEY")))
                             function
                             :authenticator nil :hasher hasher :on-event (lks-event-function witness)))

(defun lkw-await! (path statement expected)
  "Wait until STATEMENT gives the rows EXPECTED. The bound is for a worker that never gets there."
  (true (pp-with-database
         path
         (lambda (connection)
           (serapeum:nlet again ((tries 2400))
             (cond ((equal expected (konbini.lib.sqlite:query-rows connection statement)) t)
                   ((zerop tries) nil)
                   (t (sleep 0.025)
                      (again (1- tries)))))))
        "~A" statement))

(defun lkw-failing (path table function)
  "Call FUNCTION while the database refuses every new row of TABLE."
  (kss-execute! path (format nil "CREATE TRIGGER stuck BEFORE INSERT ON ~A BEGIN SELECT RAISE(ABORT, 'no'); END"
                             table))
  (unwind-protect (funcall function)
    (kss-execute! path "DROP TRIGGER stuck")))

(defun lkw-sign-in! (port name password)
  "The headers of a new session of the account NAME."
  (ks-session-headers port name (lkw-password password)))

(defun lkw-json (headers) (append (ct-post-headers) headers))

(defun lkw-person! (port ada path)
  "An administrator, whose headers are ADA, makes an account; the person sets a password, signs in, changes
it, and uses sessions and tokens. The subject of the person, and the headers of their session."
  (let* ((subject (ksi-member
                   (nth-value 1 (lkw-ask! port 201 :post +ksc-subjects+ :headers (ks-keyed "make" (lkw-json ada))
                                                   :body (ksc-body (lkw-name :login)
                                                                   :display-name (lkw-name :display))))
                   "id"))
         (setups (concatenate 'string (ksa-subject subject) "/password-setups")))
    (flet ((redeem! (status text password)
             (lkw-ask! port status :post +ksu-redemption+
                       :headers (ct-post-headers) :body (ksu-redemption-body text (lkw-password password))))
           (setup! (&optional (headers ada))
             (ksi-member (nth-value 1 (lkw-ask! port 201 :post setups :headers headers)) "token"))
           (change! (status headers current new)
             (lkw-ask! port status :put +ksp-target+
                       :headers (lkw-json headers)
                       :body (format nil "{\"current_password\":\"~A\",\"new_password\":\"~A\"}"
                                     (lkw-password current) (lkw-password new)))))
      ;; the same key again, and the key for another account
      (lkw-ask! port 201 :post +ksc-subjects+ :headers (ks-keyed "make" (lkw-json ada))
                                              :body (ksc-body (lkw-name :login) :display-name (lkw-name :display)))
      (lkw-ask! port 409 :post +ksc-subjects+ :headers (ks-keyed "make" (lkw-json ada))
                                              :body (ksc-body "another"))
      (lkw-failing path "password_setup_tokens" (lambda () (lkw-ask! port 500 :post setups :headers ada)))
      (let ((text (setup! (ks-keyed "setup" ada))))
        (lkw-ask! port 409 :post setups :headers (ks-keyed "setup" ada))
        (redeem! 422 text :listed)
        (lkw-failing path "password_credentials" (lambda () (redeem! 500 text :first)))
        (redeem! 204 text :first)
        (redeem! 401 text :first))
      (lkw-failing path "sessions" (lambda () (ks-sign-in port (lkw-name :login) (lkw-password :first))))
      (lkw-ask! port 401 :post +kso-sessions+ :headers (ct-post-headers)
                :body (format nil "{\"login_name\":\"~A\",\"password\":\"~A\"}" (lkw-name :login)
                              (lkw-password :wrong)))
      ;; a name that no account has, and a password typed where the name belongs
      (ks-sign-in port (lkw-password :wrong) (lkw-password :first))
      (let ((first (lkw-sign-in! port (lkw-name :login) :first)))
        (lkw-ask! port 201 :post +dj-items+ :headers (lkw-json first) :body "{\"title\":\"a\"}")
        (lkw-ask! port 201 :post "/api/v1/archives/saved-items"
                  :headers (ks-keyed "item" (lkw-json first)) :body "{\"title\":\"b\"}")
        (change! 403 first :wrong :second)
        (change! 422 first :first :listed)
        (change! 204 first :first :second))
      (let ((headers (lkw-sign-in! port (lkw-name :login) :second))
            (other (lkw-sign-in! port (lkw-name :login) :second)))
        (lkw-ask! port 200 :get +kso-sessions+ :headers headers)
        (lkw-ask! port 200 :get +kso-current+ :headers headers)
        (lkw-ask! port 404 :delete (kso-target +ks-nobody+) :headers headers)
        (lkw-ask! port 204 :delete (kso-target (kso-id-of port other)) :headers headers)
        ;; the session that was signed out, and no request shows it
        (lkw-ask! port 401 :get +kso-current+ :headers other)
        (let* ((rotated (lkw-ask! port 201 :post +kso-rotation+ :headers headers))
               (body (nth-value 1 (lkw-ask! port 200 :get +kso-current+
                                            :headers (list (cons "Cookie"
                                                                 (let ((cookie (ksi-header rotated "set-cookie")))
                                                                   (subseq cookie 0 (position #\; cookie))))))))
               (cookie (ksi-header rotated "set-cookie")))
          (setf headers (list (cons "Cookie" (subseq cookie 0 (position #\; cookie)))
                              (cons "X-CSRF-Token" (ksi-member body "csrf_token")) (ct-origin))))
        ;; the account itself
        (let* ((tag (ksi-header (lkw-ask! port 200 :get +ksa-me+ :headers headers) "etag"))
               (patch (list* (cons "Content-Type" +ksa-patch+) (cons "If-Match" tag) headers)))
          (lkw-ask! port 304 :get +ksa-me+ :headers (cons (cons "If-None-Match" tag) headers))
          (lkw-ask! port 200 :patch +ksa-me+ :headers patch
                                             :body (format nil "{\"display_name\":\"~A\"}" (lkw-name :display-2))))
        ;; the tokens
        (lkw-failing path "api_tokens"
                     (lambda ()
                       (lkw-ask! port 500 :post +kst-tokens+ :headers (lkw-json headers)
                                                             :body "{\"permissions\":[]}")))
        (flet ((create! (status)
                 (nth-value 1 (lkw-ask! port status :post +kst-tokens+
                                        :headers (ks-keyed "token" (lkw-json headers))
                                        :body "{\"permissions\":[]}"))))
          (let* ((made (create! 201))
                 (id (ksi-member made "id")))
            (create! 409)
            (lkw-ask! port 200 :get +ksa-me+ :headers (ks-bearer-headers (ksi-member made "token")))
            (lkw-ask! port 200 :get (kst-target id) :headers headers)
            (let ((rotated (nth-value 1 (lkw-ask! port 201 :post (kst-target id "/rotation") :headers headers))))
              ;; the one that it replaced, and a request that has both
              (lkw-ask! port 401 :get +ksa-me+ :headers (ks-bearer-headers (ksi-member made "token")))
              (lkw-ask! port 409 :post (kst-target id "/rotation") :headers headers)
              (lkw-ask! port 204 :delete (kst-target (ksi-member rotated "id")) :headers headers))
            (lkw-ask! port 200 :get +kst-tokens+ :headers headers)
            (create! 409)
            ;; one that is good when the person is deleted
            (lkw-ask! port 201 :post +kst-tokens+ :headers (lkw-json headers) :body "{\"permissions\":[]}")))
        (values subject headers)))))

(defun lkw-administration! (port ada person)
  "What an administrator does to the account PERSON and to their own."
  (let* ((subject (ksa-subject person))
         (own (ksa-subject (ksi-member (nth-value 1 (lkw-ask! port 200 :get +ksa-me+ :headers ada)) "id"))))
    (labels ((tag (target) (ksi-header (lkw-ask! port 200 :get target :headers ada) "etag"))
             (patch! (status target body)
               (lkw-ask! port status :patch target :body body
                         :headers (list* (cons "Content-Type" +ksa-patch+) (cons "If-Match" (tag target)) ada)))
             (state! (status target body)
               (lkw-ask! port status :put (concatenate 'string target "/state") :body body
                         :headers (cons (cons "If-Match" (tag target)) (lkw-json ada))))
             (below (&rest parts) (apply #'concatenate 'string subject parts))
             (member-of (target index name)
               (konbini.lib.json:json-object-get
                (aref (ksi-member (nth-value 1 (lkw-ask! port 200 :get target :headers ada)) "items") index)
                name)))
      (lkw-ask! port 200 :get +ksa-subjects+ :headers ada)
      ;; a page with a cursor, which the cursor key signs
      (let ((page (ksi-member (nth-value 1 (lkw-ask! port 200 :get (concatenate 'string +ksa-subjects+ "?limit=1")
                                                     :headers ada))
                              "page")))
        (true (stringp (konbini.lib.json:json-object-get page "next_cursor"))))
      (lkw-ask! port 304 :get subject :headers (cons (cons "If-None-Match" (tag subject)) ada))
      (patch! 200 subject (format nil "{\"login_name\":\"~A\"}" (lkw-name :login-2)))
      (patch! 409 subject "{\"login_name\":\"ada\"}")
      ;; before the account is disabled, which ends them all
      (lkw-ask! port 204 :delete (below "/sessions/" (member-of (below "/sessions") 0 "id")) :headers ada)
      (lkw-ask! port 204 :delete (below "/api-tokens/" (member-of (below "/api-tokens") 0 "id")) :headers ada)
      (state! 200 subject *ksd-disabled*)
      (lkw-ask! port 409 :post (below "/password-setups") :headers ada)
      (state! 200 subject *ksd-active*)
      (state! 409 own *ksd-disabled*)
      (lkw-ask! port 200 :get +kse-events+ :headers ada)
      (lkw-ask! port 201 :post +kst-tokens+ :headers (lkw-json ada) :body "{\"permissions\":[\"admin\"]}")
      (lkw-ask! port 409 :post (concatenate 'string own "/deletion") :headers ada)
      (lkw-ask! port 409 :post +ksx-own+ :headers (lkw-json ada) :body (ksx-body (lkw-password :admin))))))

(defun lkw-refused! (application port requests)
  "What is refused of every one of REQUESTS before its handler runs, and what its handler says to nobody's
identifier, a stale entity tag and a wrong credential."
  (flet ((has? (request &rest names) (member (lkw-request-name request) names :test #'string=)))
    (dolist (request requests)
      (let* ((target (lkw-request-target request))
             (headers (lkw-request-headers request))
             (plain (lkw-without "Content-Type" headers)))
        (flet ((with (name value) (cons (cons name value) headers)))
          (lkw-send! port 400 request :target (concatenate 'string target "?a=%zz"))
          (lkw-send! port 406 request :headers (with "Accept" "text/html"))
          (lkw-send! port 413 request :headers (with "Content-Length" "99999999") :body nil)
          (lkw-send! port 422 request :target (concatenate 'string target "?colour=red"))
          ;; last, so that the server has read the credential when it refuses
          (lkw-send! port 431 request :headers (append headers (list (ct-large-header))))
          (lkw-send! port 500 request :headers (with +ct-server-status-header+ "1"))
          (when (lkw-request-body request)
            (lkw-send! port 415 request :headers (cons (cons "Content-Type" "text/plain") plain) :body "hello"))
          (unless (lkw-request-public? request)
            (lkw-send! port 401 request :headers (lkw-without "Cookie" headers)))
          (cond ((has? request "updateOwnAccount")
                 (lkw-send! port 412 request)
                 (lkw-send! port 428 request :headers (lkw-without "If-Match" headers)))
                ((has? request "updateSubject" "replaceSubjectState")
                 (lkw-send! port 404 request)
                 (lkw-send! port 428 request :headers (lkw-without "If-Match" headers)))
                ((search +ks-nobody+ target)
                 (lkw-send! port 404 request))
                ((lkw-request-public? request)
                 (lkw-send! port 401 request))))
        (konbini.lib.sqlite:with-pooled-connection
            (connection (konbini.service.koseki:koseki-pool (spine-service application "koseki")))
          (true connection)
          (konbini.service.koseki:with-hash-slot
              (slot (konbini.service.koseki:koseki-password-hasher (spine-service application "koseki")))
            (true slot)
            (lkw-send! port 503 request)))))))

(defun lkw-stale! (port requests own)
  "The 412 of the two operations on an account that is there, OWN."
  (dolist (request requests)
    (when (member (lkw-request-name request) '("updateSubject" "replaceSubjectState") :test #'string=)
      (lkw-send! port 412 request
                 :target (let* ((target (lkw-request-target request))
                                (start (search +ks-nobody+ target)))
                           (concatenate 'string (subseq target 0 start) own
                                        (subseq target (+ start (length +ks-nobody+)))))))))

(defun lkw-limited! (port requests session)
  "The 429 of every one of REQUESTS: the window of the session is full, and that of the client's failures."
  (kso-at-one-instant
   (lambda ()
     (kso-spend-window! port session)
     (dolist (request requests)
       (if (lkw-request-public? request)
           (true (serapeum:nlet next ((sent 0))
                   (cond ((eql 429 (hc-parse-response
                                    (hc-exchange port (ct-request-text (lkw-request-method request)
                                                                       (lkw-request-target request)
                                                                       (lkw-request-headers request)
                                                                       (lkw-request-body request))
                                                 :timeout 30)))
                          t)
                         ((< sent 20) (next (1+ sent)))))
                 "~A" (lkw-request-name request))
           (lkw-send! port 429 request))))))

(defun lkw-deletion! (port ada person path archives)
  "The person, whose headers are PERSON, asks for the end of their account, which the archives refuse until an
administrator resumes it. Then the administrator ends another account."
  (kss-execute! archives "CREATE TRIGGER stuck BEFORE DELETE ON items BEGIN SELECT RAISE(ABORT, 'no'); END")
  (lkw-ask! port 403 :post +ksx-own+ :headers (lkw-json person) :body (ksx-body (lkw-password :wrong)))
  (let ((id (ksi-member (nth-value 1 (lkw-ask! port 202 :post +ksx-own+ :headers (lkw-json person)
                                                        :body (ksx-body (lkw-password :second))))
                        "operation_id")))
    (lkw-await! path "SELECT state FROM deletion_operations" '(("blocked")))
    ;; the person comes in no more, by the session or by the password
    (lkw-ask! port 401 :get +ksa-me+ :headers person)
    (is eql 401 (ks-sign-in port (lkw-name :login-2) (lkw-password :second)))
    (lkw-ask! port 200 :get +ksx-operations+ :headers ada)
    (lkw-ask! port 200 :get (ksx-operation id) :headers ada)
    (kss-execute! archives "DROP TRIGGER stuck")
    (lkw-ask! port 202 :post (ksx-resumption-of id) :headers (ks-keyed "again" ada))
    (lkw-await! path "SELECT state FROM deletion_operations" '(("completed")))
    (lkw-ask! port 409 :post (ksx-resumption-of id) :headers ada))
  (let ((other (ksi-member (nth-value 1 (lkw-ask! port 201 :post +ksc-subjects+ :headers (lkw-json ada)
                                                                                :body (ksc-body "other")))
                           "id")))
    (lkw-ask! port 202 :post (ksx-deletion-of other) :headers ada))
  (lkw-await! path "SELECT DISTINCT state FROM deletion_operations" '(("completed")))
  (lkw-ask! port 200 :get +kse-events+ :headers ada))

(defun lkw-refused-start! (witness hasher directory)
  "A start that lacks a key which a live session needs. No port opens."
  (ctf-call-hashing
   hasher
   (lambda ()
     (let* ((port (hc-free-port))
            (profile (konbini.app.full:make-full-profile))
            (variables (mapcar (lambda (pair)
                                 (cons (konbini.lib.config:environment-name (car pair)) (cdr pair)))
                               (append (list (cons "application.listener.port" (princ-to-string port))
                                             (cons "koseki.session-verifier-key-ref" "env:KS_OTHER_KEY")
                                             (cons "koseki.session-verifier-key-label" "s9")
                                             (cons "fake-akaibu.database.path"
                                                   (concatenate 'string directory "akaibu.db")))
                                       (st-allowing-insecure '())
                                       (remove "koseki.session" (ks-pairs directory)
                                               :test (lambda (prefix key)
                                                       (alexandria:starts-with-subseq prefix key))
                                               :key #'car))))
            (application (make-application
                          profile
                          (st-assemble-profile-configuration profile :reader (lambda () variables)
                                                                     :resolver #'ctf-secret)
                          :listen-function (ct-listen-function)
                          :on-event (lks-event-function witness))))
       (false (eq :running (start-application! application)))
       (true (ls-refused? port))
       (stop-application! application)))))

(defun lkw-live! (witness directory)
  "The whole life. Four values: the document that the application served; the subject of the person; whether
a name stood in an answer of the application's own list of names of the surface; and the rows of the tables
before the deletion."
  (let* ((hasher (make-ksi-hasher))
         (koseki (concatenate 'string directory "koseki.db"))
         (archives (concatenate 'string directory "akaibu.db"))
         (backups (concatenate 'string directory "backups/"))
         (small (remove "application.rate-limit.requests-per-minute" *kso-pairs* :key #'car :test #'string=))
         (document nil) (surface nil) (ada nil) (subject nil) (person nil) (requests '()))
    (flet ((run! (&rest arguments) (apply #'lkw-run! witness directory 0 arguments))
           (start (pairs function) (lkw-start witness hasher directory pairs function))
           (quiet (function) (ks-call-without-maintenance function))
           (backup (name) (concatenate 'string backups name)))
      (ensure-directories-exist backups)
      (run! "migrate" "koseki")
      (run! "migrate" "fake-akaibu")
      (ctf-call-hashing hasher (lambda ()
                                 (run! "create-admin" "--login-name" "ada" "--password-ref" "env:KS_PASSWORD")
                                 ;; there is one
                                 (lkw-run! witness directory 1 "create-admin" "--login-name" "ada"
                                           "--password-ref" "env:KS_PASSWORD")))
      ;; the accounts at work
      (start '()
             (lambda (application port)
               (setf document (ct-document port)
                     surface (sw-surface-leaks application port)
                     ada (lkw-sign-in! port "ada" :admin))
               (lkw-ask! port 200 :get "/health")
               (lkw-ask! port 200 :get "/health/ready")
               (multiple-value-setq (subject person) (lkw-person! port ada koseki))
               (lkw-administration! port ada subject)
               ;; the administrator's hand ended the one; another
               (setf person (lkw-sign-in! port (lkw-name :login-2) :second))
               (lks-copy! witness directory "serving")))
      (lks-copy! witness directory "stopped")
      (run! "verify-db" "koseki")
      (run! "audit")
      (run! "backup" "koseki" (backup "koseki.db"))
      (run! "backup" "fake-akaibu" (backup "akaibu.db"))
      (push (cons "backups" backups) (lks-witness-copies witness))
      ;; the refusals, each start with what it needs
      (setf requests (lkw-requests ada))
      (quiet (lambda ()
               (start small (lambda (application port)
                              (lkw-refused! application port requests)
                              (lkw-stale! port requests subject)
                              (dolist (request requests)
                                (when (search "/admin/" (lkw-request-target request))
                                  (lkw-send! port 403 request
                                             :headers (append (remove-if (lambda (header) (member header ada))
                                                                         (lkw-request-headers request))
                                                              person))))))
               (start (cons '("koseki.auth.max-failures-per-client" . "10") *kso-pairs*)
                      (lambda (application port)
                        (declare (ignore application))
                        (lkw-limited! port requests ada)))
               (start '(("application.transport.allow-insecure" . "false"))
                      (lambda (application port)
                        (declare (ignore application))
                        (dolist (request requests) (lkw-send! port 403 request))))))
      ;; the deletion
      (start '(("koseki.deletion.max-attempts" . "1"))
             (lambda (application port)
               (declare (ignore application))
               (lkw-deletion! port ada person koseki archives)))
      (lks-copy! witness directory "deleted")
      ;; Koseki put back from before it: the start deletes the account again
      (run! "restore" "koseki" (backup "koseki.db") "--backup" (backup "before-koseki.db") "--confirm")
      (is equal '((1)) (ks-rows koseki (format nil "SELECT count(*) FROM accounts WHERE subject = '~A'" subject)))
      (start '() (lambda (application port)
                   (declare (ignore application))
                   (lkw-await! koseki "SELECT count(*) FROM tombstones" '((2)))
                   (lkw-ask! port 200 :get +kse-events+ :headers ada)))
      (lks-copy! witness directory "reconciled")
      ;; the archives put back, where now somebody has data whom nobody knows
      (run! "restore" "fake-akaibu" (backup "akaibu.db") "--backup" (backup "before-akaibu.db") "--confirm")
      (rc-add-item! archives +ks-nobody+)
      (run! "purge-unknown-subjects")
      (run! "purge-unknown-subjects" "--confirm")
      (start '() (lambda (application port)
                   (declare (ignore application))
                   (lkw-ask! port 200 :get "/health/ready")))
      (run! "audit")
      (lkw-show-configuration! witness directory 0)
      (let ((*ks-secrets* (cons (cons "KS_TOKEN_KEY" (lkw-password :malformed-key))
                                (remove "KS_TOKEN_KEY" *ks-secrets* :key #'car :test #'string=))))
        (true (sv-line-with (lkw-show-configuration! witness directory 1) "configuration_invalid")))
      (lkw-refused-start! witness hasher directory)
      ;; the directory itself last, with whatever file the life has left in it
      (push (cons "itself" directory) (lks-witness-copies witness)))
    (values document subject surface)))

;;; What was seen, and what was not

(defun lkw-documented (document)
  "(OPERATION STATUS) of each status that DOCUMENT has for each operation of the accounts."
  (mappend (lambda (path)
             (mappend (lambda (entry)
                        (let ((id (oa-at (cdr entry) "operationId")))
                          (and id (alexandria:starts-with-subseq "accounts." id)
                               (mapcar (lambda (response) (list id (parse-integer (car response))))
                                       (kdo-members (oa-at (cdr entry) "responses"))))))
                      (remove "parameters" (kdo-members (cdr path)) :key #'car :test #'string=)))
           (kdo-members (oa-at document "paths"))))

(defparameter *lkw-stored-places*
  '("database koseki.db table api_tokens column verifier"
    "database koseki.db table password_credentials column phc"
    "database koseki.db table password_setup_tokens column verifier"
    "database koseki.db table sessions column verifier")
  "Where a stored verifier and a password hash stand, and nowhere else.")

(defparameter *lkw-name-places*
  '("database koseki.db table accounts column display_name"
    "database koseki.db table accounts column login_name"
    "database koseki.db table idempotency_records column body")
  "Where the names of an account stand while there is one: the last is the stored answer of its creation.")

(defparameter *lkw-naming-operations*
  '("accounts.createSubject" "accounts.getOwnAccount" "accounts.getSubject" "accounts.listSubjects"
    "accounts.replaceSubjectState" "accounts.updateOwnAccount" "accounts.updateSubject")
  "The operations whose answers represent an account, so that a body of theirs with 200 or 201 has its names.")

(defun lkw-column-places (findings)
  "The places of FINDINGS that are a column."
  (remove-if-not (lambda (place) (alexandria:starts-with-subseq "database" place)) (lks-places findings)))

(defmacro with-lkw-life ((witness document subject surface) &body body)
  "BODY once the whole life has been lived, with what it showed in WITNESS."
  (alexandria:with-gensyms (directory)
    `(let ((*ks-secrets* *lkw-secrets*)
           (*ks-password* (lkw-password :admin)))
       (call-with-spine-directory
        (lambda (,directory)
          (let ((,witness (make-lks-witness)))
            (multiple-value-bind (,document ,subject ,surface)
                (lks-witnessing ,witness (lambda () (lkw-live! ,witness ,directory)))
              (lks-read-exchanges! ,witness ,document)
              ,@body)))))))

(define-test the-whole-life-of-the-accounts-shows-no-secret-and-no-name
  ;; ADR 0004 AC 7: "Raw passwords, sessions, API tokens, verifier keys, legacy ciphertext, and imported
  ;; upstream tokens do not appear in persistence, logs, conditions, metrics, health output, configuration
  ;; inspection, or API responses after creation." ADR 0012 AC 9: "Raw credential secrets are returned once
  ;; and absent from persistence, idempotency state, logs, audit, conditions, metrics, and inspection."
  ;; ADR 0014 AC 56: "No administration response contains a password, PHC string, raw bearer, verifier, or
  ;; setup-token value other than the one issued by that response."
  ;; WATCHED, each planted alone: the raw session value, a typed password, a setup token, a verifier key and
  ;; the MD5 of a token in one log line; a login name in one; a refused cookie in a header and in the body of
  ;; a 401; a new token in a later answer; a token in the report of a condition; the password in what
  ;; create-admin says; a token, and a verifier, in the column label; a token in the log of the database alone
  ;; and in a file beside it; the name of a deleted person in another's row; the scan without the 401 answers;
  ;; koseki in a header and in the document; a request that reaches the evaluator of schemas
  (with-lkw-life (witness document subject surface)
    (let* ((exchanges (lks-witness-exchanges witness))
           (copies (reverse (lks-witness-copies witness)))
           (directories (mapcar #'cdr copies))
           (given (append (lkw-given-canaries) (lks-issued-canaries exchanges)))
           (secrets (lks-search-for given exchanges))
           (stored (make-canary-search (lks-stored-canaries directories)))
           (names (make-canary-search (lkw-name-canaries))))
      (flet ((copy (label) (cdr (assoc label copies :test #'string=))))
        ;; no secret in an answer but the one that it issues, of whatever status
        (multiple-value-bind (findings searched) (lks-answer-findings secrets exchanges)
          (is equal '() findings)
          (is = (length exchanges) (length searched))
          ;; and each status that the document has for each operation was read, the 401 among them
          (let ((documented (lkw-documented document)))
            (true (< 300 (length documented)))
            (is equal '() (set-difference documented searched :test #'equal))
            (is = 30 (count 401 documented :key #'second)))
          ;; a name of an account in the answers that represent one, and in no other
          (let ((named (mapcan (lambda (exchange)
                                 (and (lks-answer-findings names (list exchange))
                                      (list exchange)))
                               exchanges)))
            (is equal *lkw-naming-operations*
                (sort (remove-duplicates (mapcar #'lks-exchange-operation named) :test #'equal) #'string<))
            (is equal '() (set-difference (mapcar #'lks-exchange-status named) '(200 201)))
            (is equal '()
                (lks-answer-findings names
                                     (mapcar (lambda (exchange)
                                               (make-lks-exchange :headers (lks-exchange-headers exchange)))
                                             named)))))
        (is equal '() (lks-answer-findings stored exchanges))
        ;; the log, the commands and the conditions
        (dolist (search (list secrets stored names))
          (is equal '() (lks-told-findings search witness)))
        (is equal '()
            (set-difference '("application_running" "authentication_refused" "deletion_blocked" "deletion_completed"
                              "deletion_repaired" "deletions_reconciled" "password_change_failed"
                              "password_setup_failed" "request_busy" "request_completed" "request_failed"
                              "shutdown_started" "sign_in_failed" "verifier_generation_in_use")
                            (mapcar #'lks-event-code (lks-witness-log witness))
                            :test #'equal))
        (is equal '("audit" "backup" "create-admin" "effective-config" "migrate" "purge-unknown-subjects"
                    "restore" "verify-db")
            (sort (remove-duplicates (mapcar #'car (lks-witness-outputs witness)) :test #'string=) #'string<))
        (is equal '()
            (set-difference '("authentication-failed" "database-constraint-violation" "database-pool-exhausted"
                              "invalid-configuration" "operator-refusal" "verifier-generation-in-use")
                            (mapcar #'first (alexandria:hash-table-keys (lks-witness-conditions witness)))
                            :test #'equal))
        ;; the databases, at each moment
        (is equal '("serving" "stopped" "backups" "deleted" "reconciled" "itself") (mapcar #'car copies))
        (true (plusp (length (alexandria:read-file-into-byte-vector
                              (concatenate 'string (copy "serving") "koseki.db-wal")))))
        (dolist (entry copies)
          (is equal '() (lks-database-findings secrets (cdr entry)) "~A" (car entry))
          (is equal '() (set-difference (lkw-column-places (lks-database-findings stored (cdr entry)))
                                        *lkw-stored-places* :test #'string=)
              "~A" (car entry)))
        (is equal *lkw-stored-places* (lkw-column-places (lks-database-findings stored (copy "serving"))))
        ;; every table had a row at one of them
        (is equal '()
            (let ((rows (mappend #'lks-table-rows directories)))
              (remove-duplicates
               (remove-if (lambda (table)
                            (some (lambda (entry) (and (equal table (car entry)) (plusp (cdr entry)))) rows))
                          (mapcar #'car rows))
               :test #'equal)))
        ;; the names, while there is an account and when there is none
        (is equal *lkw-name-places* (lkw-column-places (lks-database-findings names (copy "serving"))))
        (is equal '() (remove-if (lambda (place) (search "koseki.db" place))
                                 (lks-places (lks-database-findings names (copy "serving")))))
        (let ((person (make-canary-search
                       (append (lkw-name-canaries)
                               (lks-stored-canaries (list (copy "serving") (copy "stopped")) subject)))))
          (true (lks-left-findings person (copy "stopped")))
          (dolist (label '("deleted" "reconciled" "itself"))
            (is equal '() (lks-left-findings person (copy label)) "~A" label))
          ;; The backup that was made while the account was there holds it, as ADR 0005 has it. The copies
          ;; that the two restores put aside, and the manifests, do not
          (true (every (lambda (name) (probe-file (concatenate 'string (copy "backups") name)))
                       '("before-koseki.db" "before-akaibu.db")))
          (is equal '("database koseki.db table accounts column display_name"
                      "database koseki.db table accounts column login_name"
                      "database koseki.db table idempotency_records column body"
                      "file koseki.db")
              (lks-places (lks-database-findings (make-canary-search (lkw-name-canaries)) (copy "backups")))))
        ;; EV 41: "A scan fails if initial public artifacts contain =akaibu=, =shimbun=, =koseki=, or
        ;; =tenki= outside an explicitly authorized administration detail"
        (is equal '() surface)
        (is equal '()
            (mappend (lambda (exchange)
                       (ns-answer-leaks (lks-exchange-headers exchange)
                                        (utf-8 (lks-exchange-body exchange))))
                     exchanges))
        ;; FL-OAS-02: no request reached the evaluator of schemas, whose patterns cl-ppcre matches
        (destructuring-bind (here . elsewhere) (lks-witness-schemas witness)
          (true (plusp here))
          (is eql 0 elsewhere))))))

;;; The searches themselves, each given one leak

(defun lkw-planted (&rest exchange)
  "The exchange of a sign-in that is refused, and EXCHANGE in its place where it says something else."
  (apply #'make-lks-exchange
         (append exchange (list :number 7 :operation "accounts.createSession" :status 401
                                :status-line "HTTP/1.1 401 Unauthorized"
                                :headers '(("content-type" . "application/problem+json")) :body "{}"))))

(define-test a-secret-is-found-in-each-part-of-an-answer-and-once-too-often-in-its-own
  ;; The plan, WP39, the watched failure: "the scan skips the =401= answers".
  ;; WATCHED: that; the headers skipped; the whole text taken out where a credential may stand once
  (let* ((secret (sb-ext:octets-to-string (base64url-text (sha-256 (utf-8 "a session")))))
         (value (format nil "konbini_session_~A_~A" +ks-nobody+ secret))
         (cookie (concatenate 'string +lks-cookie+ value "; Path=/; Secure; HttpOnly"))
         (search (make-canary-search (list (make-canary "session" value)
                                           (make-canary "octets" (sha-256 (utf-8 "a session")))))))
    (flet ((found? (&rest exchange)
             (consp (lks-answer-findings search (list (apply #'lkw-planted exchange))))))
      (false (found?))
      (true (found? :status-line (format nil "HTTP/1.1 401 ~A" value)))
      (true (found? :headers (list (cons "www-authenticate" value))))
      (true (found? :headers (list (cons "set-cookie" cookie))))
      (true (found? :body value))
      (true (found? :body (format nil "{\"detail\":\"~A\"}" secret)))
      ;; the answer that issues it shows it once
      (false (found? :status 201 :headers (list (cons "set-cookie" cookie))))
      (true (found? :status 201 :headers (list (cons "set-cookie" cookie) (cons "location" value))))
      (true (found? :status 201 :headers (list (cons "set-cookie" cookie)) :body value))
      (true (found? :status 200 :headers (list (cons "set-cookie" cookie))))
      ;; and a token once, as its member token
      (flet ((made? (body)
               (found? :status 201 :operation "accounts.createApiToken" :body (format nil body value value))))
        (false (made? "{\"label\":null,\"token\":\"~A\"}"))
        (true (made? "{\"label\":\"~A\",\"token\":\"~A\"}"))
        (true (made? "{\"token\":\"~A\",\"label\":\"~A\"}"))))))

(define-test a-secret-is-found-in-the-log-in-what-a-command-says-and-in-a-condition
  ;; WATCHED: each of the three skipped
  (let* ((value "canary~~~planted~~~")
         (search (make-canary-search (list (make-canary "planted" value))))
         (witness (make-lks-witness)))
    (is equal '() (lks-told-findings search witness))
    (funcall (lks-event-function witness) :debug "a_line" "field" value)
    (lks-output! witness "audit" (list "a line") value)
    (let ((before *break-on-signals*))
      (lks-witnessing witness
                      (lambda ()
                        ;; of a thread that is not the test's, and handled there
                        (sb-thread:join-thread
                         (sb-thread:make-thread
                          (lambda ()
                            (handler-case (error 'simple-error :format-control "no ~A"
                                                               :format-arguments (list value))
                              (error () nil)))))))
      (is eq before *break-on-signals*))
    (is equal '("log event a_line" "output of audit" "report of simple-error")
        (remove "printed form of simple-error" (lks-places (lks-told-findings search witness))
                :test #'string=))))

(define-test a-secret-is-found-in-each-database-in-its-log-and-in-the-files-beside-it
  ;; and what is left of a deleted person is searched without the unused space of the main file alone
  ;; (FL-APP-26, LKS-VACUUMED!). WATCHED: the participant's database skipped; the logs; a table; the log
  ;; taken for unused space
  (call-with-spine-directory
   (lambda (directory)
     (let* ((koseki (ctf-migrate! directory "koseki" (konbini.service.koseki:koseki-registry)))
            (archives (ctf-migrate! directory "akaibu" (konbini.service.fake-akaibu:fake-akaibu-registry)))
            (value "canary~~~planted~~~")
            (search (make-canary-search (list (make-canary "planted" value))))
            (witness (make-lks-witness)))
       (flet ((found (label) (lks-places (lks-database-findings
                                          search (cdr (assoc label (lks-witness-copies witness) :test #'string=)))))
              (left (label) (lks-places (lks-left-findings
                                         search (cdr (assoc label (lks-witness-copies witness) :test #'string=))))))
         (lks-copy! witness directory "clean")
         (is equal '() (found "clean"))
         ;; written and taken away again while another connection keeps the log
         (pp-with-database
          koseki
          (lambda (connection)
            (konbini.lib.sqlite:execute! connection "INSERT INTO accounts VALUES (?, 'ada', ?, 'active', 1, 1, 1)"
                                         +ks-subject+ value)
            (konbini.lib.sqlite:execute! connection "UPDATE accounts SET display_name = 'Ada'")
            (lks-copy! witness directory "log")))
         (is equal '("file koseki.db-wal") (found "log"))
         (is equal '("file koseki.db-wal") (left "log"))
         (rc-add-item! archives value)
         (let ((copy (lks-copy! witness directory "row")))
           (alexandria:write-string-into-file value (concatenate 'string copy "manifest.json"))
           (is equal '("database akaibu.db table items column id" "database akaibu.db table items column subject"
                       "file akaibu.db" "file manifest.json")
               (remove "file akaibu.db-wal" (found "row") :test #'string=))
           (is equal '("database akaibu.db table items column id" "database akaibu.db table items column subject")
               (remove-if-not (lambda (place) (alexandria:starts-with-subseq "database" place)) (left "row")))))))))
