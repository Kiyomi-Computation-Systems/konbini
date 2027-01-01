;;;; The HTTP contract suite on the full profile (ADR 0008 AC 10 and 12; Phase 2
;;;; plan, WP21 and decision 33; Phase 3 plan, WP27): Koseki and the three fakes behind their
;;;; capability mounts on a real listener, each answer held to the composed document, and at the
;;;; end the same ledger as the spine's. Koseki authenticates (decision 24): an operator makes an
;;;; administrator by create-admin, who signs in and makes tokens (CTF-CALL-WITH-ADMINISTRATOR and
;;;; CTF-CALLERS!), and the fixture's authenticator is asked nothing.
;;;;
;;;; The operations of the accounts have their own suites, over KS-PROFILE, and are not run twice:
;;;; ledger-owner-tests.lisp says which test owns which, and that the two documents are one there.
;;;;
;;;; Arranged observations, which no client can cause at will: twelve 500s (the three
;;;; operational operations and nine of the fakes'), made by the listener's
;;;; status (+CT-SERVER-STATUS-HEADER+); by taking the one connection of Koseki's pool, the
;;;; readiness 503 and the 503 of a protected operation of the archives, whose authentication
;;;; really gets none (CTF-NOT-READY!); and by closing the pools, a 500 that a handler really
;;;; signals (CTF-NO-POOLS!). The 503 of a busy database is not arranged (CTF-BUSY!).

(in-package #:konbini.app.tests)

(alexandria:define-constant +ct-full-ledger-exemptions+ '()
  :test #'equal
  :documentation "The documented (OPERATION-ID STATUS CONTENT-TYPE REASON) of
the full profile no test can honestly produce (decision 27). None.")

(alexandria:define-constant +ct-full-item-id+ "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d"
  :test #'string=
  :documentation "A well-formed identifier that names no item.")

(alexandria:define-constant +ct-full-item+ "{\"title\":\"a\",\"note\":\"n\"}" :test #'string=)

(alexandria:define-constant +ct-full-setups+
    "/api/v1/admin/accounts/subjects/0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d/password-setups"
  :test #'string=
  :documentation "A path of the administration mount that takes a POST alone.")

(alexandria:define-constant +ct-full-count+ "/api/v1/admin/archives/item-count" :test #'string=)

(defun ctf-bodies (operation-id)
  "Two values for an operation with a body: a good one, and one that only stage 5
refuses, as the document does. That of the sign-in is of the account ada with *KS-PASSWORD*."
  (if (string= operation-id "accounts.createSession")
      (values (format nil "{\"login_name\":\"ada\",\"password\":\"~A\"}"
                      (symbol-value '*ks-password*))
              "{\"login_name\":\"ada\"}")
      (values +ct-full-item+ "{\"title\":\"\"}")))

(defun ctf-protected-operations ()
  "(METHOD TARGET OPERATION-ID [BODY]) of each operation of the fakes that authenticates."
  (let ((item (concatenate 'string "/api/v1/archives/items/" +ct-full-item-id+)))
    (list (list :get "/api/v1/archives/items" "archives.listItems")
          (list :post "/api/v1/archives/items" "archives.createItem" +ct-full-item+)
          (list :get item "archives.getItem")
          (list :put item "archives.replaceItem" +ct-full-item+)
          (list :get "/api/v1/archives/caller" "archives.getCaller")
          (list :post "/api/v1/archives/saved-items" "archives.saveItem" +ct-full-item+)
          (list :get +ct-full-count+ "archives.countItems"))))

(defun ctf-public-operations ()
  "(METHOD TARGET OPERATION-ID) of each operation of the fakes that asks for nobody, with a query
of its own when it needs one."
  (list (list :get "/api/v1/reader/feeds" "reader.listFeeds")
        (list :get "/api/v1/weather/current?latitude=35.6&longitude=139.7" "weather.getCurrent")))

(defun ctf-operations ()
  "(METHOD TARGET OPERATION-ID) of each operation of the three fakes."
  (append (mapcar (lambda (entry) (subseq entry 0 3)) (ctf-protected-operations))
          (ctf-public-operations)))

(alexandria:define-constant +ct-full-tag+ "\"tag\""
  :test #'string=
  :documentation "A well-formed entity tag of no item, for requests refused
before the item is read.")

(defun ctf-request-of (method operation-id &optional (credential '()))
  "The headers and body of a good request of METHOD and OPERATION-ID, as two values: the headers
CREDENTIAL, and for a body its media type and, for a replacement, an If-Match that names no
item's tag."
  (ecase method
    (:post (values (append (ct-post-headers) credential) (values (ctf-bodies operation-id))))
    (:put (values (append (ct-post-headers (cons "If-Match" +ct-full-tag+)) credential)
                  (values (ctf-bodies operation-id))))
    (:get (values credential nil))))

(defun ctf-requests-with (credential)
  "CTF-REQUEST-OF for the headers CREDENTIAL, as a function of a method and an operation."
  (lambda (method operation-id) (ctf-request-of method operation-id credential)))

(defun ctf-with-query (target query)
  "TARGET with the parameter text QUERY added to it."
  (concatenate 'string target (if (find #\? target) "&" "?") query))

;;; Who asks

(alexandria:define-constant +ct-full-other+ "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5f" :test #'string=
  :documentation "The subject of ren.")

(defstruct (ctf-callers (:copier nil))
  "The headers of each caller of the suite, whose credentials Koseki issued over HTTP: the session
of the administrator ada, whose identifier is SUBJECT, a token of theirs with the permission admin
and one without; and the session of ren, an account with no permission."
  (subject nil :read-only t)
  (session nil :read-only t)
  (token nil :read-only t)
  (plain-token nil :read-only t)
  (plain-session nil :read-only t))

(defun ctf-text (octets)
  (sb-ext:octets-to-string octets :external-format :utf-8))

(defun ctf-answered (recorder port method target expected-status expected-operation
                     &key headers body)
  "CT-CHECK! that answers the text of the body."
  (multiple-value-bind (status operation findings answered octets)
      (ct-send! recorder port method target :headers headers :body body)
    (declare (ignore answered))
    (is eql expected-status status "~A ~A" method target)
    (is equal expected-operation operation)
    (is equal '() (ct-findings-text findings) "~A ~A" method target)
    (ctf-text octets)))

(defun ctf-mint! (recorder port session permissions)
  "The headers of a new token with PERMISSIONS, the text of a JSON array, for the subject of
SESSION."
  (ks-bearer-headers
   (ksi-member (ctf-answered recorder port :post "/api/v1/accounts/api-tokens" 201
                             "accounts.createApiToken"
                             :headers (append (ct-post-headers) session)
                             :body (format nil "{\"permissions\":~A}" permissions))
               "token")))

(defun ctf-callers! (recorder application port path)
  "The CTF-CALLERS of an application of CTF-CALL-WITH-ADMINISTRATOR, with Koseki's database at
PATH. The account of ren is planted; the rest is asked for as a client does."
  (ksi-add-account! path +ct-full-other+ "ren" :phc (ksi-hash application))
  (let ((session (ks-session-headers port "ada")))
    (make-ctf-callers
     :subject (ksi-member (ctf-answered recorder port :get "/api/v1/accounts/me" 200
                                        "accounts.getOwnAccount" :headers (list (first session)))
                          "id")
     :session session
     :token (ctf-mint! recorder port session "[\"admin\"]")
     :plain-token (ctf-mint! recorder port session "[]")
     :plain-session (ks-session-headers port "ren"))))

(alexandria:define-constant +ct-full-owner-id+ "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5e"
  :test #'string=
  :documentation "The subject whose items CTF-CREATE! makes for the tests whose authenticator is
the fixture's.")

(defun ctf-owner ()
  "The header of an API token of +CT-FULL-OWNER-ID+, for the fixture's authenticator."
  (cons "Authorization" (st-bearer +ct-full-owner-id+)))

;;; The suite

(defun ctf-before-handler! (recorder port callers)
  "Every refusal made before the handler of every operation of the fakes, but
transport's and the gate's."
  (let ((session (ctf-callers-session callers)))
    (dolist (entry (ctf-operations))
      (destructuring-bind (method target id) entry
        (multiple-value-bind (headers body) (ctf-request-of method id session)
          (ct-check! recorder port method (ctf-with-query target "a=%zz") 400 id
                     :headers headers :body body)
          (ct-check! recorder port method (ctf-with-query target "colour=red") 422 id
                     :headers headers :body body)
          (ct-check! recorder port method target 406 id
                     :headers (cons (cons "Accept" "text/html") headers) :body body)
          (ct-check! recorder port method target 413 id
                     :headers (append headers (list (cons "Content-Length" "99999999"))))
          ;; arranged: no client can cause it at will
          (ct-check! recorder port method target 500 id
                     :headers (append headers (list (cons +ct-server-status-header+ "1")))
                     :body body)
          (unless (eq :get method)
            (ct-check! recorder port method target 415 id
                       :headers (list (cons "Content-Type" "text/plain")
                                      (cons "If-Match" +ct-full-tag+))
                       :body "hello")
            (ct-check! recorder port method target 400 id :headers headers :body "{")
            ;; an empty title, for one: the service refuses it, and the
            ;; document's schema does too (the judgement of a 422)
            (ct-check! recorder port method target 422 id
                       :headers headers :body (nth-value 1 (ctf-bodies id)))))))))

(defun ctf-refused-callers! (recorder port callers)
  "Stage 1's refusals: 401 to nobody on every protected operation; a token where a session is asked
for, administrator or not; and either kind of principal without the permission."
  (dolist (entry (ctf-protected-operations))
    (destructuring-bind (method target id &rest body) entry
      (declare (ignore body))
      (multiple-value-bind (headers body) (ctf-request-of method id)
        (ct-check! recorder port method target 401 id :headers headers :body body))))
  (dolist (token (list (ctf-callers-token callers) (ctf-callers-plain-token callers)))
    (ct-check! recorder port :get "/api/v1/accounts/sessions/current" 403
               "accounts.getCurrentSession" :headers token))
  ;; both groups of the administration mount
  (dolist (row (list (list +ct-full-count+ "archives.countItems")
                     (list "/api/v1/admin/accounts/subjects" "accounts.listSubjects")))
    (destructuring-bind (target id) row
      (ct-check! recorder port :get target 401 id)
      (dolist (credential (list (ctf-callers-plain-session callers)
                                (ctf-callers-plain-token callers)))
        (ct-check! recorder port :get target 403 id :headers credential))
      (dolist (credential (list (ctf-callers-session callers) (ctf-callers-token callers)))
        (ct-check! recorder port :get target 200 id :headers credential)))))

(defun ctf-next-cursor (recorder port owner target)
  "GET TARGET, a page of the list, with the header OWNER: the number of its items and the next
cursor or :NULL."
  (multiple-value-bind (status operation findings headers octets)
      (ct-send! recorder port :get target :headers (list owner))
    (declare (ignore headers))
    (is eql 200 status "~A" target)
    (is equal "archives.listItems" operation)
    (is equal '() (ct-findings-text findings) "~A" target)
    (let ((page (konbini.lib.json:parse-json octets)))
      (values (length (oa-at page "items"))
              (oa-at page "page" "next_cursor")))))

(defun ctf-create! (recorder port title &optional (owner (ctf-owner)))
  "Create the item TITLE of the header OWNER's subject: its path and its entity tag."
  (let ((headers (ct-check! recorder port :post "/api/v1/archives/items" 201
                            "archives.createItem"
                            :headers (ct-post-headers owner)
                            :body (format nil "{\"title\":~S}" title))))
    (values (cdr (assoc "location" headers :test #'string=))
            (cdr (assoc "etag" headers :test #'string=)))))

(defun ctf-archives! (recorder port owner)
  "The one resource: list, create, read and replace, with their refusals, for the header OWNER of a
subject without items."
  (multiple-value-bind (items next)
      (ctf-next-cursor recorder port owner "/api/v1/archives/items")
    (is = 0 items)
    (is eq :null next))
  (multiple-value-bind (first tag) (ctf-create! recorder port "one" owner)
    (let ((second (ctf-create! recorder port "two" owner))
          (absent (concatenate 'string "/api/v1/archives/items/" +ct-full-item-id+)))
      (ctf-create! recorder port "three" owner)
      (true (and first second) "a 201 names what it made")
      (ct-check! recorder port :post "/api/v1/archives/items" 409 "archives.createItem"
                 :headers (ct-post-headers owner) :body "{\"title\":\"one\"}")
      (multiple-value-bind (items next)
          (ctf-next-cursor recorder port owner "/api/v1/archives/items?limit=2")
        (is = 2 items)
        (true (stringp next) "a cursor to the next page")
        (when (stringp next)
          (multiple-value-bind (more after)
              (ctf-next-cursor recorder port owner
                                   (format nil "/api/v1/archives/items?limit=2&cursor=~A" next))
            (is = 1 more)
            (is eq :null after))))
      ;; any string is a cursor to the document
      (ct-check! recorder port :get "/api/v1/archives/items?cursor=nonsense" 422
                 "archives.listItems" :headers (list owner) :expect-request :unjudged)
      (ct-check! recorder port :get first 200 "archives.getItem"
                 :headers (list owner))
      (ct-check! recorder port :head first 200 "archives.getItem"
                 :headers (list owner))
      (ct-check! recorder port :get first 304 "archives.getItem"
                 :headers (list owner (cons "If-None-Match" tag)))
      (ct-check! recorder port :get absent 404 "archives.getItem"
                 :headers (list owner))
      (ct-check! recorder port :put first 428 "archives.replaceItem"
                 :headers (ct-post-headers owner) :body "{\"title\":\"uno\"}")
      (ct-check! recorder port :put first 412 "archives.replaceItem"
                 :headers (ct-post-headers owner (cons "If-Match" "\"stale\""))
                 :body "{\"title\":\"uno\"}")
      (ct-check! recorder port :put absent 404 "archives.replaceItem"
                 :headers (ct-post-headers owner (cons "If-Match" +ct-full-tag+))
                 :body "{\"title\":\"uno\"}")
      (ct-check! recorder port :put first 409 "archives.replaceItem"
                 :headers (ct-post-headers owner (cons "If-Match" tag))
                 :body "{\"title\":\"two\"}")
      (ct-check! recorder port :put first 200 "archives.replaceItem"
                 :headers (ct-post-headers owner (cons "If-Match" tag))
                 :body "{\"title\":\"uno\"}")))
  (ctf-bounds! recorder port owner))

(defun ctf-keyed! (recorder port session)
  "The creation that takes an idempotency key: the first use, its replay, the key used
for another request, a key that is none, and no key at all. SESSION is the headers of one."
  (flet ((save (status body &rest headers)
           (ct-check! recorder port :post "/api/v1/archives/saved-items" status
                      "archives.saveItem"
                      :headers (append (ct-post-headers) headers session)
                      :body body))
         (key (text) (cons "Idempotency-Key" text))
         (named (headers) (mapcar (lambda (name) (cdr (assoc name headers :test #'string=)))
                                  '("location" "etag"))))
    (ct-check! recorder port :post "/api/v1/archives/saved-items" 401 "archives.saveItem"
               :headers (ct-post-headers (key "k-1")) :body "{\"title\":\"kept\"}")
    (let ((first (named (save 201 "{\"title\":\"kept\"}" (key "k-1")))))
      (true (every #'stringp first))
      (is equal first (named (save 201 "{\"title\":\"kept\"}" (key "k-1"))) "a replay"))
    (save 409 "{\"title\":\"other\"}" (key "k-1"))
    ;; the title is taken: with a new key, and with none
    (save 409 "{\"title\":\"kept\"}" (key "k-2"))
    (save 409 "{\"title\":\"kept\"}")
    (save 201 "{\"title\":\"kept too\"}")
    ;; the document refuses these keys too (the judgement of a 422), and its edge passes
    (save 422 "{\"title\":\"never\"}" (key "k 1"))
    (save 422 "{\"title\":\"never\"}" (key (make-string 129 :initial-element #\k)))
    (save 201 "{\"title\":\"long\"}" (key (make-string 128 :initial-element #\k)))
    ;; an operation that takes none ignores the header, whatever it holds
    (ct-check! recorder port :post "/api/v1/archives/items" 201 "archives.createItem"
               :headers (append (ct-post-headers (key "k 1")) session)
               :body "{\"title\":\"unkeyed\"}")))

(defun ctf-bounds! (recorder port owner)
  "The edges of what the document says is accepted: each side of the title's
bound, a member it does not name and the member it requires."
  (flet ((create (status body)
           (ct-check! recorder port :post "/api/v1/archives/items" status "archives.createItem"
                      :headers (ct-post-headers owner) :body body)))
    (create 201 (format nil "{\"title\":\"~A\"}" (make-string 200 :initial-element #\x)))
    (create 422 (format nil "{\"title\":\"~A\"}" (make-string 201 :initial-element #\y)))
    (create 422 "{\"title\":\"u\",\"extra\":1}")
    (create 422 "{\"note\":\"n\"}")))

(defun ctf-successes! (recorder port callers)
  "The success of the operations that are no resource: a caller is who signed in, by a cookie and by
a token."
  (dolist (row (list (list (ctf-callers-token callers) (ctf-callers-subject callers))
                     (list (ctf-callers-plain-token callers) (ctf-callers-subject callers))
                     (list (ctf-callers-session callers) (ctf-callers-subject callers))
                     (list (ctf-callers-plain-session callers) +ct-full-other+)))
    (destructuring-bind (credential subject) row
      (is equal subject
          (ksi-member (ctf-answered recorder port :get "/api/v1/archives/caller" 200
                                    "archives.getCaller" :headers credential)
                      "subject_id"))))
  (ctf-public! recorder port)
  ;; the edges of the place: accepted at 90 and 180, refused past 90, and
  ;; longitude is required
  (ct-check! recorder port :get "/api/v1/weather/current?latitude=90&longitude=180" 200
             "weather.getCurrent")
  (ct-check! recorder port :get "/api/v1/weather/current?latitude=91&longitude=0" 422
             "weather.getCurrent")
  (ct-check! recorder port :get "/api/v1/weather/current?latitude=1" 422
             "weather.getCurrent"))

(defun ctf-public! (recorder port)
  "The success of each operation that asks for nobody."
  (dolist (entry (ctf-public-operations))
    (destructuring-bind (method target id) entry
      (ct-check! recorder port method target 200 id))))

(defun ctf-routing! (recorder port)
  "404 and 405 from routing, and no route under a provider's identifier."
  (ct-check! recorder port :get "/api/v1/archives/nothing" 404 nil)
  (ct-check! recorder port :get "/api/v1/fake-akaibu/items" 404 nil)
  (ct-check! recorder port :get "/api/v1/koseki/me" 404 nil)
  (ct-check! recorder port :delete "/api/v1/archives/items" 405 nil)
  (dolist (path '("" "/accounts" "/archives" "/reader" "/me" "/archives/items" "/subjects"))
    (ct-check! recorder port :get (concatenate 'string "/api/v1/admin" path) 404 nil))
  (flet ((allowed (method target)
           (cdr (assoc "allow" (ct-check! recorder port method target 405 nil)
                       :test #'string=))))
    (is equal "GET, HEAD" (allowed :post +ct-full-count+))
    (is equal "POST" (allowed :get +ct-full-setups+))))

(defun ctf-gate! (recorder application port session)
  "The 503 of every operation of the fakes from a full admission gate. The gate
is filled by a creation of SESSION whose body is yet to come."
  (let ((body "{\"title\":\"held\"}"))
    (ct-held!
     recorder application port :post "/api/v1/archives/items" "archives.createItem"
     (lambda ()
       (ct-gate-refusals! recorder port (ctf-operations) (ctf-requests-with session))
       (lambda () nil))
     :headers (append (ct-post-headers (cons "Content-Length" (princ-to-string (length body))))
                      session)
     :rest body
     :status 201)))

(defun ctf-koseki-pool (application)
  (konbini.service.koseki:koseki-pool (spine-service application "koseki")))

(defun ctf-not-ready! (recorder application port callers)
  "While the one connection of the pool of Koseki, the required service, is taken: the 503 of
readiness, and of a protected operation of the archives, whose authentication waits for a
connection and gets none. Whoever asks for nobody is answered as always. Arranged: no request
holds a connection, so the test takes it from the service's own pool."
  (flet ((caller (status)
           (ct-check! recorder port :get "/api/v1/archives/caller" status "archives.getCaller"
                      :headers (ctf-callers-token callers))))
    (caller 200)
    (konbini.lib.sqlite:with-pooled-connection (connection (ctf-koseki-pool application))
      (true connection)
      (ct-check! recorder port :get "/health/ready" 503 "operational.ready")
      (caller 503)
      (ctf-public! recorder port))
    (caller 200)))

(defun ctf-no-pools! (recorder application port callers)
  "The 500 of a protected operation whose handler signals, its service's pool being closed; and the
503 of one whose authentication finds the pool of Koseki closed. The last things asked of an
application. Ren asks, who has requests left."
  (flet ((items (status)
           (ct-check! recorder port :get "/api/v1/archives/items" status "archives.listItems"
                      :headers (ctf-callers-plain-session callers))))
    (items 200)
    (konbini.lib.sqlite:close-pool!
     (konbini.service.fake-akaibu::%pool (spine-service application "fake-akaibu")))
    (items 500)
    (konbini.lib.sqlite:close-pool! (ctf-koseki-pool application))
    (items 503)
    (ctf-public! recorder port)))

(defun ctf-degraded? (recorder port)
  "What the 200 of readiness, held to the document, says of degraded."
  (eq :true (oa-at (konbini.lib.json:parse-json
                    (sb-ext:string-to-octets
                     (ctf-answered recorder port :get "/health/ready" 200 "operational.ready")
                     :external-format :utf-8))
                   "degraded")))

(defun ctf-degraded! (recorder application port)
  "The 200 of readiness that says degraded: the required service's pool has lost a connection,
which the test breaks. Before that it does not say so, once the worker has reported."
  (true (dp-wait-until (lambda () (not (ctf-degraded? recorder port)))))
  (rd-lose-connection! (ctf-koseki-pool application))
  (true (ctf-degraded? recorder port)))

(defun ctf-busy! (recorder application port callers path)
  "The 503 of the three writes of fake-akaibu from a busy database, PATH, which a
second connection holds; not arranged: each handler's own write waits the busy
timeout out. The test lowers that timeout (BZ-SHORTEN!). Koseki's database is free."
  (let ((owner (first (ctf-callers-token callers))))
    (multiple-value-bind (item tag) (ctf-create! recorder port "before" owner)
      (bz-shorten! application)
      (bz-call-holding-write!
       path
       (lambda ()
         (ct-check! recorder port :post "/api/v1/archives/items" 503 "archives.createItem"
                    :headers (ct-post-headers owner) :body "{\"title\":\"a\"}")
         ;; the gate only reads, and passes
         (ct-check! recorder port :post "/api/v1/archives/saved-items" 503 "archives.saveItem"
                    :headers (append (ct-post-headers (cons "Idempotency-Key" "k"))
                                     (ctf-callers-session callers))
                    :body "{\"title\":\"a\"}")
         (ct-check! recorder port :put item 503 "archives.replaceItem"
                    :headers (ct-post-headers owner (cons "If-Match" tag))
                    :body "{\"title\":\"b\"}"))))))

(defun ctf-migrate! (directory name registry)
  "Bring a database NAME.db of DIRECTORY up to REGISTRY's history; its path."
  (let ((path (concatenate 'string directory name ".db")))
    (konbini.lib.sqlite:migrate-database!
     (konbini.lib.sqlite:acquire-database-lock! path)
     registry (constantly "2026-01-01T00:00:00Z") "test")
    path))

(defun ctf-call-with-application (directory pairs function
                                  &key on-event (authenticator #'st-authenticate)
                                    (make-profile #'konbini.app.full:make-full-profile)
                                    (archives-name "fake-akaibu") (hasher (make-ksi-hasher)))
  "Call FUNCTION with a started full application whose two databases are new
files under DIRECTORY, koseki.db and akaibu.db, migrated, with a real listener and its port, the
configuration PAIRS set besides. ON-EVENT is the application's event function and
AUTHENTICATOR that of CT-CALL-WITH-SERVED-APPLICATION: with NIL Koseki's own, which the contract
suite of this file asks for; the default is the fixture's, for the tests about something else.
MAKE-PROFILE answers the profile, which has Koseki and an archives
provider named ARCHIVES-NAME that owns the second database, or none when
ARCHIVES-NAME is NIL. HASHER, a KSI-HASHER, stands in the place of libargon2."
  (ctf-migrate! directory "koseki" (konbini.service.koseki:koseki-registry))
  (let ((akaibu (and archives-name
                     (ctf-migrate! directory "akaibu"
                                   (konbini.service.fake-akaibu:fake-akaibu-registry)))))
    (ctf-call-hashing
     hasher
     (lambda ()
       (ct-call-with-served-application
        (funcall make-profile)
        (lambda (port)
          (let ((variables
                  (mapcar (lambda (pair)
                            (cons (konbini.lib.config:environment-name (car pair)) (cdr pair)))
                          (append
                           (list (cons "application.listener.port" (princ-to-string port)))
                           (and archives-name
                                (list (cons (concatenate 'string archives-name ".database.path")
                                            akaibu)))
                           (st-allowing-insecure pairs)
                           (ks-pairs directory)))))
            (st-assemble-profile-configuration (funcall make-profile)
                                               :reader (lambda () variables)
                                               :resolver #'ctf-secret)))
        function :on-event on-event :authenticator authenticator)))))

(defun ctf-call-hashing (hasher function)
  "Call FUNCTION while HASHER, a KSI-HASHER, stands in the place of libargon2 for whoever opens it."
  (sb-int:encapsulate 'konbini.service.koseki:open-argon2! 'ctf-hashing
                      (lambda (open) (declare (ignore open)) (ksi-argon2 hasher)))
  (unwind-protect (funcall function)
    (sb-int:unencapsulate 'konbini.service.koseki:open-argon2! 'ctf-hashing)))

(defun ctf-call-with-administrator (directory pairs function)
  "CTF-CALL-WITH-APPLICATION with Koseki's own authenticator, on a database where the operator has
run create-admin of the full profile for ada, with *KS-PASSWORD*. FUNCTION is given the path of
Koseki's database besides."
  (let ((hasher (make-ksi-hasher))
        (path (ctf-migrate! directory "koseki" (konbini.service.koseki:koseki-registry))))
    (is = 0 (ctf-call-hashing
             hasher
             (lambda ()
               (sc-run '("create-admin" "--login-name" "ada" "--password-ref" "env:KS_PASSWORD")
                       (kc-entries directory
                                   (cons "KONBINI_FAKE_AKAIBU_DATABASE_PATH"
                                         (concatenate 'string directory "akaibu.db")))))))
    (ctf-call-with-application directory pairs
                               (lambda (application port) (funcall function application port path))
                               :authenticator nil :hasher hasher)))

(defun ctf-secret (reference &rest options)
  "The resolver of the references of KS-PAIRS. The secrets are a variable of koseki-support.lisp,
which is loaded after this file."
  (declare (ignore options))
  (cdr (assoc (konbini.lib.config:secret-reference-payload reference)
              (symbol-value '*ks-secrets*) :test #'string=)))

(defun ctf-directory (directory name)
  "A new directory NAME under DIRECTORY, as a namestring ending in a slash."
  (let ((path (concatenate 'string directory name "/")))
    (ensure-directories-exist path)
    path))

(defun ctf-security-of (document operation-id)
  "The names of the security alternatives OPERATION-ID has in DOCUMENT."
  (let ((found '()))
    (dolist (path (konbini.lib.json:json-object-members (oa-at document "paths")) found)
      (dolist (member (konbini.lib.json:json-object-members (cdr path)))
        (when (and (konbini.lib.json:json-object? (cdr member))
                   (equal operation-id (oa-at (cdr member) "operationId")))
          (setf found
                (map 'list (lambda (alternative)
                             (mapcar #'car (konbini.lib.json:json-object-members alternative)))
                     (oa-at (cdr member) "security"))))))))

(define-test an-administrator-of-the-operators-signs-in-and-is-who-the-full-profile-says
  ;; The starting test of WP27 (decision 24).
  ;; WATCHED: the application given the fixture's authenticator
  (call-with-spine-directory
   (lambda (directory)
     (ctf-call-with-administrator
      (ctf-directory directory "first") '()
      (lambda (application port path)
        (declare (ignore application))
        (let* ((contexts *st-contexts*)
               (session (ks-session-headers port "ada"))
               (cookie (list (first session))))
          (multiple-value-bind (status headers body)
              (ks-request port :get "/api/v1/accounts/me" :headers cookie)
            (declare (ignore headers))
            (is eql 200 status)
            (is equal "ada" (ksi-member body "login_name"))
            (is equal (list (list (ksi-member body "id")))
                (ks-rows path "SELECT subject FROM accounts")))
          ;; the same cookie on another service
          (is eql 200 (ks-request port :get "/api/v1/archives/caller" :headers cookie))
          ;; and what the fixture's authenticator would take is nothing here
          (is eql 401 (ks-request port :get "/api/v1/archives/caller"
                                       :headers (list (ct-authorization))))
          (is eql 401 (ks-request port :get "/api/v1/archives/caller"
                                       :headers (list (ct-session))))
          (is eq contexts *st-contexts* "the fixture's authenticator was asked")))))))

(define-test an-api-token-on-a-session-only-operation-is-403-and-the-document-offers-none
  ;; The starting test of Phase 3, WP6. WATCHED: :PRINCIPAL :SESSION gone from the manifest
  (call-with-spine-directory
   (lambda (directory)
     (ctf-call-with-administrator
      (ctf-directory directory "session") '()
      (lambda (application port path)
        (declare (ignore application path))
        (let* ((recorder (make-ct-recorder :document (ct-document port)))
               (session (ks-session-headers port "ada")))
          (ct-check! recorder port :get "/api/v1/accounts/sessions/current" 403
                     "accounts.getCurrentSession"
                     :headers (ctf-mint! recorder port session "[\"admin\"]"))
          (ct-check! recorder port :get "/api/v1/accounts/sessions/current" 200
                     "accounts.getCurrentSession" :headers (list (first session)))
          (is equal '(("sessionCookie"))
              (ctf-security-of (ct-recorder-document recorder) "accounts.getCurrentSession"))
          (is equal '(("sessionCookie") ("bearerToken"))
              (ctf-security-of (ct-recorder-document recorder) "accounts.listSessions"))))))))

(defun ctf-ledger-findings (recorder)
  "What the ledger of RECORDER lacks or has too much of. An answer of an operation of the accounts
that was not seen is left to the test that owns the operation (+KS-LEDGER-OWNERS+); one that is not
documented is a finding here too."
  (let ((accounts (mapcar #'cdr (ksl-accounts-pointers (ct-recorder-document recorder)))))
    (remove-if (lambda (finding)
                 (and (member (first finding) '(:unobserved-pair :unobserved-problem-code))
                      (member (second finding) accounts :test #'string=)))
               (ct-findings-text
                (konbini.lib.openapi:ledger-findings
                 (ct-recorder-document recorder) (ct-recorder-observations recorder)
                 :exemptions +ct-full-ledger-exemptions+)))))

(define-test every-answer-of-the-full-profile-holds-to-the-document-and-the-ledger-covers-it
  ;; WATCHED: a documented status that nothing here asks for (the 428 of replaceItem, a 401); a
  ;; status that is given and that the document has not (its 412)
  (call-with-spine-directory
   (lambda (directory)
     (let ((recorder nil) (contexts *st-contexts*))
       (ctf-call-with-administrator
        (ctf-directory directory "gate")
        '(("application.request.max-in-flight" . "1"))
        (lambda (application port path)
          (setf recorder (make-ct-recorder :document (ct-document port)))
          (let* ((callers (ctf-callers! recorder application port path))
                 (session (ctf-callers-session callers)))
            (ct-operational! recorder port)
            (ct-large-heads! recorder port)
            (ctf-before-handler! recorder port callers)
            (ctf-refused-callers! recorder port callers)
            (ctf-successes! recorder port callers)
            (ctf-archives! recorder port (first (ctf-callers-token callers)))
            (ctf-keyed! recorder port session)
            (ctf-routing! recorder port)
            (ctf-gate! recorder application port session)
            (ctf-degraded! recorder application port))))
       (ctf-call-with-administrator
        (ctf-directory directory "pool")
        '(("application.rate-limit.requests-per-minute" . "60")
          ("koseki.database.pool-size" . "1")
          ("koseki.database.checkout-timeout-ms" . "200")
          ("koseki.database.readiness-timeout-ms" . "200")
          ("fake-akaibu.database.pool-size" . "1"))
        (lambda (application port path)
          (let ((callers (ctf-callers! recorder application port path)))
            (ctf-not-ready! recorder application port callers)
            (ctf-busy! recorder application port callers
                       (concatenate 'string directory "pool/akaibu.db"))
            (kso-rate-limited! recorder port (ctf-protected-operations)
                               (ctf-callers-session callers))
            (ctf-no-pools! recorder application port callers))))
       (ctf-call-with-administrator
        (ctf-directory directory "plain")
        '(("application.transport.allow-insecure" . "false"))
        (lambda (application port path)
          (declare (ignore application path))
          (ct-insecure! recorder port (ctf-operations) (ctf-requests-with '()))))
       (is eq contexts *st-contexts* "the fixture's authenticator was asked")
       ;; ADR 0003: no provider's name in any answer, headers or body
       (true (plusp (ct-recorder-scanned recorder)))
       (is equal '()
           (remove-duplicates (ct-recorder-leaks recorder) :test #'equal)
           "a provider's name in an answer")
       (is equal '() (ctf-ledger-findings recorder))))))

(define-test the-ledger-of-the-full-profile-fails-both-ways
  ;; ADR 0008, "coverage gate"; decision 27.
  ;; WATCHED: CTF-LEDGER-FINDINGS without any finding of the accounts
  (flet ((findings (&rest observations)
           (let ((recorder (ctf-recorder)))
             (setf (ct-recorder-observations recorder) observations)
             (ctf-ledger-findings recorder)))
         (new (findings before) (set-difference findings before :test #'equal)))
    (let ((feeds "/paths/~1api~1v1~1reader~1feeds/get")
          (me "/paths/~1api~1v1~1accounts~1me/get")
          (json "application/json")
          (none (findings)))
      ;; every operation but those of the accounts is asked for, and those are not
      (is equal (sort (append (list "/paths/~1health/get" "/paths/~1health~1ready/get"
                                    "/paths/~1openapi.json/get")
                              (mapcar (lambda (entry)
                                        (cdr (assoc (third entry)
                                                    (ksl-pointers-of (ct-recorder-document
                                                                      (ctf-recorder)))
                                                    :test #'string=)))
                                      (ctf-operations)))
                      #'string<)
          (sort (remove-duplicates (mapcar #'second none) :test #'string=) #'string<))
      (is equal (list (list :unobserved-pair feeds "200 application/json"))
          (new none (findings (list "reader.listFeeds" 200 json nil))))
      (is equal (list (list :undocumented-pair feeds "418 application/json"))
          (new (findings (list "reader.listFeeds" 418 json nil)) none))
      ;; nor may an operation of the accounts answer here what is not documented
      (is equal (list (list :undocumented-pair me "418 application/json"))
          (new (findings (list "accounts.getOwnAccount" 418 json nil)) none)))))

;;; The judgement of a request (ADR 0008 AC 10: the document says what is
;;; accepted, and the suite holds what it sends to that)

(defun ctf-recorder ()
  (make-ct-recorder :document (compose-profile-document
                               (konbini.app.full:make-full-profile)
                               '(:koseki :fake-akaibu :fake-shimbun :fake-tenki)
                               "0.0.0-dev")))

(defun ctf-judged (status body &optional expect)
  "The reasons of the judgement of a creation answered STATUS whose body is BODY."
  (mapcar #'first
          (ct-request-judgement (ctf-recorder) "archives.createItem" "/api/v1/archives/items"
                                (ct-post-headers) body status expect)))

(define-test a-request-answered-with-success-must-hold-to-the-document
  (is equal '() (ctf-judged 201 "{\"title\":\"a\"}"))
  (is equal '(:invalid-body) (ctf-judged 201 "{\"note\":\"n\"}"))
  (is equal '() (ctf-judged 409 "{\"note\":\"n\"}")))

(define-test a-request-that-provokes-a-422-must-break-the-document
  (is equal '() (ctf-judged 422 "{\"note\":\"n\"}"))
  (is equal '(:request-not-invalid) (ctf-judged 422 "{\"title\":\"a\"}"))
  (is equal '() (ctf-judged 422 "{\"title\":\"a\"}" :unjudged))
  (is equal '(:request-not-invalid) (ctf-judged 201 "{\"title\":\"a\"}" :invalid))
  (is equal '(:invalid-body) (ctf-judged 422 "{\"note\":\"n\"}" :valid)))
