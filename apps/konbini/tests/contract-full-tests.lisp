;;;; The HTTP contract suite on the full profile (ADR 0008 AC 10 and 12; Phase 2
;;;; plan, WP21 and decision 33): the four fakes behind their capability mounts
;;;; on a real listener, each answer held to the composed document, and at the
;;;; end the same ledger as the spine's. The test authenticator answers for any
;;;; subject; fake-koseki's own, for the two of its database, is
;;;; authenticator-tests.lisp's.
;;;;
;;;; Arranged observations, which no client can cause at will: nineteen 500s (the three
;;;; operational operations and sixteen of the fakes'), made by the listener's
;;;; status (+CT-SERVER-STATUS-HEADER+); and, by taking the one connection of
;;;; fake-koseki's pool and then closing the pool, the readiness 503 and the 503
;;;; and 500 of accounts.getStatus, which its handler really signals
;;;; (CTF-NOT-READY!). The 503 of a busy database is not arranged (CTF-BUSY!).

(in-package #:konbini.app.tests)

(alexandria:define-constant +ct-full-ledger-exemptions+ '()
  :test #'equal
  :documentation "The documented (OPERATION-ID STATUS CONTENT-TYPE REASON) of
the full profile no test can honestly produce (decision 27). None.")

(alexandria:define-constant +ct-full-item-id+ "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d"
  :test #'string=
  :documentation "A well-formed identifier that names no item.")

(alexandria:define-constant +ct-full-item+ "{\"title\":\"a\",\"note\":\"n\"}" :test #'string=)

(alexandria:define-constant +ct-full-state+
    "/api/v1/accounts/subjects/0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d/state"
  :test #'string=
  :documentation "The state of a subject that is not the fixture's.")

(alexandria:define-constant +ct-full-administrator+
    "/api/v1/accounts/subjects/0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d/administrator"
  :test #'string=
  :documentation "The role of administrator of a subject that is not the last one.")

(alexandria:define-constant +ct-full-administered+
    "/api/v1/admin/accounts/subjects/0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5d"
  :test #'string=
  :documentation "The same subject, below the administration mount.")

(defun ctf-administrative-operations ()
  "(METHOD TARGET OPERATION-ID) of each operation of the two administration groups."
  (list (list :get "/api/v1/admin/accounts/session" "accounts.getAdministratorSession")
        (list :delete +ct-full-administered+ "accounts.deleteSubject")
        (list :get "/api/v1/admin/archives/item-count" "archives.countItems")))

(defun ctf-bodies (operation-id)
  "Two values for an operation with a body: a good one, and one that only stage 5
refuses, as the document does."
  (cond ((string= operation-id "accounts.replaceState")
         (values "{\"state\":\"disabled\"}" "{\"state\":\"asleep\"}"))
        ((string= operation-id "accounts.createSession")
         (values "{\"login_name\":\"ada\",\"password\":\"open sesame\"}"
                 "{\"login_name\":\"ada\"}"))
        (t (values +ct-full-item+ "{\"title\":\"\"}"))))

(defun ctf-operations ()
  "(METHOD TARGET OPERATION-ID) of each operation of the four fakes, each with a
query of its own when it needs one."
  (let ((item (concatenate 'string "/api/v1/archives/items/" +ct-full-item-id+)))
    (list* (list :get "/api/v1/accounts/status" "accounts.getStatus")
          (list :get "/api/v1/accounts/session" "accounts.getSession")
          (list :get "/api/v1/accounts/audit" "accounts.getAudit")
          (list :put +ct-full-state+ "accounts.replaceState")
          (list :post "/api/v1/accounts/sessions" "accounts.createSession")
          (list :delete +ct-full-administrator+ "accounts.removeAdministrator")
          (list :get "/api/v1/archives/items" "archives.listItems")
          (list :post "/api/v1/archives/items" "archives.createItem")
          (list :get item "archives.getItem")
          (list :put item "archives.replaceItem")
          (list :get "/api/v1/archives/caller" "archives.getCaller")
          (list :post "/api/v1/archives/saved-items" "archives.saveItem")
          (list :get "/api/v1/reader/feeds" "reader.listFeeds")
          (list :get "/api/v1/weather/current?latitude=35.6&longitude=139.7"
                "weather.getCurrent")
          (ctf-administrative-operations))))

(alexandria:define-constant +ct-full-tag+ "\"tag\""
  :test #'string=
  :documentation "A well-formed entity tag of no item, for requests refused
before the item is read.")

(defun ctf-request-of (method operation-id)
  "The headers and body of a good request of METHOD and OPERATION-ID, as two values: the
credential that every operation takes, an administrator's session, with its Origin for an unsafe
method, and for a body its media type and, for a
replacement, an If-Match that names no item's tag."
  (case method
    (:post (values (ct-post-headers (ct-session :admin? t) (ct-origin))
                   (values (ctf-bodies operation-id))))
    (:put (values (ct-post-headers (ct-session :admin? t) (ct-origin)
                                   (cons "If-Match" +ct-full-tag+))
                  (values (ctf-bodies operation-id))))
    (:delete (values (list (ct-session :admin? t) (ct-origin)) nil))
    (t (values (list (ct-session :admin? t)) nil))))

(defun ctf-with-query (target query)
  "TARGET with the parameter text QUERY added to it."
  (concatenate 'string target (if (find #\? target) "&" "?") query))

(defun ctf-items-operations ()
  "The operations of the ordinary items, of CTF-OPERATIONS."
  (remove-if-not (lambda (entry)
                   (member (third entry)
                           '("archives.listItems" "archives.createItem" "archives.getItem"
                             "archives.replaceItem")
                           :test #'string=))
                 (ctf-operations)))

(defun ctf-anonymous-items! (recorder port)
  "The 401 of each operation of the ordinary items for a request with no credential."
  (dolist (entry (ctf-items-operations))
    (destructuring-bind (method target id) entry
      (multiple-value-bind (headers body) (ctf-request-of method id)
        (ct-check! recorder port method target 401 id
                   :headers (remove "Cookie" headers :key #'car :test #'string=)
                   :body body)))))

(defun ctf-before-handler! (recorder port)
  "Every refusal made before the handler of every operation of the fakes, but
transport's and the gate's."
  (mapc (lambda (entry)
          (destructuring-bind (method target id) entry
            (multiple-value-bind (headers body) (ctf-request-of method id)
              (ct-check! recorder port method (ctf-with-query target "a=%zz") 400 id
                         :headers headers :body body)
              (ct-check! recorder port method (ctf-with-query target "colour=red") 422 id
                         :headers headers :body body)
              (ct-check! recorder port method target 406 id
                         :headers (cons (cons "Accept" "text/html") headers) :body body)
              (ct-check! recorder port method target 413 id
                         :headers (append headers (list (cons "Content-Length" "99999999"))))
              ;; getStatus's own 500 is made by CTF-NOT-READY!, by a closed pool
              (unless (string= id "accounts.getStatus")
                ;; arranged: no client can cause it at will, for each of the
                ;; other sixteen operations of the fakes
                (ct-check! recorder port method target 500 id
                           :headers (append headers
                                            (list (cons +ct-server-status-header+ "1")))
                           :body body)))))
        (ctf-operations))
  (mapc (lambda (entry)
          (destructuring-bind (method target id) entry
            (when (member method '(:post :put))
              (ct-check! recorder port method target 415 id
                         :headers (list (cons "Content-Type" "text/plain") (cons "If-Match" +ct-full-tag+))
                         :body "hello")
              (ct-check! recorder port method target 400 id
                         :headers (ct-post-headers (ct-session) (ct-origin)
                                                   (cons "If-Match" +ct-full-tag+))
                         :body "{")
              ;; an empty title, for one: the service refuses it, and the
              ;; document's schema does too (the judgement of a 422)
              (ct-check! recorder port method target 422 id
                         :headers (ct-post-headers (ct-session) (ct-origin)
                                                   (cons "If-Match" +ct-full-tag+))
                         :body (nth-value 1 (ctf-bodies id))))))
        (ctf-operations))
  (ct-check! recorder port :get "/api/v1/accounts/session" 401 "accounts.getSession")
  (ct-check! recorder port :get "/api/v1/accounts/audit" 401 "accounts.getAudit")
  (ct-check! recorder port :get "/api/v1/archives/caller" 401 "archives.getCaller")
  (ctf-anonymous-items! recorder port)
  ;; stage 1's refusals of a known caller: a token where a session is asked
  ;; for, administrator or not, and either kind without the permission
  (dolist (row (list (list "session" "getSession" (ct-authorization))
                     (list "session" "getSession" (ct-authorization :admin? t))
                     (list "audit" "getAudit" (ct-authorization))
                     (list "audit" "getAudit" (ct-session))))
    (destructuring-bind (path id credential) row
      (ct-check! recorder port :get (concatenate 'string "/api/v1/accounts/" path) 403
                 (concatenate 'string "accounts." id) :headers (list credential)))))

(alexandria:define-constant +ct-full-owner-id+ "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5e"
  :test #'string=
  :documentation "The subject whose items CTF-ARCHIVES! makes: another than the fixture's,
whose requests of a minute the rest of the suite spends.")

(defun ctf-owner ()
  "The header of an API token of +CT-FULL-OWNER-ID+."
  (cons "Authorization" (st-bearer +ct-full-owner-id+)))

(defun ctf-next-cursor (recorder port target)
  "GET TARGET, a page of the list: the number of its items and the next cursor
or :NULL."
  (multiple-value-bind (status operation findings headers octets)
      (ct-send! recorder port :get target :headers (list (ctf-owner)))
    (declare (ignore headers))
    (is eql 200 status "~A" target)
    (is equal "archives.listItems" operation)
    (is equal '() (ct-findings-text findings) "~A" target)
    (let ((page (konbini.lib.json:parse-json octets)))
      (values (length (oa-at page "items"))
              (oa-at page "page" "next_cursor")))))

(defun ctf-create! (recorder port title)
  "Create the item TITLE: its path and its entity tag."
  (let ((headers (ct-check! recorder port :post "/api/v1/archives/items" 201
                            "archives.createItem"
                            :headers (ct-post-headers (ctf-owner))
                            :body (format nil "{\"title\":~S}" title))))
    (values (cdr (assoc "location" headers :test #'string=))
            (cdr (assoc "etag" headers :test #'string=)))))

(defun ctf-archives! (recorder port)
  "The one resource: list, create, read and replace, with their refusals."
  (multiple-value-bind (items next)
      (ctf-next-cursor recorder port "/api/v1/archives/items")
    (is = 0 items)
    (is eq :null next))
  (multiple-value-bind (first tag) (ctf-create! recorder port "one")
    (let ((second (ctf-create! recorder port "two"))
          (absent (concatenate 'string "/api/v1/archives/items/" +ct-full-item-id+)))
      (ctf-create! recorder port "three")
      (true (and first second) "a 201 names what it made")
      (ct-check! recorder port :post "/api/v1/archives/items" 409 "archives.createItem"
                 :headers (ct-post-headers (ctf-owner)) :body "{\"title\":\"one\"}")
      (multiple-value-bind (items next)
          (ctf-next-cursor recorder port "/api/v1/archives/items?limit=2")
        (is = 2 items)
        (true (stringp next) "a cursor to the next page")
        (when (stringp next)
          (multiple-value-bind (more after)
              (ctf-next-cursor recorder port
                                   (format nil "/api/v1/archives/items?limit=2&cursor=~A" next))
            (is = 1 more)
            (is eq :null after))))
      ;; any string is a cursor to the document
      (ct-check! recorder port :get "/api/v1/archives/items?cursor=nonsense" 422
                 "archives.listItems" :headers (list (ctf-owner)) :expect-request :unjudged)
      (ct-check! recorder port :get first 200 "archives.getItem"
                 :headers (list (ctf-owner)))
      (ct-check! recorder port :head first 200 "archives.getItem"
                 :headers (list (ctf-owner)))
      (ct-check! recorder port :get first 304 "archives.getItem"
                 :headers (list (ctf-owner) (cons "If-None-Match" tag)))
      (ct-check! recorder port :get absent 404 "archives.getItem"
                 :headers (list (ctf-owner)))
      (ct-check! recorder port :put first 428 "archives.replaceItem"
                 :headers (ct-post-headers (ctf-owner)) :body "{\"title\":\"uno\"}")
      (ct-check! recorder port :put first 412 "archives.replaceItem"
                 :headers (ct-post-headers (ctf-owner) (cons "If-Match" "\"stale\""))
                 :body "{\"title\":\"uno\"}")
      (ct-check! recorder port :put absent 404 "archives.replaceItem"
                 :headers (ct-post-headers (ctf-owner) (cons "If-Match" +ct-full-tag+))
                 :body "{\"title\":\"uno\"}")
      (ct-check! recorder port :put first 409 "archives.replaceItem"
                 :headers (ct-post-headers (ctf-owner) (cons "If-Match" tag))
                 :body "{\"title\":\"two\"}")
      (ct-check! recorder port :put first 200 "archives.replaceItem"
                 :headers (ct-post-headers (ctf-owner) (cons "If-Match" tag))
                 :body "{\"title\":\"uno\"}")))
  (ctf-bounds! recorder port))

(defun ctf-keyed! (recorder port)
  "The creation that takes an idempotency key: the first use, its replay, the key used
for another request, a key that is none, and no key at all."
  (flet ((save (status body &rest headers)
           (ct-check! recorder port :post "/api/v1/archives/saved-items" status
                      "archives.saveItem"
                      :headers (apply #'ct-post-headers (ct-session) (ct-origin) headers)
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
               :headers (ct-post-headers (ct-session) (ct-origin) (key "k 1"))
               :body "{\"title\":\"unkeyed\"}")))

(defun ctf-bounds! (recorder port)
  "The edges of what the document says is accepted: each side of the title's
bound, a member it does not name and the member it requires."
  (flet ((create (status body)
           (ct-check! recorder port :post "/api/v1/archives/items" status "archives.createItem"
                      :headers (ct-post-headers (ctf-owner)) :body body)))
    (create 201 (format nil "{\"title\":\"~A\"}" (make-string 200 :initial-element #\x)))
    (create 422 (format nil "{\"title\":\"~A\"}" (make-string 201 :initial-element #\y)))
    (create 422 "{\"title\":\"u\",\"extra\":1}")
    (create 422 "{\"note\":\"n\"}")))

(defun ctf-state! (recorder port)
  "The state of a subject: what a token may not ask is 403, with or without an
If-Match, and what it may is served."
  (flet ((put-state (status credential body &key (target +ct-full-state+) tag?)
           (ct-check! recorder port :put target status "accounts.replaceState"
                      :headers (apply #'ct-post-headers
                                      (append credential
                                              (and tag? (list (cons "If-Match" +ct-full-tag+)))))
                      :body body)))
    (let ((token (list (ct-authorization)))
          (session (list (ct-session) (ct-origin)))
          (own (format nil "/api/v1/accounts/subjects/~A/state" +fixture-subject-id+))
          (active "{\"state\":\"active\"}")
          (disabled "{\"state\":\"disabled\"}"))
      (put-state 401 '() active :tag? t)
      (put-state 403 token active)
      (put-state 403 token active :tag? t)
      (put-state 403 token disabled :target own :tag? t)
      (put-state 400 token "{")
      (put-state 428 token disabled)
      (put-state 200 token disabled :tag? t)
      (put-state 428 session active :target own)
      (put-state 200 session active :target own :tag? t))))

(defun ctf-administrator! (recorder port)
  "The end of a role: a 204 that carries an entity tag, held to the document, and
the 409 of the service's own problem."
  (flet ((end (status target &rest headers)
           (ct-check! recorder port :delete target status "accounts.removeAdministrator"
                      :headers headers)))
    (end 401 +ct-full-administrator+)
    (true (cdr (assoc "etag" (end 204 +ct-full-administrator+ (ct-session) (ct-origin)) :test #'string=)))
    (end 409 (format nil "/api/v1/accounts/subjects/~A/administrator"
                     konbini.service.fake-koseki.http:*sole-administrator-id*)
         (ct-session) (ct-origin))))

(defun ctf-administration! (recorder port)
  "The administrative operations: 401 to nobody, 403 to either kind of principal
without the permission, and to an administrator each's success, with the 409 whose
problem the ordinary fragment of accounts declares."
  (dolist (entry (ctf-administrative-operations))
    (destructuring-bind (method target id) entry
      (ct-check! recorder port method target 401 id)
      (dolist (credential (list (ct-session) (ct-authorization)))
        (ct-check! recorder port method target 403 id :headers (list credential (ct-origin))))))
  (flet ((administered (status method target id credential)
           (ct-check! recorder port method target status id
                      :headers (list credential (ct-origin)))))
    (administered 200 :get "/api/v1/admin/accounts/session" "accounts.getAdministratorSession"
                  (ct-session :admin? t))
    ;; an administrator's token, where a session is asked for
    (administered 403 :get "/api/v1/admin/accounts/session" "accounts.getAdministratorSession"
                  (ct-authorization :admin? t))
    (dolist (credential (list (ct-session :admin? t) (ct-authorization :admin? t)))
      (administered 200 :get "/api/v1/admin/archives/item-count" "archives.countItems" credential)
      (administered 204 :delete +ct-full-administered+ "accounts.deleteSubject" credential)
      (administered 409 :delete (format nil "/api/v1/admin/accounts/subjects/~A"
                                        konbini.service.fake-koseki.http:*sole-administrator-id*)
                    "accounts.deleteSubject" credential))))

(defun ctf-sign-in! (recorder port)
  "The sign-in of an anonymous client: its 200 and 401, and the 429 of its spent
budget, which comes before the validation and says how long to wait."
  (flet ((sign-in (status body)
           (ct-check! recorder port :post "/api/v1/accounts/sessions" status
                      "accounts.createSession" :headers (ct-post-headers) :body body)))
    (let ((good (ctf-bodies "accounts.createSession"))
          (wrong "{\"login_name\":\"ada\",\"password\":\"no\"}"))
      ;; none of these is counted
      (dotimes (index 4)
        (sign-in 200 good)
        (sign-in 400 "{")
        (sign-in 400 "{\"password\":\"no\"}")
        (sign-in 422 "{\"login_name\":\"ada\"}"))
      (dotimes (index 3)
        (sign-in 401 wrong))
      (dolist (body (list good wrong "{\"login_name\":\"ada\"}"))
        (let ((wait (cdr (assoc "retry-after" (sign-in 429 body) :test #'string=))))
          (true (<= 1 (parse-integer (or wait "0")) 60) "Retry-After is ~S" wait))))))

(defun ctf-successes! (recorder port)
  "The success of each operation of the other three fakes."
  (ct-check! recorder port :get "/api/v1/accounts/status" 200 "accounts.getStatus")
  (ct-check! recorder port :get "/api/v1/accounts/session" 200 "accounts.getSession"
             :headers (list (ct-session)))
  ;; a token is served where the policy allows its principal
  (dolist (credential (list (ct-authorization :admin? t) (ct-session :admin? t)))
    (ct-check! recorder port :get "/api/v1/accounts/audit" 200 "accounts.getAudit"
               :headers (list credential)))
  (dolist (credential (list (ct-authorization) (ct-session)))
    (ct-check! recorder port :get "/api/v1/archives/caller" 200 "archives.getCaller"
               :headers (list credential)))
  (ct-check! recorder port :get "/api/v1/reader/feeds" 200 "reader.listFeeds")
  (ct-check! recorder port :get "/api/v1/weather/current?latitude=35.6&longitude=139.7" 200
             "weather.getCurrent")
  ;; the edges of the place: accepted at 90 and 180, refused past 90, and
  ;; longitude is required
  (ct-check! recorder port :get "/api/v1/weather/current?latitude=90&longitude=180" 200
             "weather.getCurrent")
  (ct-check! recorder port :get "/api/v1/weather/current?latitude=91&longitude=0" 422
             "weather.getCurrent")
  (ct-check! recorder port :get "/api/v1/weather/current?latitude=1" 422
             "weather.getCurrent"))

(defun ctf-routing! (recorder port)
  "404 and 405 from routing, and no route under a provider's identifier."
  (ct-check! recorder port :get "/api/v1/archives/nothing" 404 nil)
  (ct-check! recorder port :get "/api/v1/fake-akaibu/items" 404 nil)
  (ct-check! recorder port :delete "/api/v1/archives/items" 405 nil)
  (dolist (path '("" "/accounts" "/archives" "/reader" "/session" "/archives/items"
                  "/accounts/subjects"))
    (ct-check! recorder port :get (concatenate 'string "/api/v1/admin" path) 404 nil))
  (flet ((allowed (method target)
           (cdr (assoc "allow" (ct-check! recorder port method target 405 nil)
                       :test #'string=))))
    (is equal "GET, HEAD" (allowed :post "/api/v1/admin/archives/item-count"))
    (is equal "DELETE" (allowed :get +ct-full-administered+))))

(defun ctf-gate! (recorder application port)
  "The 503 of every operation of the fakes from a full admission gate. The gate
is filled by a creation whose body is yet to come."
  (let ((body "{\"title\":\"held\"}"))
    (ct-held!
     recorder application port :post "/api/v1/archives/items" "archives.createItem"
     (lambda ()
       (ct-gate-refusals! recorder port (ctf-operations) #'ctf-request-of)
       (lambda () nil))
     :headers (ct-post-headers (ctf-owner) (cons "Content-Length" (princ-to-string (length body))))
     :rest body
     :status 201)))

(defun ctf-rate-limit! (recorder port target operation-id &optional (method :get))
  "The 429 of the authenticated operation OPERATION-ID at TARGET: its subject's
window filled."
  (let ((limited (serapeum:nlet next ((sent 0))
                   (multiple-value-bind (status id findings)
                       (multiple-value-bind (headers body) (ctf-request-of method operation-id)
                         (ct-send! recorder port method target :headers headers :body body))
                     (cond ((eql status 429)
                            (is equal operation-id id)
                            (is equal '() (ct-findings-text findings))
                            t)
                           ((< sent 80) (next (1+ sent)))
                           (t nil))))))
    (true limited "no 429 in 80 requests of a limit of 60")))

(defun ctf-not-ready! (recorder application port)
  "The 503 of readiness and of getStatus, which waits for a connection and gets
none, while the one connection of the required service's pool is taken; then the
500 of getStatus, whose pool is closed. Both are arranged: no request of the
fakes holds a connection or closes a pool, so the test does both to the
service's own pool, an internal slot. The handler really signals each
condition."
  (let ((pool (konbini.service.fake-koseki::%pool
               (spine-service application "fake-koseki"))))
    (konbini.lib.sqlite:with-pooled-connection (connection pool)
      (declare (ignore connection))
      (ct-check! recorder port :get "/health/ready" 503 "operational.ready")
      (ct-check! recorder port :get "/api/v1/accounts/status" 503 "accounts.getStatus"))
    (konbini.lib.sqlite:close-pool! pool)
    (ct-check! recorder port :get "/api/v1/accounts/status" 500 "accounts.getStatus")))

(defun ctf-degraded! (recorder application port)
  "The 200 of readiness that says degraded, held to the document: the required
service's pool has lost a connection, which the test breaks."
  (rd-lose-connection! (konbini.service.fake-koseki::%pool
                        (spine-service application "fake-koseki")))
  (multiple-value-bind (status operation findings headers octets)
      (ct-send! recorder port :get "/health/ready")
    (declare (ignore headers))
    (is eql 200 status)
    (is equal "operational.ready" operation)
    (is equal '() (ct-findings-text findings))
    (is eq :true (oa-at (konbini.lib.json:parse-json octets) "degraded"))))

(defun ctf-busy! (recorder application port path)
  "The 503 of the three writes of fake-akaibu from a busy database, PATH, which a
second connection holds; not arranged: each handler's own write waits the busy
timeout out. The test lowers that timeout (BZ-SHORTEN!)."
  (multiple-value-bind (item tag) (ctf-create! recorder port "before")
    (bz-shorten! application)
    (bz-call-holding-write!
     path
     (lambda ()
       (ct-check! recorder port :post "/api/v1/archives/items" 503 "archives.createItem"
                  :headers (ct-post-headers (ctf-owner)) :body "{\"title\":\"a\"}")
       ;; the gate only reads, and passes
       (ct-check! recorder port :post "/api/v1/archives/saved-items" 503 "archives.saveItem"
                  :headers (ct-post-headers (ct-session) (ct-origin)
                                            (cons "Idempotency-Key" "k"))
                  :body "{\"title\":\"a\"}")
       (ct-check! recorder port :put item 503 "archives.replaceItem"
                  :headers (ct-post-headers (ctf-owner) (cons "If-Match" tag))
                  :body "{\"title\":\"b\"}")))))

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
                                    (archives-name "fake-akaibu"))
  "Call FUNCTION with a started full application whose two databases are new
files under DIRECTORY, migrated, with a real listener and its port, the
configuration PAIRS set besides. ON-EVENT is the application's event function and
AUTHENTICATOR that of CT-CALL-WITH-SERVED-APPLICATION.
MAKE-PROFILE answers the profile, which has fake-koseki and an archives
provider named ARCHIVES-NAME that owns the second database, or none when
ARCHIVES-NAME is NIL."
  (let ((koseki (ctf-migrate! directory "koseki"
                                  (konbini.service.fake-koseki:fake-koseki-registry)))
        (akaibu (and archives-name
                     (ctf-migrate! directory "akaibu"
                                   (konbini.service.fake-akaibu:fake-akaibu-registry)))))
    (ct-call-with-served-application
     (funcall make-profile)
     (lambda (port)
       (let ((variables
               (mapcar (lambda (pair)
                         (cons (konbini.lib.config:environment-name (car pair)) (cdr pair)))
                       (append
                        (list (cons "fake-koseki.database.path" koseki)
                              (cons "application.listener.port" (princ-to-string port)))
                        (and archives-name
                             (list (cons (concatenate 'string archives-name ".database.path")
                                         akaibu)))
                        (st-allowing-insecure pairs)))))
         (st-assemble-profile-configuration (funcall make-profile)
                                         :reader (lambda () variables))))
     function :on-event on-event :authenticator authenticator)))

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

(define-test an-api-token-on-a-session-only-operation-is-403-and-the-document-offers-none
  ;; The starting test of Phase 3, WP6.
  (call-with-spine-directory
   (lambda (directory)
     (ctf-call-with-application
      (ctf-directory directory "session") '()
      (lambda (application port)
        (declare (ignore application))
        (let ((recorder (make-ct-recorder :document (ct-document port))))
          (ct-check! recorder port :get "/api/v1/accounts/session" 403 "accounts.getSession"
                     :headers (list (ct-authorization)))
          (ct-check! recorder port :get "/api/v1/accounts/session" 200 "accounts.getSession"
                     :headers (list (ct-session)))
          (is equal '(("sessionCookie"))
              (ctf-security-of (ct-recorder-document recorder) "accounts.getSession"))
          (is equal '(("sessionCookie") ("bearerToken"))
              (ctf-security-of (ct-recorder-document recorder) "accounts.getAudit"))))))))

(define-test every-answer-of-the-full-profile-holds-to-the-document-and-the-ledger-covers-it
  (call-with-spine-directory
   (lambda (directory)
     (let ((recorder nil))
       (ctf-call-with-application
        (ctf-directory directory "gate")
        '(("application.request.max-in-flight" . "1")
          ("application.rate-limit.requests-per-minute" . "60"))
        (lambda (application port)
          (setf recorder (make-ct-recorder :document (ct-document port)))
          (ct-operational! recorder port)
          (ctf-before-handler! recorder port)
          (ctf-successes! recorder port)
          (ctf-state! recorder port)
          (ctf-administrator! recorder port)
          (ctf-administration! recorder port)
          (ctf-sign-in! recorder port)
          (ctf-archives! recorder port)
          (ctf-keyed! recorder port)
          (ctf-routing! recorder port)
          (ctf-gate! recorder application port)
          (ctf-rate-limit! recorder port "/api/v1/accounts/session" "accounts.getSession")
          (ctf-rate-limit! recorder port "/api/v1/accounts/audit" "accounts.getAudit")
          (ctf-rate-limit! recorder port "/api/v1/archives/caller" "archives.getCaller")
          (dolist (entry (ctf-items-operations))
            (destructuring-bind (method target id) entry
              (ctf-rate-limit! recorder port target id method)))
          (ctf-rate-limit! recorder port "/api/v1/archives/saved-items" "archives.saveItem"
                           :post)
          (ctf-rate-limit! recorder port +ct-full-state+ "accounts.replaceState" :put)
          (ctf-rate-limit! recorder port +ct-full-administrator+ "accounts.removeAdministrator"
                           :delete)
          (dolist (entry (ctf-administrative-operations))
            (destructuring-bind (method target id) entry
              (ctf-rate-limit! recorder port target id method)))
          (ctf-degraded! recorder application port)))
       (ctf-call-with-application
        (ctf-directory directory "pool")
        '(("fake-koseki.database.pool-size" . "1")
          ("fake-koseki.database.checkout-timeout-ms" . "200")
          ("fake-koseki.database.readiness-timeout-ms" . "200")
          ("fake-akaibu.database.pool-size" . "1"))
        (lambda (application port)
          (ctf-not-ready! recorder application port)
          (ctf-busy! recorder application port
                     (concatenate 'string directory "pool/akaibu.db"))))
       (ctf-call-with-application
        (ctf-directory directory "plain")
        '(("application.transport.allow-insecure" . "false"))
        (lambda (application port)
          (declare (ignore application))
          (ct-insecure! recorder port (ctf-operations) #'ctf-request-of)))
       ;; ADR 0003: no provider's name in any answer, headers or body
       (true (plusp (ct-recorder-scanned recorder)))
       (is equal '()
           (remove-duplicates (ct-recorder-leaks recorder) :test #'equal)
           "a provider's name in an answer")
       (is equal '()
           (ct-findings-text
            (konbini.lib.openapi:ledger-findings
             (ct-recorder-document recorder) (ct-recorder-observations recorder)
             :exemptions +ct-full-ledger-exemptions+)))))))

;;; The judgement of a request (ADR 0008 AC 10: the document says what is
;;; accepted, and the suite holds what it sends to that)

(defun ctf-recorder ()
  (make-ct-recorder :document (compose-profile-document
                               (konbini.app.full:make-full-profile)
                               '(:fake-koseki :fake-akaibu :fake-shimbun :fake-tenki)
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
