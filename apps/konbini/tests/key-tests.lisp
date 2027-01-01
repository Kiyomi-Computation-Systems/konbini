(in-package #:konbini.app.tests)

;;;; Helpers of this file are prefixed KY-. It uses BD- of boundary-tests, ADM- of
;;;; administration-tests and ST-AUTHENTICATE.
;;;;
;;;; The Idempotency-Key header at the application (ADR 0003, "Idempotency and
;;;; retries"; Phase 3 plan, WP14): stages that do not fit the declaration end the
;;;; start, and what a client sends is judged, handed on and never shown.

(defvar *ky-keys* '() "The keys that the gate of KY-PROFILE was given, newest first.")

(defvar *ky-seen* '()
  "(FUNCTION . HEADERS) of each function of KY-PROFILE, newest first: the headers of the
request value it was given.")

(defun ky-see! (function request)
  (sb-ext:atomic-push (cons function (getf request :headers)) (symbol-value '*ky-seen*)))

(defparameter *ky-marker* "zqmarkerqz"
  "A part of every key these tests search for.")

(defun ky-gate (context request input octets key)
  (declare (ignore context input octets))
  (ky-see! :gate request)
  (sb-ext:atomic-push key (symbol-value '*ky-keys*))
  (values :pass :keyed))

(defun ky-handler (context request input &rest more)
  "An answer that shows what the handler was given in the place of the gate's value."
  (declare (ignore context input))
  (ky-see! :handler request)
  (list 200 '() (konbini.lib.json:json-object-from-alist
                 (list (cons "given" (format nil "~(~S~)" more))))))

(defun ky-validate (context request body)
  (declare (ignore context))
  (ky-see! :validate request)
  (values :pass body))

(defun ky-profile (&key (declared :accepted) (gate #'ky-gate))
  "A profile of one service: POST /keyed, whose manifest declares DECLARED of a key and
whose stages have GATE, and POST /open, which takes no key."
  (make-profile
   :id :bd
   :services
   (list (make-service-spec
          :id :bd :required? t :default-enabled? t
          :constructor (lambda (&rest arguments &key &allow-other-keys)
                         (apply #'dp-make-service arguments))
          :capabilities
          (list (make-test-capability
                 :id :bd :default-mount "/api/v1/bd"
                 :manifest
                 (lambda ()
                   (list :operations
                         (list (bd-operation "keyed" :post "/keyed" :authentication :required
                                             :facts (list :idempotency-key declared)
                                             :stages (list :idempotency-gate gate
                                                           :validate #'ky-validate
                                                           :handler #'ky-handler))
                               (bd-operation "open" :post "/open" :authentication :required
                                             :stages (list :validate #'ky-validate
                                                           :handler #'ky-handler)))))))))))

(defun ky-post (path &rest header-lines)
  "The text of a POST to PATH of an API token, with HEADER-LINES."
  (apply #'bd-lines (format nil "POST /api/v1/bd~A HTTP/1.1" path) "Host: h"
         "Content-Length: 0"
         (format nil "~A: ~A" (car (ct-authorization)) (cdr (ct-authorization)))
         header-lines))

(define-test key-stages-that-differ-from-the-declaration-end-the-start
  (dolist (row (list (list '(:gate nil) "it takes an idempotency key and its stages have no gate")
                     (list '(:declared :none)
                           "its stages have an idempotency gate and it takes no key")))
    (destructuring-bind (arguments text) row
      (multiple-value-bind (failures report) (adm-refusal (apply #'ky-profile arguments))
        (is equal '(("bd" . "routes_invalid")) failures)
        (true (search (concatenate 'string "operation bd.keyed: " text) report) "~A" report))))
  (adm-call (ky-profile) (lambda (application state events)
                           (declare (ignore application events))
                           (is eq :running state))))

(define-test key-what-a-client-sends-is-judged-and-handed-on
  (setf *ky-keys* '())
  (bd-with (port world application :profile (ky-profile) :authenticator #'st-authenticate)
    (flet ((given (path &rest lines)
             (multiple-value-bind (status headers body) (bd-send port (apply #'ky-post path lines))
               (declare (ignore headers))
               (is eql 200 status "~S ~A" lines body)
               (bd-member body "given"))))
      (is equal "(:keyed)" (given "/keyed" "Idempotency-Key: k-1"))
      (is equal "(:keyed)" (given "/keyed" "idempotency-key:   k-2  "))
      ;; two lines are one value, joined as it is judged
      (is equal "(:keyed)" (given "/keyed" "Idempotency-Key: a" "Idempotency-Key: b"))
      (is equal '("a,b" "k-2" "k-1") *ky-keys*)
      (is equal "(nil)" (given "/keyed"))
      (dolist (line '("Idempotency-Key: k" "Idempotency-Key: a b" "Idempotency-Key:"))
        (is equal "nil" (given "/open" line)))
      (is = 3 (length *ky-keys*))
      (dolist (value (list "" "a b" (string (code-char #x7F)) (string (code-char #xE9))
                           (make-string 129 :initial-element #\k)))
        (let ((body (nth-value 1 (bd-problem port 422 "validation_error"
                                             (ky-post "/keyed" (format nil "Idempotency-Key: ~A"
                                                                       value))))))
          (true (search "\"location\":\"header\"" body) "~A" body)
          (true (search "\"parameter\":\"Idempotency-Key\"" body) "~A" body)))
      ;; two lines whose joined value is too long, each of which is a key
      (let ((line (format nil "Idempotency-Key: ~A" (make-string 64 :initial-element #\k))))
        (bd-problem port 422 "validation_error" (ky-post "/keyed" line line)))
      (is = 3 (length *ky-keys*)))))

(define-test key-the-header-reaches-no-function-of-a-service
  (bd-with (port world application :profile (ky-profile) :authenticator #'st-authenticate)
    (dolist (row '(("/keyed" "k-1" (:handler :gate :validate) ("k-1"))
                   ("/open" "k-1" (:handler :validate) ())
                   ("/open" "a b" (:handler :validate) ())
                   ;; its validator runs, though the key is none
                   ("/keyed" "a b" (:validate) ())))
      (destructuring-bind (path key functions keys) row
        (setf *ky-keys* '() *ky-seen* '())
        (bd-send port (ky-post path (format nil "Idempotency-Key: ~A" key) "X-Kept: yes"))
        (is equal functions (mapcar #'car *ky-seen*) "~S" row)
        (is equal keys *ky-keys*)
        (dolist (seen *ky-seen*)
          (is equal "yes" (cdr (assoc "x-kept" (cdr seen) :test #'string=)))
          (is eq nil (assoc "idempotency-key" (cdr seen) :test #'string=)
              "~S saw the key at ~A" (car seen) path))))))

(define-test key-lines-that-the-server-leaves-apart-are-one-value
  ;; the server joins the lines of a name it knows, and this one is known only because a
  ;; keyword of its name is in the image: the application joins them in any case
  (setf *ky-keys* '())
  (bd-with (port world application :profile (ky-profile) :authenticator #'st-authenticate)
    (flet ((status (&rest values)
             (first (handle-request!
                     application :post "/api/v1/bd/keyed" :peer-address "192.0.2.4"
                     :headers (list* (cons "authorization" (cdr (ct-authorization)))
                                     (mapcar (lambda (value) (cons "idempotency-key" value))
                                             values))))))
      (is eql 200 (status "a" "b"))
      (is equal '("a,b") *ky-keys*)
      (is eql 422 (status "a" "b c"))
      (is eql 422 (status (make-string 64 :initial-element #\k)
                          (make-string 64 :initial-element #\k)))
      (is equal '("a,b") *ky-keys*))))

(define-test key-the-text-is-in-no-answer-and-no-event
  (setf *ky-keys* '())
  (bd-with (port world application
            :profile (ky-profile
                      :gate (lambda (context request input octets key)
                              (declare (ignore context request input octets))
                              (if (search "good" key)
                                  (values :pass :keyed)
                                  ;; a fault of the service, reported as an event
                                  (konbini.lib.http:make-validation-issue key key key))))
            :authenticator #'st-authenticate)
    (dolist (row '(("good ~A" 422) ("good-~A" 200) ("bad-~A" 500)))
      (destructuring-bind (form status) row
        (multiple-value-bind (answered headers body raw)
            (bd-send port (ky-post "/keyed"
                                   (format nil "Idempotency-Key: ~?" form (list *ky-marker*))))
          (declare (ignore headers body))
          (is eql status answered)
          (false (search *ky-marker* raw) "the answer ~D shows the key" status))))
    (true (consp (bd-events world "request_failed")))
    (true (<= 3 (bd-completed world)))
    (false (search *ky-marker* (format nil "~S" (fk-reported world)))
           "an event shows the key")))

;;; The parameter that every keyed operation refers to, and the rule for a key

(define-test key-the-shared-parameter-says-what-the-library-judges
  (let* ((document (compose-profile-document (konbini.app.full:make-full-profile)
                                             '(:koseki :fake-akaibu) "0.0.0-dev"))
         (parameter (oa-at document "components" "parameters" "IdempotencyKey")))
    (is equal "Idempotency-Key" (oa-at parameter "name"))
    (is equal "header" (oa-at parameter "in"))
    (is eq :false (oa-at parameter "required"))
    (dolist (key (list* "" "a b" "a,b" (string (code-char #xE9)) (format nil "a~%")
                        (append (mapcar (lambda (length) (make-string length :initial-element #\k))
                                        '(1 2 127 128 129))
                                (mapcar (lambda (code) (string (code-char code)))
                                        (alexandria:iota 128 :start 1)))))
      (is eq (konbini.lib.http.idempotency-key:idempotency-key? key)
          (null (konbini.lib.openapi:validate
                 document "/components/parameters/IdempotencyKey/schema" key :fragment))
          "~S" (map 'list #'char-code (subseq key 0 (min 3 (length key))))))))

;;; archives.saveItem over the full profile, as a client sees it

(alexandria:define-constant +ky-other-subject+ "0190f5a1-7c3e-7b21-9d44-3f6a2b1c8e5e"
  :test #'string=)

(defun ky-save (port credential key body)
  "Send one keyed creation: the status, the headers and the text of the body."
  (hc-parse-response
   (hc-exchange port
                (ct-request-text
                 :post "/api/v1/archives/saved-items"
                 (ct-post-headers
                  credential (cons "Idempotency-Key" key)
                  (cons "Content-Length"
                        (princ-to-string
                         (length (sb-ext:string-to-octets body :external-format :utf-8)))))
                 body)
                :timeout 30)))

(defun ky-headers (headers &rest names)
  (mapcar (lambda (name) (cdr (assoc name headers :test #'string=))) names))

(defun ky-count (directory-path sql)
  "The number that SQL reads in the archives' database beside DIRECTORY-PATH, the path of
Koseki's."
  (let ((connection (konbini.lib.sqlite:open-connection!
                     (namestring (merge-pathnames "akaibu.db" directory-path)) :verifier)))
    (unwind-protect (values (konbini.lib.sqlite:query-value connection sql))
      (konbini.lib.sqlite:close-connection! connection))))

(define-test key-a-replay-is-the-first-answer-but-for-its-request-identifier
  (au-call-with-full
   (lambda (application port events path)
     (declare (ignore application events path))
     (flet ((save () (multiple-value-list
                      (ky-save port (au-bearer) "k" "{\"title\":\"café 書店\",\"note\":\"ü\"}"))))
       (destructuring-bind (status headers body) (save)
         (is eql 201 status)
         (true (search "café 書店" body) "~A" body)
         (let ((kept (ky-headers headers "location" "etag" "content-type" "cache-control")))
           (true (every #'stringp kept) "~S" kept)
           (destructuring-bind (again same-headers same-body) (save)
             (is eql 201 again)
             (is equal kept (ky-headers same-headers "location" "etag" "content-type"
                                        "cache-control"))
             (is equal body same-body)
             (let ((ids (append (ky-headers headers "x-request-id")
                                (ky-headers same-headers "x-request-id"))))
               (true (every #'konbini.lib.uuidv7:uuidv7? ids))
               (false (equal (first ids) (second ids)))))))))))

(define-test key-one-key-of-two-subjects-is-two-requests
  (au-call-with-full
   (lambda (application port events path)
     (declare (ignore events))
     (au-add-account! path +ky-other-subject+ "bob")
     (let* ((body "{\"title\":\"one\"}")
            (ada (au-bearer))
            (bob (first (ks-add-api-token! application path :subject +ky-other-subject+
                                                         :id "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c07"
                                                         :octet 8))))
       (flet ((save (credential)
                (multiple-value-bind (status headers body) (ky-save port credential "k" body)
                  (is eql 201 status "~A" body)
                  (append (ky-headers headers "location" "etag") (list body)))))
         (let ((of-ada (save ada)))
           ;; Ada's item changes before the retry: a replay is the answer that was given
           (is eql 200
               (hc-parse-response
                (hc-exchange port (ct-request-text
                                   :put (first of-ada)
                                   (ct-post-headers ada (cons "If-Match" (second of-ada)))
                                   "{\"title\":\"two\"}")
                             :timeout 30)))
           (let ((of-bob (save bob)))
             (false (equal (first of-ada) (first of-bob)) "Bob was given Ada's item")
             (is = 2 (ky-count path "SELECT count(*) FROM items"))
             (is = 2 (ky-count path "SELECT count(DISTINCT subject) FROM idempotency_records"))
             (is = 2 (ky-count path "SELECT count(*) FROM idempotency_records"))
             ;; each is answered with its own
             (is equal of-ada (save ada))
             (is equal of-bob (save bob))
             (is = 2 (ky-count path "SELECT count(*) FROM items")))))))))

;;; Two requests that both pass the gate: the second look, as a client sees it

(defvar *ky-rival* nil
  "NIL, or a list of the times the archives read the clock since it was set and a function
to call at the second: after the look of the gate, before the handler's transaction.")

(defun ky-tick! ()
  (when *ky-rival*
    (setf (first *ky-rival*) (1+ (first *ky-rival*)))
    (when (= 2 (first *ky-rival*))
      (let ((rival (second *ky-rival*)))
        (setf *ky-rival* nil)
        (funcall rival)))))

(defun ky-racing-manifest ()
  "The manifest of the archives, whose handlers read a clock that calls KY-TICK!."
  (list :operations
        (mapcar (lambda (operation)
                  (let ((factory (getf operation :handler-factory)))
                    (list* :handler-factory
                           (lambda (service context)
                             (let ((clock (getf context :wall-clock)))
                               (funcall factory service
                                        (list* :wall-clock (lambda ()
                                                             (ky-tick!)
                                                             (funcall clock))
                                               (alexandria:remove-from-plist
                                                context :wall-clock)))))
                           (alexandria:remove-from-plist operation :handler-factory))))
                (getf (konbini.service.fake-akaibu.http:fake-akaibu-manifest) :operations))))

(defun ky-racing-profile ()
  (sw-profile-with-archives
   (make-service-spec
    :id :fake-akaibu :database? t :depends-on '(:koseki)
    :migration-registry #'konbini.service.fake-akaibu:fake-akaibu-registry
    :constructor #'konbini.service.fake-akaibu:make-fake-akaibu
    :capabilities (list (make-capability-spec
                         :id :archives :default-mount "/api/v1/archives"
                         :manifest #'ky-racing-manifest
                         :fragment #'konbini.service.fake-akaibu.http:fake-akaibu-fragment))
    :declarations (konbini.service.fake-akaibu:fake-akaibu-declarations "fake-akaibu"))))

(defun ky-raced (rival-body body)
  "The answers, each (STATUS LOCATION BODY), of a creation with RIVAL-BODY that is made
between the gate and the handler of one with BODY, with the same key; that one's; and the
number of items."
  (let ((count nil) (first '()) (second '()))
    (call-with-spine-directory
     (lambda (directory)
       (ctf-call-with-application
        directory '()
        (lambda (application port)
          (declare (ignore application))
          (flet ((save (body)
                   (multiple-value-bind (status headers text)
                       (ky-save port (ct-authorization) "k" body)
                     (append (list status) (ky-headers headers "location") (list text)))))
            (setf *ky-rival* (list 0 (lambda () (setf first (save rival-body))))
                  second (save body)
                  *ky-rival* nil
                  count (ky-count (concatenate 'string directory "koseki.db")
                                  "SELECT count(*) FROM items"))))
        :make-profile #'ky-racing-profile)))
    (values first second count)))

(define-test key-the-second-look-replays-to-a-request-that-passed-the-gate
  (multiple-value-bind (rival answer items)
      (ky-raced "{\"title\":\"one\"}" "{\"title\":\"one\"}")
    (is eql 201 (first rival))
    (is equal rival answer)
    (is eql 1 items)))

(define-test key-the-second-look-refuses-another-request-that-passed-the-gate
  (multiple-value-bind (rival answer items)
      (ky-raced "{\"title\":\"one\"}" "{\"title\":\"two\"}")
    (is eql 201 (first rival))
    (is eql 409 (first answer))
    (is equal "idempotency_key_reused" (bd-member (third answer) "code"))
    (is eql 1 items)))
