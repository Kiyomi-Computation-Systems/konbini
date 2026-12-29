;;;; What the application answers on its listener, as pure decisions (ADR
;;;; 0007, "Liveness, readiness, and degradation" and "Request admission and
;;;; bounded shutdown"; ADR 0003, "API and operational planes" and "Problem
;;;; Details"). No I/O, no clock, no state: dispatch.lisp and listener.lisp are
;;;; the shell.
;;;;
;;;; A response is a list (STATUS HEADERS BODY): STATUS an integer, HEADERS a
;;;; property list of keyword names and string values as Clack takes it
;;;; (:CONTENT-TYPE, :CACHE-CONTROL, :RETRY-AFTER, :ALLOW, :WWW-AUTHENTICATE,
;;;; :ETAG, :X-REQUEST-ID), BODY
;;;; NIL, a string or an octet vector. Every function below returns a fresh
;;;; list.
;;;;
;;;; An error is told by a Problem body. The routes are the library's
;;;; (KONBINI.LIB.HTTP:ROUTE-TABLE, ADR 0003), mounted by the capability mounts
;;;; of the profile: see mounts.lisp and dispatch.lisp.

(in-package #:konbini.app)

(defparameter *operational-routes*
  '((:get "/health" "operational.health" :health)
    (:get "/health/ready" "operational.ready" :ready)
    (:get "/openapi.json" "operational.openapi" :openapi))
  "The application's own routes: (METHOD PATH OPERATION-ID KIND). They are not
routes of the route table. CLASSIFY-REQUEST dispatches by them and
%OPERATIONAL-TRIPLES gives their part of the comparison with the document, so
the two cannot drift apart. Never modified.")

(defun %operational-triples ()
  "The ROUTE-TRIPLEs of *OPERATIONAL-ROUTES*, fresh."
  (mapcar (lambda (route)
            (destructuring-bind (method path operation-id kind) route
              (declare (ignore kind))
              (make-route-triple method path operation-id)))
          *operational-routes*))

(defun classify-request (method path)
  "What kind of request METHOD and PATH are. METHOD is a keyword as Clack
gives it (:GET, :POST, ...); PATH is the path of the request target without
its query string, as received. One of:

- :HEALTH: :GET or :HEAD of exactly \"/health\";
- :READY: :GET or :HEAD of exactly \"/health/ready\";
- :OPENAPI: :GET or :HEAD of exactly \"/openapi.json\";
- :METHOD-NOT-ALLOWED: any other method on one of those three paths;
- :API: any method on \"/api\" or on a path that begins \"/api/\";
- :NOT-FOUND: everything else, which includes \"/health/\" and every other
  descendant of \"/health\" (the application reserves them and serves
  nothing there), \"/apix\", \"/\" and the empty string.

The match is exact and case-sensitive: no trailing slash is removed, nothing
is decoded and nothing is normalized. A METHOD that is not a keyword or a PATH
that is not a string is a TYPE-ERROR."
  (check-type method keyword)
  (check-type path string)
  (let ((route (find path *operational-routes* :key #'second :test #'string=)))
    (cond (route (destructuring-bind (allowed template operation-id kind) route
                   (declare (ignore template operation-id))
                   ;; HEAD is the bodyless form of a documented GET
                   ;; (ADR 0003): it is no operation of its own
                   (if (or (eq method allowed)
                           (and (eq method :head) (eq allowed :get)))
                       kind
                       :method-not-allowed)))
          ((or (string= path "/api")
               (and (> (length path) 4) (string= path "/api/" :end1 5)))
           :api)
          (t :not-found))))

(defun %json-headers ()
  "A fresh header plist for a JSON answer that must not be cached."
  (list :content-type "application/json" :cache-control "no-store"))

(defun live-response ()
  "The answer of GET /health: 200, Content-Type \"application/json\",
Cache-Control \"no-store\", body {\"status\":\"live\"} exactly."
  (list 200 (%json-headers) "{\"status\":\"live\"}"))

(defun readiness-response (readiness)
  "The answer of GET /health/ready for READINESS, one of :READY, :DEGRADED
and :NOT-READY; anything else is a TYPE-ERROR. Content-Type
\"application/json\" and Cache-Control \"no-store\" in all three:

| :READY | 200 | {\"status\":\"ready\"} |
| :DEGRADED | 200 | {\"status\":\"ready\",\"degraded\":true} |
| :NOT-READY | 503 | {\"status\":\"not_ready\"} |

The bodies are these exact strings and hold nothing else: no service name,
path, reason or state."
  (check-type readiness (member :ready :degraded :not-ready))
  (ecase readiness
    (:ready (list 200 (%json-headers) "{\"status\":\"ready\"}"))
    (:degraded (list 200 (%json-headers) "{\"status\":\"ready\",\"degraded\":true}"))
    (:not-ready (list 503 (%json-headers) "{\"status\":\"not_ready\"}"))))

(defun openapi-response (request-headers entity-tag body)
  "The answer of GET /openapi.json (ADR 0008, \"Validation, artifacts, and
publication\") for REQUEST-HEADERS, (NAME . VALUE) strings with lowercase
names: 200 with BODY, the octets of the canonical document, Content-Type
\"application/json\", or 304 with no body when If-None-Match matches
ENTITY-TAG. Both carry ETag ENTITY-TAG, the quoted digest, and Cache-Control
\"no-cache\"."
  (check-type request-headers list)
  (check-type entity-tag string)
  (check-type body (vector (unsigned-byte 8)))
  (let ((headers (list :etag (copy-seq entity-tag) :cache-control "no-cache")))
    (if (if-none-match? request-headers entity-tag)
        (list 304 headers nil)
        (list 200 (list* :content-type "application/json" headers) body))))

(defun %allow-text (methods)
  "The value of an Allow header for METHODS, a list of method keywords: the names
in uppercase, in the order given, joined by a comma and a space."
  (format nil "~{~A~^, ~}" (mapcar #'symbol-name methods)))

(defun problem-response (problem &key allow retry-after)
  "The response of PROBLEM, a KONBINI.LIB.HTTP:PROBLEM: its status, the media
type of a Problem, Cache-Control \"no-store\", an Allow header of ALLOW, a list
of methods, and a Retry-After of RETRY-AFTER, seconds, when given, and the
Problem's JSON. A 401 carries WWW-Authenticate \"Bearer\" (RFC 9110 requires a
challenge; ADR 0004's credentials are bearer tokens)."
  (check-type problem problem)
  (check-type allow list)
  (check-type retry-after (or null (integer 0)))
  (list (problem-status problem)
        (append (list :content-type (copy-seq +problem-media-type+) :cache-control "no-store")
                (and (= 401 (problem-status problem)) (list :www-authenticate "Bearer"))
                (and allow (list :allow (%allow-text allow)))
                (and retry-after (list :retry-after (format nil "~D" retry-after))))
        (write-json (problem-json problem))))

(defun %octets? (object)
  (typep object '(vector (unsigned-byte 8))))

(defun %scalar-text? (text)
  "True when TEXT holds no surrogate, so that UTF-8 can encode it."
  (notany (lambda (character) (<= #xD800 (char-code character) #xDFFF)) text))

(defun %header-value? (text)
  "True when TEXT can be the value of a header as it is written: not empty (the
server writes no line end after an empty value, so the next header is lost),
and Latin-1 with no control character but the tab."
  (and (plusp (length text))
       (every (lambda (character)
                (let ((code (char-code character)))
                  (or (= code 9) (<= 32 code 126) (<= 160 code 255))))
              text)))

(defun %header-name? (name)
  "True when NAME, a keyword, is a header a handler may set: letters, digits
and hyphens, and none of those the listener writes itself. No letter of its
name is in lowercase: the application finds a header by its keyword, and
:|Cache-Control| is not :CACHE-CONTROL."
  (and (keywordp name)
       (notany #'lower-case-p (symbol-name name))
       (not (member name '(:content-length :server :transfer-encoding)))
       (every (lambda (character)
                (or (char<= #\A (char-upcase character) #\Z)
                    (%ascii-digit? character)
                    (char= #\- character)))
              (symbol-name name))))

(defun response? (object &optional (kind :non-json))
  "True when OBJECT is an answer a route handler of an operation of KIND, its
manifest's kind, may give: the plain data (STATUS HEADERS BODY), a proper list
of exactly three elements.

- STATUS: an integer from 200 to 399.
- HEADERS: a property list of keyword names and string values, each name once.
  A name is letters, digits and hyphens, none in lowercase (:X-KIND, not
  :|x-kind|), and not :CONTENT-LENGTH, :SERVER or :TRANSFER-ENCODING, which are
  the listener's; a value is not empty, and Latin-1 with no control character
  but the tab.
- BODY: NIL for no body; else, for the kind :NON-JSON, a string or an octet
  vector, sent as it is, the string as UTF-8, so with no surrogate; for any
  other kind a JSON transport value
  (KONBINI.LIB.JSON), which the application writes and labels
  application/json.

A 204 and a 304 have no content (RFC 9110, 15.3.5 and 15.4.5; ADR 0003) and are sent
without framing for one, so their BODY is NIL, not an empty text either, and their
HEADERS name no :CONTENT-TYPE; any other header, as an ETag, is sent. A 205 has no
content either (RFC 9110, 15.3.6) and is framed: its BODY is NIL or, for the kind
:NON-JSON, of length 0.

A handler answers a Problem by answering a refusal
(KONBINI.LIB.HTTP:MAKE-REFUSAL or OUTCOME-REFUSAL) in place of this list
(MD-LIF-66): a refusal is not a response of this kind."
  (and (alexandria:proper-list-p object)
       (= (length object) 3)
       (destructuring-bind (status headers body) object
         (and (typep status '(integer 200 399))
              (%header-plist? headers)
              (case status
                ((204 304) (and (null body) (null (getf headers :content-type))))
                (205 (or (null body)
                         (and (eq kind :non-json) (typep body 'vector) (zerop (length body)))))
                (t t))
              (or (null body)
                  (if (eq kind :non-json)
                      (or (and (stringp body) (%scalar-text? body)) (%octets? body))
                      (json-value? body)))))))

(defun %without-header (headers name)
  "A fresh header plist of HEADERS without the header NAME."
  (nlet next ((rest headers) (kept '()))
    (cond ((endp rest) (nreverse kept))
          ((eq name (first rest)) (next (cddr rest) kept))
          (t (next (cddr rest) (list* (second rest) (first rest) kept))))))

(defun handler-response (answer kind)
  "The response of ANSWER, what the handler of an operation of KIND gave, or
NIL when it is no answer (see RESPONSE?) or its JSON cannot be written. The
body is checked here, before a status is committed."
  (check-type kind keyword)
  (and (response? answer kind)
       (destructuring-bind (status headers body) answer
         (if (or (eq kind :non-json) (null body))
             (list status (copy-list headers) body)
             (let ((text (handler-case (write-json body)
                           (error () nil))))
               (and text
                    (%scalar-text? text)
                    (list status
                          (list* :content-type "application/json"
                                 (%without-header headers :content-type))
                          text)))))))

(defun %header-plist? (object)
  "True when OBJECT is a proper property list of header names, each once, and
header values (see RESPONSE?)."
  (and (alexandria:proper-list-p object)
       (evenp (length object))
       (let ((seen (make-hash-table :test 'eq)))
         (nlet next ((rest object))
           (cond ((endp rest) t)
                 ((and (%header-name? (first rest))
                       (not (gethash (first rest) seen))
                       (stringp (second rest))
                       (%header-value? (second rest)))
                  (setf (gethash (first rest) seen) t)
                  (next (cddr rest)))
                 (t nil))))))
