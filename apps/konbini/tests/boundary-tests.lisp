;;;; The request boundary (Phase 2, WP12; ADR 0003, "Canonical path grammar",
;;;; "Request identifier", "Information disclosure" and "Problem Details";
;;;; ADR 0015, "HTTP server"). Over a real listener and the raw-socket client:
;;;; what a client library would tidy up is what these tests send.

(in-package #:konbini.app.tests)

;;; The application under test

(defvar *bd-requests* '()
  "The request values the handlers of BD were given, newest first. Set, not
bound: the handlers run on the listener's request threads.")

(defvar *bd-hold* (sb-thread:make-semaphore :name "bd hold"))

(defvar *bd-tick* (constantly nil)
  "What the handler of /tick calls.")

(defun bd-operation (id method template &key (kind :normal) (authentication :none) body query
                                          policy principal validator validate handler (capability "bd")
                                          facts stages)
  "The data of one operation of BD. Its policy is POLICY, or the plainest one
that AUTHENTICATION allows. FACTS is a property list added to its :REQUEST.
STAGES, a list, is given to MAKE-OPERATION-STAGES in place of VALIDATE and
HANDLER."
  (list :method method :template template
        :operation-id (concatenate 'string capability "." id)
        :kind kind :policy (or policy (if (eq :none authentication) :public '(:authentication)))
        :contract "bd.contract"
        :request (append (list :authentication authentication)
                         (and body (list :body body))
                         (and query (list :query query))
                         (and principal (list :principal principal))
                         (and validator (list :validator validator))
                         facts)
        :handler-factory
        (lambda (service context)
          (declare (ignore service context))
          (apply #'konbini.lib.http:make-operation-stages
                 (or stages
                     (list :validate validate
                           :handler (lambda (context request input)
                                      (declare (ignore context input))
                                      (sb-ext:atomic-push request (symbol-value '*bd-requests*))
                                      (funcall handler request))))))))

(defun bd-text (body)
  "A handler answering 200 with the text BODY."
  (lambda (request)
    (declare (ignore request))
    (list 200 (list :content-type "text/plain") body)))

(defun bd-answer (answer)
  "A handler answering ANSWER as it is."
  (lambda (request)
    (declare (ignore request))
    answer))

(defun bd-refuse (&rest arguments)
  "A validate stage that refuses with MAKE-REFUSAL of ARGUMENTS."
  (lambda (context request body)
    (declare (ignore context request body))
    (values :refuse (apply #'konbini.lib.http:make-refusal arguments))))

(defun bd-unwritable (name answer)
  (bd-operation (format nil "w~{~:(~A~)~}" (uiop:split-string name :separator "-")) :get (format nil "/w/~A" name)
                :kind :non-json :handler (bd-answer answer)))

(defun bd-operations ()
  (list
   (bd-operation "ok" :get "/ok" :kind :non-json :handler (bd-text "ok") :query '("a" "q"))
   (bd-operation "item" :get "/items/{item_id}" :kind :non-json :handler (bd-text "item")
                 :query '("q"))
   (bd-operation "post" :post "/post" :kind :non-json :handler (bd-text "posted"))
   (bd-operation "secret" :get "/secret" :authentication :required :handler (bd-text "secret"))
   (bd-operation "boom" :get "/boom" :query '("q")
                 :handler (lambda (request)
                            (declare (ignore request))
                            (error "BOOM-SECRET-TEXT /etc/konbini")))
   (bd-operation "json" :get "/json" :query '("q")
                 :handler (bd-answer
                           (list 200 (list :content-type "text/plain" :x-kept "yes")
                                 (konbini.lib.json:json-object-from-alist
                                  (list (cons "name" "value") (cons "none" :null))))))
   (bd-operation "jsonString" :get "/json-string" :handler (bd-answer (list 200 '() "text")))
   (bd-operation "jsonEmpty" :get "/json-empty" :handler (bd-answer (list 204 '() nil)))
   (bd-operation "jsonBad" :get "/json-bad" :handler (bd-answer (list 200 '() '(1 2))))
   (bd-operation "octets" :get "/octets" :kind :non-json
                 :handler (bd-answer (list 200 (list :content-type "application/octet-stream")
                                           (map '(vector (unsigned-byte 8)) #'char-code "raw"))))
   (bd-operation "string" :get "/string" :kind :non-json
                 :handler (bd-answer (list 200 (list :content-type "text/plain") "\"quoted\"")))
   (bd-operation "nothing" :get "/nothing" :kind :non-json
                 :handler (bd-answer (list 204 '() nil)))
   (bd-operation "badHeaders" :get "/bad-headers" :kind :non-json
                 :handler (bd-answer (list 200 (list :x-request-id "chosen-by-handler") "x")))
   (bd-operation "tick" :get "/tick" :kind :non-json
                 :handler (lambda (request)
                            (declare (ignore request))
                            (funcall *bd-tick*)
                            (list 200 '() "tick")))
   (bd-unwritable "surrogate" (list 200 '() (format nil "secret~C" (code-char #xD800))))
   (bd-operation "jsonSurrogate" :get "/w/json-surrogate"
                 :handler (bd-answer (list 200 '() (string (code-char #xDFFF)))))
   (bd-unwritable "header-euro" (list 200 (list :x-bad (string (code-char #x20AC))) "secret"))
   (bd-unwritable "header-newline"
                  (list 200 (list :x-bad (format nil "a~C~Cx-worse: 1" #\Return #\Linefeed))
                        "secret"))
   (bd-unwritable "header-name" (list 200 (list :|BAD NAME| "v") "secret"))
   (bd-unwritable "content-length" (list 200 (list :content-length "0") "secret"))
   (bd-unwritable "server" (list 200 (list :server "konbini-secret") "secret"))
   (bd-unwritable "transfer-encoding" (list 200 (list :transfer-encoding "identity") "secret"))
   (bd-operation "vector" :get "/vector" :kind :non-json
                 :handler (bd-answer (list 200 '() (vector 1 2))))
   (bd-operation "busy" :get "/busy"
                 :validate (bd-refuse "service_unavailable" :retry-after 7)
                 :handler (bd-text "never"))
   (bd-operation "invalid" :get "/invalid"
                 :validate (bd-refuse "validation_error"
                                      :issues (list (konbini.lib.http:make-validation-issue
                                                     :query "unknown" "Not known."
                                                     :parameter "q")))
                 :handler (bd-text "never"))
   (bd-operation "uncatalogued" :get "/uncatalogued"
                 :validate (bd-refuse "no_such_code")
                 :handler (bd-text "never"))
   (bd-operation "hold" :get "/hold" :kind :non-json
                 :handler (lambda (request)
                            (declare (ignore request))
                            (sb-thread:wait-on-semaphore *bd-hold* :timeout 10)
                            (list 200 '() "held")))))

(defun bd-profile ()
  (make-profile
   :id :bd
   :services (list (make-service-spec
                    :id :bd :required? t :default-enabled? t
                    :constructor (lambda (&rest arguments &key &allow-other-keys)
                                   (apply #'dp-make-service arguments))
                    :capabilities (list (make-test-capability
                                         :id :bd :default-mount "/api/v1/bd"
                                         :manifest (lambda ()
                                                     (list :operations (bd-operations)))))))))

(defun bd-application (port world &rest arguments &key pairs profile &allow-other-keys)
  "A new application of BD, or of PROFILE, over the real listener at PORT,
reporting to WORLD."
  (let* ((profile (or profile (bd-profile)))
         (variables (mapcar (lambda (pair)
                              (cons (konbini.lib.config:environment-name (car pair)) (cdr pair)))
                            (append (st-allowing-insecure pairs)
                                    (remove-if
                                     (lambda (default) (assoc (car default) pairs :test #'string=))
                                     (list (cons "application.listener.address" "127.0.0.1")
                                           (cons "application.listener.port"
                                                 (format nil "~D" port))
                                           (cons "application.listener.max-threads" "16")
                                           (cons "application.listener.io-timeout-seconds" "3"))))))
         (application (apply #'make-application profile
                             (st-assemble-profile-configuration profile
                                                             :reader (lambda () variables))
                             :on-event (st-without-insecure-warning
                                        pairs (fk-recording-on-event world))
                             (alexandria:remove-from-plist arguments :pairs :profile))))
    (setf (fk-world-application world) application)
    application))

(defun bd-completed (world)
  "The number of requests logged so far; the listener's probe at the start is one."
  (length (bd-events world "request_completed")))

(defmacro bd-with ((port world application &rest arguments) &body body)
  "Run BODY with APPLICATION of BD started on PORT, and stop it afterwards."
  `(let* ((,port (hc-free-port))
          (,world (make-fk-world))
          (,application (bd-application ,port ,world ,@arguments)))
     (declare (ignorable ,world ,application))
     (setf *bd-requests* '()
           *bd-hold* (sb-thread:make-semaphore :name "bd hold"))
     (unwind-protect
          (progn (is eq :running (start-application! ,application))
                 ,@body)
       (stop-application! ,application))))

;;; Helpers of the client's side

(defun bd-lines (&rest lines)
  "LINES, each ended by CR LF, and an empty line."
  (format nil "~{~A~C~C~}~C~C"
          (mappend (lambda (line) (list line #\Return #\Linefeed)) lines)
          #\Return #\Linefeed))

(defun bd-send (port text &key (timeout 5))
  "Send TEXT and answer the status, the headers, the body and the raw answer."
  (let ((raw (hc-exchange port text :timeout timeout)))
    (multiple-value-bind (status headers body) (hc-parse-response raw)
      (values status headers body raw))))

(defun bd-get (port path &rest header-lines)
  (bd-send port (apply #'bd-lines (format nil "GET ~A HTTP/1.1" path) "Host: h" header-lines)))

(defun bd-header (headers name)
  (cdr (assoc name headers :test #'string=)))

(defun bd-member (body name)
  "The member NAME of the JSON object in BODY, a string, or NIL."
  (handler-case
      (values (konbini.lib.json:json-object-get
               (konbini.lib.json:parse-json
                (sb-ext:string-to-octets body :external-format :utf-8))
               name))
    (konbini.lib.json:json-malformed () nil)))

(defun bd-problem (port status code text)
  "Send TEXT and check that the answer is the Problem CODE with STATUS, with
the headers of a Problem and one identifier; the headers and the body."
  (multiple-value-bind (answered headers body raw) (bd-send port text)
    (let ((shown (subseq text 0 (min 60 (or (position #\Return text) (length text))))))
      (is eql status answered "~A: ~A" shown (subseq raw 0 (min 300 (length raw))))
      (is equal "application/problem+json" (bd-header headers "content-type") shown)
      (is equal "no-store" (bd-header headers "cache-control") shown)
      (is equal code (bd-member body "code") shown)
      (is eql status (bd-member body "status") shown)
      (let ((identifier (bd-header headers "x-request-id")))
        (true (konbini.lib.uuidv7:uuidv7? (or identifier "")) shown)
        (is equal identifier (bd-member body "request_id") shown)
        (is equal (format nil "urn:kcs:konbini:request:~A" identifier)
            (bd-member body "instance") shown)))
    (values headers body)))

(defun bd-target (target)
  (bd-lines (format nil "GET ~A HTTP/1.1" target) "Host: h"))

(defun bd-events (world code)
  "The field lists of the events CODE of WORLD, oldest first."
  (mapcar #'cddr (remove code (fk-reported world) :key #'second :test-not #'string=)))

(defun bd-field (fields name)
  "The value of the field NAME in FIELDS, names and values in turn, or NIL."
  (serapeum:nlet next ((rest fields))
    (cond ((endp rest) nil)
          ((equal name (first rest)) (second rest))
          (t (next (cddr rest))))))

(defun bd-without (fields &rest names)
  "FIELDS without the fields NAMES."
  (serapeum:nlet next ((rest fields) (kept '()))
    (cond ((endp rest) (nreverse kept))
          ((member (first rest) names :test #'equal) (next (cddr rest) kept))
          (t (next (cddr rest) (list* (second rest) (first rest) kept))))))

;;; The raw target (CD-12)

(define-test boundary-an-encoded-separator-is-a-malformed-request
  "The starting test of WP12. ADR 0003, \"Canonical path grammar\": the path
arrives decoded in Clack's :PATH-INFO, so the target must be read raw."
  (bd-with (port world application)
    (dolist (target '("/api/v1/bd/items/a%2Fb" "/api/v1/bd/items/a%2fb"
                      "/api%2Fv1/bd/ok" "%2F" "http://h/api/v1/bd/items/a%2Fb"))
      (bd-problem port 400 "malformed_request" (bd-target target)))
    (is = 0 (length *bd-requests*))))

(define-test boundary-what-the-path-may-not-hold-is-a-malformed-request
  "NUL, control characters, invalid UTF-8 (overlong forms and surrogates, which
Hunchentoot accepts) and escapes that are no two hexadecimal digits."
  (bd-with (port world application)
    (dolist (value '("%00" "a%00" "%01" "%0A" "%0d" "%1F" "%7F" "%C2%80" "%C2%9F"
                     "%c0%af" "%C1%81" "%E0%80%AF" "%ED%A0%80" "%ED%BF%BF" "%F4%90%80%80"
                     "%F0%80%80%80" "%80" "%C3" "%C3%28" "%E2%82" "%FE" "%u0041"))
      (bd-problem port 400 "malformed_request"
                  (bd-target (format nil "/api/v1/bd/items/~A" value))))
    (is = 0 (length *bd-requests*))))

(define-test boundary-the-path-is-decoded-once
  (bd-with (port world application)
    (dolist (row '(("%2541" . "%41") ("%252F" . "%2F") ("a%20b" . "a b") ("a+b" . "a+b")
                   ("%c3%A9" . "é") ("%F0%9F%98%80" . "😀") ("%5C" . "\\")))
      (setf *bd-requests* '())
      (is eql 200 (bd-get port (format nil "/api/v1/bd/items/~A" (car row))) (car row))
      (let ((request (first *bd-requests*)))
        (is equal (list (cons "item_id" (cdr row))) (getf request :path-parameters) (car row))
        (is equal (format nil "/api/v1/bd/items/~A" (cdr row)) (getf request :path))))))

(define-test boundary-a-decoded-question-mark-matches-no-parameter
  "The library's FIND-ROUTE says so: the answer is an ordinary 404."
  (bd-with (port world application)
    (bd-problem port 404 "not_found" (bd-target "/api/v1/bd/items/%3F"))))

(define-test boundary-routing-is-on-the-decoded-path
  (bd-with (port world application)
    (is eql 200 (bd-get port "/api/v1/bd/%6Fk"))
    (is eql 200 (bd-get port "/%68ealth"))
    (is eql 200 (bd-get port "http://h/api/v1/bd/ok"))))

(define-test boundary-the-query-is-decoded-in-order-of-appearance
  "ADR 0003, \"Query parameter names and values\": a repeated name is kept,
empty and missing values are distinct."
  ;; Names no operation may declare are here too, so the query is taken from
  ;; the authenticator, which is called before stage 5 refuses them.
  (let ((seen '()))
    (bd-with (port world application
              :authenticator (lambda (route head request)
                               (declare (ignore route head))
                               (push (getf request :query) seen)
                               (values :refuse (konbini.lib.http:make-refusal "unauthorized"))))
      (is eql 401
          (bd-get port
                  "/api/v1/bd/secret?tag=a%2Fb&tag=c+d&empty=&bare&&=x&n%C3%A9=%26%3D&k=a=b&"))
      (is equal '(("tag" . "a/b") ("tag" . "c d") ("empty" . "") ("bare" . "") ("" . "x")
                  ("né" . "&=") ("k" . "a=b"))
          (first seen))
      (is eql 401 (bd-get port "/api/v1/bd/secret"))
      (is eq nil (first seen))
      (is = 2 (length seen))
      (dolist (query '("a=%00" "%00=1" "a=%0A" "a=%ff" "a=%c0%af"))
        (bd-problem port 400 "malformed_request"
                    (bd-target (format nil "/api/v1/bd/ok?~A" query)))))))

(define-test boundary-the-request-value-is-the-documented-plain-data
  (bd-with (port world application)
    (is eql 200 (bd-get port "/api/v1/bd/items/7?q=1" "X-Forwarded-For: 203.0.113.9"
                        "If-Match: \"a\""))
    (let ((request (first *bd-requests*)))
      ;; and not the address the application decided: that is for the
      ;; authenticator and a budget alone
      (is equal '(:method :path :path-parameters :query :query-string :headers :request-id
                 :cancelled?)
          (serapeum:plist-keys request))
      (is eq :get (getf request :method))
      (is equal "/api/v1/bd/items/7" (getf request :path))
      (is equal '(("item_id" . "7")) (getf request :path-parameters))
      (is equal '(("q" . "1")) (getf request :query))
      (is equal "q=1" (getf request :query-string))
      ;; the forwarded headers are the application's, not the service's
      (is equal '(("host" . "h") ("if-match" . "\"a\""))
          (getf request :headers))
      (true (konbini.lib.uuidv7:uuidv7? (getf request :request-id)))
      (false (funcall (getf request :cancelled?))))))

;;; Shown first: what Hunchentoot and Clack do

(define-test boundary-the-server-answers-a-target-it-cannot-decode-with-a-problem
  "Shown first: a malformed escape, and invalid UTF-8 that Hunchentoot's own
decoder sees, never reach Konbini's handler. The application's answer is put in
the server's place."
  (bd-with (port world application)
    (dolist (target '("/api/v1/bd/items/%zz" "/api/v1/bd/items/%" "/api/v1/bd/items/%4"
                      "/api/v1/bd/ok?q=%zz" "/api/v1/bd/items/%ff" "/api/v1/bd/ok?q=%ff"
                      "/%zz"))
      (bd-problem port 400 "malformed_request" (bd-target target)))
    (is = 0 (length *bd-requests*))))

(define-test boundary-a-server-answer-reads-no-body
  "Without this a client makes the server allocate the declared length, or wait
for a body that does not come."
  (bd-with (port world application)
    (dolist (head (list (list "GET /%zz HTTP/1.1" "Host: h" "Content-Length: 40000000")
                        (list "GET /a HTTP/1.1" "Host: a:b:c" "Content-Length: 40000000")
                        (list "GET /%zz HTTP/1.1" "Host: h" "Content-Length: 100000000000")
                        (list "POST /%zz HTTP/1.1" "Host: h" "Transfer-Encoding: chunked")
                        (list "POST /nowhere HTTP/1.1" "Host: h" "Content-Length: 100000000000"
                              "Content-Type: application/x-www-form-urlencoded")))
      (multiple-value-bind (seconds values)
          (ls-seconds (lambda () (bd-send port (apply #'bd-lines head) :timeout 2)))
        (true (< seconds 1.5) "~A took ~As" (first head) seconds)
        (true (member (first values) '(400 404)) "~A" (first head))))))

(define-test boundary-a-bad-request-line-is-answered-by-the-server-itself
  "A STATED LIMIT (decision 13): Hunchentoot writes these itself, straight to
the socket, before there is a request object. No Problem, no X-Request-ID, no
log event. This test pins what a client gets today."
  (bd-with (port world application)
  (let ((before (bd-completed world)))
    (flet ((refused (status &optional (more ""))
             (format nil "HTTP/1.0 ~A~C~CConnection: close~C~C~C~CYour request could not be ~
                          interpreted by this HTTP server~C~C~A~C~C"
                     status #\Return #\Linefeed #\Return #\Linefeed #\Return #\Linefeed
                     #\Return #\Linefeed more #\Return #\Linefeed))
           (answer (text)
             (nth-value 3 (bd-send port text))))
      (dolist (line (list "BREW /api/v1/bd/ok HTTP/1.1" "GET" ""))
        (is equal (refused "400 Bad Request") (answer (bd-lines line "Host: h")) line))
      (dolist (code '(233 1 127))
        (is equal (refused "400 Bad Request" "Non-ASCII character in request line")
            (answer (bd-lines (format nil "GET /~C HTTP/1.1" (code-char code)) "Host: h"))
            "character ~D" code))
      ;; bytes as they are: one that is no UTF-8, and a query with a high byte
      (dolist (target (list (list "/health" #xFF) (list "/api/v1/bd/ok?q=" #xC3 #xA9)))
        (is equal (refused "400 Bad Request" "Non-ASCII character in request line")
            (answer (concatenate '(vector (unsigned-byte 8))
                                 (sb-ext:string-to-octets
                                  (concatenate 'string "GET " (first target)))
                                 (rest target)
                                 (sb-ext:string-to-octets
                                  (bd-lines " HTTP/1.1" "Host: h"))))
            "~S" target))
      (dolist (line '("GET /a HTTP/9.9" "GET /a b HTTP/1.1"))
        (is equal (refused "505 Version not supported") (answer (bd-lines line "Host: h")) line)))
    (is = before (bd-completed world)))))

(define-test boundary-a-header-that-cannot-be-read-closes-the-connection
  "A STATED LIMIT (decision 13): a header line with no colon, and a request ended
by bare line feeds, get no answer at all."
  (bd-with (port world application)
  (let ((before (bd-completed world)))
    (is equal "" (nth-value 3 (bd-send port (bd-lines "GET /health HTTP/1.1" "Host: h"
                                                      "Nocolon"))))
    (is equal "" (nth-value 3 (bd-send port (format nil "GET /health HTTP/1.1~%Host: h~%~%")
                                       :timeout 5)))
    (is = before (bd-completed world)))))

(define-test boundary-a-long-header-and-target-reach-the-application
  "Under the bound of the whole head (request-head-tests.lisp) neither has one of its own."
  (bd-with (port world application)
    (let ((long (make-string 16000 :initial-element #\a)))
      (is eql 200 (bd-get port "/api/v1/bd/ok" (format nil "X-Long: ~A" long)))
      (is = 16000 (length (bd-header (getf (first *bd-requests*) :headers) "x-long")))
      (bd-problem port 404 "not_found" (bd-target (format nil "/~A" long))))))

(define-test boundary-a-declared-length-is-ascii-digits-only
  "Shown first: Clack reads the length with junk allowed, so \"0x\", \"+0\" and
\"0,7\" read as 0 and \"abc\" as none. The application reads the header itself."
  (bd-with (port world application)
    (flet ((post (&rest lines)
             (apply #'bd-lines "POST /api/v1/bd/post HTTP/1.1" "Host: h" lines)))
      (dolist (value '("abc" "0x" "-5" "-0" "+0" "" "1.5" "0 0" "٠" "0, 0"))
        (bd-problem port 400 "malformed_request"
                    (post (format nil "Content-Length: ~A" value))))
      (bd-problem port 400 "malformed_request"
                  (post "Content-Length: 0" "Content-Length: 0"))
      (bd-problem port 400 "malformed_request"
                  (post "Content-Length: 0" "Content-Length: 7"))
      (bd-problem port 400 "malformed_request"
                  (bd-lines "GET /health HTTP/1.1" "Host: h" "Content-Length: x"))
      (is = 0 (length *bd-requests*))
      (dolist (value '("0" "000" "   0   "))
        (is eql 200 (bd-send port (post (format nil "Content-Length: ~A" value))) value))
      ;; the limit is application.request.max-body-bytes, 1 MiB by default;
      ;; POST /post takes no body, which is never read
      (is eql 200 (bd-send port (post "Content-Length: 1048576")))
      (bd-problem port 413 "payload_too_large" (post "Content-Length: 1048577"))
      (bd-problem port 413 "payload_too_large"
                  (post "Content-Length: 99999999999999999999")))))

(define-test boundary-repeated-header-lines-are-kept-as-the-server-gives-them
  "Shown first: Hunchentoot's reader joins with a comma the lines of a name that
is a keyword symbol in the image, and keeps the others as separate lines."
  (bd-with (port world application)
    (is eql 200 (bd-get port "/api/v1/bd/ok" "Accept: a/b" "accept: c/d" "If-Match: \"1\""
                        "If-Match: \"2\"" "X-Zz-Unknown: 1" "X-Zz-Unknown: 2"))
    (is equal '(("host" . "h") ("accept" . "a/b,c/d") ("if-match" . "\"1\",\"2\"")
                ("x-zz-unknown" . "1") ("x-zz-unknown" . "2"))
        (getf (first *bd-requests*) :headers))))

(define-test boundary-the-head-of-the-stages-comes-from-the-headers
  (bd-with (port world application)
    (bd-problem port 406 "not_acceptable"
                (bd-lines "GET /api/v1/bd/json HTTP/1.1" "Host: h" "Accept: text/html"))
    (is eql 200 (bd-get port "/api/v1/bd/json" "Accept: text/html" "Accept: application/json"))))

;;; Shown first: what Clack reads, pinned on the request it is handed

(defun bd-read-by-the-libraries (&rest header-lines)
  "What Clack and Hunchentoot read of a GET with HEADER-LINES: Clack's
:CONTENT-LENGTH and :HEADERS table, and Hunchentoot's header list."
  (let ((seen nil)
        (port (hc-free-port)))
    (let ((listener (start-listener!
                     (lambda (arrival)
                       (when (equal "/probe" (getf arrival :target))
                         (let ((env (funcall (find-symbol "HANDLE-REQUEST"
                                                          "CLACK.HANDLER.HUNCHENTOOT")
                                             hunchentoot:*request*)))
                           (setf seen (list (getf env :content-length)
                                            (gethash "accept" (getf env :headers))
                                            (copy-alist
                                             (hunchentoot:headers-in*))))))
                       (list 200 '() ""))
                     :address "127.0.0.1" :port port :max-threads 4 :io-timeout-seconds 2
                     :context (ls-context))))
      (unwind-protect
           (bd-send port (apply #'bd-lines "GET /probe HTTP/1.1" "Host: h" header-lines))
        (stop-listener! listener (ls-context))))
    (values-list seen)))

(define-test boundary-shown-how-clack-reads-the-declared-length
  "Why the application reads the header itself."
  (dolist (row '(("abc" nil) ("0x" 0) ("+0" 0) ("-5" -5) ("" nil) ("  7  " 7)
                 ("99999999999999999999999" 99999999999999999999999)))
    (is eql (second row)
        (bd-read-by-the-libraries (format nil "Content-Length: ~A" (first row)))
        (first row)))
  (is eql 0 (bd-read-by-the-libraries "Content-Length: 0" "Content-Length: 7")))

(define-test boundary-shown-which-repeated-header-lines-are-merged
  "Hunchentoot joins the lines of a name that is a keyword symbol with a comma
and keeps another name's lines apart; Clack's table keeps the last of them."
  (multiple-value-bind (length accept headers)
      (bd-read-by-the-libraries "Accept: a/b" "Accept: c/d" "X-Zz-Unknown: 1" "X-Zz-Unknown: 2")
    (declare (ignore length))
    (is equal "a/b,c/d" accept)
    (is equal '("a/b,c/d") (mapcar #'cdr (remove :accept headers :key #'car :test-not #'eql)))
    (is equal '("1" "2")
        (mapcar #'cdr (remove "x-zz-unknown" headers
                              :key (lambda (header) (string-downcase (car header)))
                              :test-not #'string=)))))

;;; Problem bodies

(define-test boundary-every-error-is-a-problem
  (bd-with (port world application)
    (bd-problem port 404 "not_found" (bd-target "/nowhere"))
    (bd-problem port 404 "not_found" (bd-target "/api/v1/bd/nothing-here"))
    (bd-problem port 404 "not_found" (bd-target "/health/"))
    (let ((headers (bd-problem port 405 "method_not_allowed"
                               (bd-lines "DELETE /api/v1/bd/post HTTP/1.1" "Host: h"))))
      (is equal "POST" (bd-header headers "allow")))
    (let ((headers (bd-problem port 405 "method_not_allowed"
                               (bd-lines "POST /health HTTP/1.1" "Host: h"))))
      (is equal "GET, HEAD" (bd-header headers "allow")))
    (let ((headers (bd-problem port 405 "method_not_allowed"
                               (bd-lines "POST /health/ready HTTP/1.1" "Host: h"))))
      (is equal "GET, HEAD" (bd-header headers "allow")))
    (bd-problem port 400 "malformed_request" (bd-lines "OPTIONS * HTTP/1.1" "Host: h"))
    (let ((headers (bd-problem port 401 "unauthorized" (bd-target "/api/v1/bd/secret"))))
      (is equal "Bearer" (bd-header headers "www-authenticate")))
    (let ((headers (bd-problem port 503 "service_unavailable" (bd-target "/api/v1/bd/busy"))))
      (is equal "7" (bd-header headers "retry-after")))
    (multiple-value-bind (headers body)
        (bd-problem port 422 "validation_error" (bd-target "/api/v1/bd/invalid"))
      (declare (ignore headers))
      (true (search "\"errors\":[{\"location\":\"query\",\"parameter\":\"q\"" body)))))

(define-test boundary-process-health-is-not-under-the-versioned-api
  "ADR 0003, acceptance criterion 13: the health routes are the application's
own and have no second address below the API version root."
  (bd-with (port world application)
    (is eql 200 (bd-get port "/health"))
    (bd-problem port 404 "not_found" (bd-target "/api/v1/health"))
    (bd-problem port 404 "not_found" (bd-target "/api/v1/health/ready"))))

(define-test boundary-a-handler-error-is-a-problem-that-says-nothing
  (bd-with (port world application)
    (dolist (path '("/api/v1/bd/boom" "/api/v1/bd/uncatalogued" "/api/v1/bd/json-bad"
                    "/api/v1/bd/vector"))
      (multiple-value-bind (headers body)
          (bd-problem port 500 "internal_error" (bd-target path))
        (let ((identifier (bd-header headers "x-request-id")))
          (false (search "BOOM" body))
          (false (search "konbini.app" body))
          (false (search "no_such_code" body))
          (is equal (list "service" "bd" "request_id" identifier)
              (subseq (car (last (bd-events world "request_failed"))) 0 4)))))))

(define-test boundary-a-handler-answer-is-plain-data
  (bd-with (port world application)
    (multiple-value-bind (status headers body) (bd-get port "/api/v1/bd/json")
      (is eql 200 status)
      (is equal "application/json" (bd-header headers "content-type"))
      (is equal "yes" (bd-header headers "x-kept"))
      (is equal "{\"name\":\"value\",\"none\":null}" body))
    (multiple-value-bind (status headers body) (bd-get port "/api/v1/bd/json-string")
      (is eql 200 status)
      (is equal "application/json" (bd-header headers "content-type"))
      (is equal "\"text\"" body))
    (multiple-value-bind (status headers body) (bd-get port "/api/v1/bd/string")
      (is eql 200 status)
      (is equal "text/plain" (bd-header headers "content-type"))
      (is equal "\"quoted\"" body))
    (multiple-value-bind (status headers body) (bd-get port "/api/v1/bd/octets")
      (is eql 200 status)
      (is equal "application/octet-stream" (bd-header headers "content-type"))
      (is equal "raw" body))
    (dolist (path '("/api/v1/bd/nothing" "/api/v1/bd/json-empty"))
      (multiple-value-bind (status headers body) (bd-get port path)
        (is eql 204 status path)
        (false (bd-header headers "content-type") path)
        (is equal "" body path)))
    (multiple-value-bind (status headers body)
        (bd-send port (bd-lines "HEAD /api/v1/bd/json HTTP/1.1" "Host: h"))
      (is eql 200 status)
      (true (bd-header headers "x-request-id"))
      (is equal "" body))))

(define-test boundary-head-on-the-applications-own-routes-has-no-body
  (bd-with (port world application)
    (dolist (path '("/health" "/health/ready" "/openapi.json"))
      (multiple-value-bind (status headers body)
          (bd-send port (bd-lines (format nil "HEAD ~A HTTP/1.1" path) "Host: h"))
        (is eql 200 status path)
        (true (bd-header headers "x-request-id") path)
        (is equal "" body path)))))

;;; The request identifier

(defun bd-counting-octets ()
  "A random source that counts the draws of ten octets, the request
identifier's: the source and a function of no argument giving the count."
  (let ((cell (list 0)))
    (values (lambda (count)
              (when (= count 10)
                (sb-ext:atomic-incf (car cell)))
              (konbini.lib.random:random-octets count))
            (lambda () (car cell)))))

(define-test boundary-one-identifier-is-made-for-each-request-and-returned
  (multiple-value-bind (random-octets drawn) (bd-counting-octets)
    (bd-with (port world application :random-octets random-octets
                                     :pairs '(("application.request.max-in-flight" . "1")))
      (let ((before (funcall drawn))
            (seen '()))
        (flet ((identifier (text)
                 (multiple-value-bind (status headers body raw) (bd-send port text)
                   (declare (ignore status body))
                   (is = 1 (ls-occurrences "X-Request-Id:" raw) text)
                   (let ((identifier (bd-header headers "x-request-id")))
                     (true (konbini.lib.uuidv7:uuidv7? (or identifier "")) text)
                     (push identifier seen)
                     identifier))))
          (dolist (target '("/health" "/health/ready" "/api/v1/bd/ok" "/nowhere"
                            "/api/v1/bd/nothing-here" "/api/v1/bd/boom" "/api/v1/bd/secret"
                            "/api/v1/bd/items/a%2Fb" "/api/v1/bd/items/%zz"
                            "/api/v1/bd/bad-headers"))
            (identifier (bd-target target)))
          (identifier (bd-lines "GET /a HTTP/1.1" "Host: a:b:c"))
          ;; the gate's refusal
          (let ((holder (hc-open port)))
            (unwind-protect
                 (progn
                   (hc-send holder (bd-target "/api/v1/bd/hold"))
                   (dp-wait-until (lambda () (= 1 (application-in-flight application))))
                   (multiple-value-bind (status headers body) (bd-get port "/api/v1/bd/ok")
                     (is eql 503 status)
                     (is equal (bd-header headers "x-request-id") (bd-member body "request_id"))
                     (is equal "1" (bd-header headers "retry-after"))
                     (true (konbini.lib.uuidv7:uuidv7? (bd-header headers "x-request-id")))
                     (push (bd-header headers "x-request-id") seen)))
              (sb-thread:signal-semaphore *bd-hold*)
              (push (bd-header (nth-value 1 (hc-parse-response (hc-read-all holder)))
                               "x-request-id")
                    seen)
              (hc-close holder)))
          (is = (length seen) (length (remove-duplicates seen :test #'equal)))
          (is = (length seen) (- (funcall drawn) before)))))))

(define-test boundary-the-identifier-carries-the-wall-clock
  (bd-with (port world application :wall-clock (lambda () 1234567890123))
    (is = 1234567890123
        (konbini.lib.uuidv7:parse-uuidv7
         (bd-header (nth-value 1 (bd-get port "/health")) "x-request-id")))))

(define-test boundary-a-client-identifier-is-recorded-and-never-taken
  "ADR 0003, \"Request identifier\"."
  (bd-with (port world application)
    (flet ((recorded (&rest lines)
             (let* ((headers (nth-value 1 (apply #'bd-get port "/health" lines)))
                    (identifier (bd-header headers "x-request-id"))
                    (events (remove identifier (bd-events world "client_request_id")
                                    :key (lambda (fields) (bd-field fields "request_id"))
                                    :test-not #'equal)))
               (true (konbini.lib.uuidv7:uuidv7? identifier))
               (mapcar (lambda (fields) (bd-field fields "client_request_id")) events))))
      (is equal '("abc-DEF_1.2") (recorded "X-Request-ID: abc-DEF_1.2"))
      (let ((longest (make-string 64 :initial-element #\a)))
        (is equal (list longest) (recorded (format nil "X-Request-ID: ~A" longest))))
      (is equal '() (recorded (format nil "X-Request-ID: ~A"
                                      (make-string 65 :initial-element #\a))))
      (dolist (bad '("a b" "a\"b" "é" "" "{}"))
        (is equal '() (recorded (format nil "X-Request-ID: ~A" bad)) bad))
      (is equal '() (recorded "X-Request-ID: one" "X-Request-ID: two")))))

(define-test boundary-without-an-identifier-the-answer-is-a-bare-500
  "The random source fails after the start: no identifier, so no Problem."
  (let ((broken nil))
    (bd-with (port world application
              :random-octets (lambda (count)
                               (if (and broken (= count 10))
                                   (error "no octets")
                                   (konbini.lib.random:random-octets count))))
      (setf broken t)
      (multiple-value-bind (status headers body) (bd-get port "/health")
        (is eql 500 status)
        (false (bd-header headers "x-request-id"))
        (is equal "" body))
      (is equal '("service" "application" "condition" "SIMPLE-ERROR")
          (car (last (bd-events world "request_failed"))))
      (setf broken nil))))

;;; Information disclosure (CD-13)

(define-test boundary-no-response-names-the-server-or-is-a-page
  (bd-with (port world application)
    (dolist (text (list (bd-target "/health") (bd-target "/health/ready")
                        (bd-target "/api/v1/bd/ok") (bd-target "/nowhere")
                        (bd-target "/api/v1/bd/%zz") (bd-lines "GET /a HTTP/1.1" "Host: a:b:c")
                        (bd-target "/api/v1/bd/bad-headers") (bd-target "/api/v1/bd/boom")
                        (bd-lines "HEAD /api/v1/bd/%zz HTTP/1.1" "Host: h")
                        (bd-lines "GET /api/v1/bd/ok HTTP/1.1" "Host: h" "Expect: 100-continue")))
      (multiple-value-bind (status headers body raw) (bd-send port text)
        (declare (ignore body))
        (true status text)
        (false (bd-header headers "server") text)
        (dolist (word '("Server:" "Hunchentoot" "SBCL" "<html" "text/html" "konbini-secret"
                        "chosen-by-handler"))
          (false (search word raw :test #'char-equal) "~A in ~A" word text))))))

(define-test boundary-past-the-accept-limit-the-503-is-bare
  "A STATED LIMIT (ADR 0015, \"HTTP server\"): no Problem and no X-Request-ID;
and no page."
  (bd-with (port world application)
    (let ((open '()))
      (unwind-protect
           (progn
             ;; 16 handlers and an accept limit of 48
             (dotimes (n 48) (push (hc-open port) open))
             (sleep 0.3)
             (multiple-value-bind (text) (hc-exchange port (bd-target "/health") :timeout 5)
               (is eql 503 (hc-parse-response text))
               (false (search "<" text))
               (false (search "Server:" text))
               (true (search "Content-Length: 0" text))))
        (mapc #'hc-close open)))))

;;; Standard error (CD-14)

(define-test boundary-nothing-but-events-is-printed
  "A request whose character set the server does not know makes it warn; a
client that resets its connection makes Clack print the write error."
  (let ((seen nil))
    (multiple-value-bind (condition out err)
        (ls-call-capturing
         (lambda ()
           (bd-with (port world application)
             (setf seen world)
             (is eql 200 (bd-get port "/api/v1/bd/ok"
                                 "Content-Type: text/plain; charset=nope-secret"))
             (dolist (path '("/api/v1/bd/ok" "/nowhere" "/api/v1/bd/%zz"))
               (let ((client (hc-open port)))
                 (hc-send client (bd-target path))
                 (hc-reset client)))
             (let ((client (hc-open port)))
               (hc-send client (bd-target "/api/v1/bd/hold"))
               (dp-wait-until (lambda () (= 1 (application-in-flight application))))
               (hc-reset client)
               (sleep 0.1)
               (sb-thread:signal-semaphore *bd-hold*))
             (sleep 0.5))))
      (is eq nil condition)
      (is equal "" err)
      (is equal "" out))
    (true (bd-events seen "server_warning"))
    (false (search "nope" (prin1-to-string (fk-reported seen)) :test #'char-equal))
    (true (bd-events seen "response_write_failed"))))

(define-test boundary-a-body-no-operation-takes-does-not-lose-the-response
  "The library never reads it. One request per connection: the connection is
closed with the rest unread, and the response has arrived."
  (bd-with (port world application)
    (dolist (size '(100 100000 8000000))
      (let ((client (hc-open port)))
        (unwind-protect
             (progn
               (handler-case
                   (progn (hc-send client (bd-lines "POST /nowhere HTTP/1.1" "Host: h"
                                                    (format nil "Content-Length: ~D" size)))
                          (hc-send client (make-string size :initial-element #\b)))
                 (sb-bsd-sockets:socket-error () nil))
               (multiple-value-bind (text why) (hc-read-all client)
                 (is eq :closed why)
                 (is eql 404 (hc-parse-response text) "~D octets" size)))
          (hc-close client))))))

;;; The request log

(define-test boundary-each-request-is-logged-once-with-nothing-of-the-request
  (bd-with (port world application)
    (flet ((logged (text)
             (let* ((headers (nth-value 1 (bd-send port text)))
                    (identifier (bd-header headers "x-request-id"))
                    (events (remove identifier (bd-events world "request_completed")
                                    :key (lambda (fields) (bd-field fields "request_id"))
                                    :test-not #'equal)))
               (is = 1 (length events) text)
               (true (typep (bd-field (first events) "duration_ms") '(integer 0)) text)
               (bd-without (first events) "request_id" "duration_ms"))))
      (is equal '("method" "GET" "status" 200 "operation" "bd.item" "service" "bd")
          (logged (bd-lines "GET /api/v1/bd/items/path-secret?q=query-secret HTTP/1.1"
                            "Host: h" "Authorization: header-secret")))
      (is equal '("method" "GET" "status" 200) (logged (bd-target "/health")))
      (is equal '("method" "GET" "status" 404) (logged (bd-target "/path-secret")))
      (is equal '("method" "DELETE" "status" 405)
          (logged (bd-lines "DELETE /api/v1/bd/post HTTP/1.1" "Host: h")))
      (is equal '("method" "GET" "status" 400) (logged (bd-target "/path-secret%2F")))
      (is equal '("method" "GET" "status" 400) (logged (bd-target "/path-secret%zz")))
      (is equal '("method" "GET" "status" 401 "operation" "bd.secret" "service" "bd")
          (logged (bd-target "/api/v1/bd/secret")))
      (is equal '("method" "GET" "status" 500 "operation" "bd.boom" "service" "bd")
          (logged (bd-target "/api/v1/bd/boom"))))
    (false (search "secret-" (prin1-to-string (fk-reported world))))
    (false (search "-secret" (prin1-to-string (fk-reported world))))))

;;; The catalog at startup (decision 11)

(define-test boundary-a-catalog-that-lacks-a-code-fails-the-start
  "The library checks the codes it answers with; the application checks its
own. Nothing is constructed and nothing listens."
  (dolist (problems (list (remove "service_unavailable" (konbini.app:application-problems)
                                  :key (lambda (entry) (getf entry :code)) :test #'string=)
                          (remove "internal_error" (konbini.app:application-problems)
                                  :key (lambda (entry) (getf entry :code)) :test #'string=)
                          '()
                          :junk))
    (let* ((world (make-fk-world))
           (profile (fk-chain-profile world nil))
           (listener (make-fk-listener))
           (application (make-application
                         profile
                         (st-assemble-profile-configuration
                          profile :reader (lambda () (fk-database-pairs profile)))
                         :problems problems
                         :random-octets (fk-random world)
                         :lock-function (fk-lock-function world)
                         :listen-function (fk-listen-function listener)
                         :on-event (fk-recording-on-event world))))
      (setf (fk-world-application world) application)
      (is eq :stopped (start-application! application))
      (is equal '(("application" . "problems_invalid"))
          (final-report-failures (application-final-report application)))
      (is = 0 (fk-listener-binds listener))
      (is equal '() (application-services application))
      (is equal "problems_invalid"
          (bd-field (first (bd-events world "startup_refused")) "reason")))))

;;; A Content-Type the server cannot read

(defparameter *bd-bad-content-types*
  '("Content-Type:" "Content-Type: /" "Content-Type: a/b; =" "Content-Type: a/b; charset=\""))

(define-test boundary-a-content-type-the-server-cannot-read-is-a-problem
  "Hunchentoot parses the header before it gives out the body stream and
signals. With a large declared length its own page would allocate it."
  (bd-with (port world application)
    (dolist (header *bd-bad-content-types*)
      (dolist (length '("0" "40000000" "3000000000"))
        (multiple-value-bind (seconds values)
            (ls-seconds (lambda ()
                          (bd-problem port 400 "malformed_request"
                                      (bd-lines "GET /health HTTP/1.1" "Host: h" header
                                                (format nil "Content-Length: ~A" length)))
                          t))
          (declare (ignore values))
          (true (< seconds 1.5) "~A ~A took ~As" header length seconds))))
    (is eql 200 (bd-get port "/health"))))

(define-test boundary-a-server-answer-that-fails-is-empty-and-reads-nothing
  "An error while the application answers in the server's place must not reach
Hunchentoot's own page."
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (lambda (arrival)
                                       (cond ((getf arrival :notice)
                                              (ls-log! log (getf arrival :notice))
                                              nil)
                                             ((getf arrival :server-status)
                                              (error "SERVER-ANSWER-SECRET"))
                                             (t (list 200 '() "")))))
      (multiple-value-bind (seconds values)
          (ls-seconds (lambda ()
                        (bd-send port (bd-lines "GET /%zz HTTP/1.1" "Host: h"
                                                "Content-Length: 3000000000")
                                 :timeout 2)))
        (true (< seconds 1.5))
        (destructuring-bind (status headers body raw) values
          (declare (ignore headers))
          (is eql 400 status)
          (is equal "" body)
          (dolist (word '("<html" "Server:" "SECRET" "SBCL"))
            (false (search word raw :test #'char-equal) word))))
      (true (member "server_answer_failed" (ls-entries log) :test #'equal)))))

(define-test boundary-a-response-that-failed-on-its-way-out-is-not-answered-again
  "The server asks for a body when a response of the application failed before
its status line: nothing is added and the application is not asked again."
  (let ((log (make-ls-log)))
    (ls-with-listener (listener port (lambda (arrival)
                                       (cond ((getf arrival :notice) nil)
                                             ((equal "/broken" (getf arrival :target))
                                              (ls-log! log (getf arrival :server-status))
                                              ;; 5 is no header name
                                              (list 400 (list :x-request-id "the-id" 5 "x") ""))
                                             (t (ls-log! log (getf arrival :server-status))
                                                (list 200 '() "")))))
      (let ((before (length (ls-entries log))))
        (multiple-value-bind (status headers body) (bd-get port "/broken")
          (is eql 400 status)
          (is equal "the-id" (bd-header headers "x-request-id"))
          (is equal "" body))
        (is = (1+ before) (length (ls-entries log)))))))

;;; The catalog

(defparameter *bd-catalog-table*
  '(("malformed_request" . 400) ("insecure_transport" . 403) ("unauthorized" . 401)
    ("forbidden" . 403) ("not_found" . 404) ("method_not_allowed" . 405)
    ("not_acceptable" . 406) ("conflict" . 409) ("idempotency_key_reused" . 409)
    ("precondition_failed" . 412) ("payload_too_large" . 413)
    ("unsupported_media_type" . 415) ("validation_error" . 422) ("invalid_cursor" . 422)
    ("precondition_required" . 428) ("rate_limited" . 429)
    ("request_header_fields_too_large" . 431) ("internal_error" . 500)
    ("upstream_failure" . 502) ("service_unavailable" . 503))
  "From ADR 0003, \"Client and server errors\", and ADR 0014 for
insecure_transport; invalid_cursor and idempotency_key_reused from ADR 0003.")

(define-test boundary-the-catalog-has-the-records-codes-and-statuses
  (flet ((by-code (pairs) (sort (copy-list pairs) #'string< :key #'car)))
    (is equal (by-code *bd-catalog-table*)
        (by-code (mapcar (lambda (entry) (cons (getf entry :code) (getf entry :status)))
                         (konbini.app:application-problems))))))

(define-test boundary-a-catalog-with-a-wrong-status-is-refused-at-startup
  "For every code the application answers with itself."
  (dolist (code '("malformed_request" "unauthorized" "not_found" "method_not_allowed"
                  "request_header_fields_too_large" "internal_error" "service_unavailable"))
    (let ((problems (mapcar (lambda (entry)
                              (if (string= code (getf entry :code))
                                  (list* :status 418 (alexandria:remove-from-plist entry :status))
                                  entry))
                            (konbini.app:application-problems))))
      (multiple-value-bind (catalog report) (konbini.app::read-application-catalog problems)
        (false catalog code)
        (true (stringp report) code)))))

;;; The Host header

(define-test boundary-a-malformed-host-is-a-malformed-request
  (bd-with (port world application)
    (dolist (host '("a:b:c" "::1" "[::1" "[::1]x" "h:x" "[abc]"))
      (bd-problem port 400 "malformed_request"
                  (bd-lines "GET /api/v1/bd/ok HTTP/1.1" (format nil "Host: ~A" host))))
    (is = 0 (length *bd-requests*))
    (is equal '() (bd-events world "request_failed"))))

(define-test boundary-a-bracketed-ipv6-host-is-served
  (bd-with (port world application)
    (dolist (host '("[::1]" "[::1]:8080" "[2001:db8::1]:80"))
      (setf *bd-requests* '())
      (multiple-value-bind (status headers body)
          (bd-send port (bd-lines "GET /api/v1/bd/ok?a=1 HTTP/1.1" (format nil "Host: ~A" host)))
        (is eql 200 status host)
        (is equal "ok" body host)
        (false (bd-header headers "server") host)
        (true (konbini.lib.uuidv7:uuidv7? (bd-header headers "x-request-id")) host))
      (is equal host (bd-header (getf (first *bd-requests*) :headers) "host"))
      (is equal '(("a" . "1")) (getf (first *bd-requests*) :query)))
    (is eql 200 (bd-send port (bd-lines "GET /health HTTP/1.1" "Host: [::1]:8080")))
    (bd-problem port 404 "not_found" (bd-lines "GET /nowhere HTTP/1.1" "Host: [::1]"))
    ;; no length of it is allocated
    (multiple-value-bind (seconds values)
        (ls-seconds (lambda ()
                      (bd-send port (bd-lines "GET /health HTTP/1.1" "Host: [::1]"
                                              "Content-Length: 3000000000")
                               :timeout 2)))
      (true (< seconds 1.5))
      (is eql 200 (first values)))
    (is equal '() (bd-events world "request_failed"))))

;;; A handler's answer that cannot be written

(define-test boundary-an-answer-that-cannot-be-written-is-a-500
  (let ((seen nil))
    (multiple-value-bind (condition out err)
        (ls-call-capturing
         (lambda ()
           (bd-with (port world application)
             (setf seen world)
             (dolist (path '("surrogate" "json-surrogate" "header-euro" "header-newline"
                             "header-name" "content-length" "server" "transfer-encoding"))
               (let ((target (format nil "/api/v1/bd/w/~A" path)))
                 (multiple-value-bind (headers body) (bd-problem port 500 "internal_error"
                                                                 (bd-target target))
                   (false (bd-header headers "server") path)
                   (false (bd-header headers "x-bad") path)
                   (false (search "secret" body) path)
                   (let ((identifier (bd-header headers "x-request-id")))
                     (is = 500 (bd-field (find identifier (bd-events world "request_completed")
                                               :key (lambda (f) (bd-field f "request_id"))
                                               :test #'equal)
                                         "status")
                         path)
                     (true (find identifier (bd-events world "request_failed")
                                 :key (lambda (f) (bd-field f "request_id"))
                                 :test #'equal)
                           path))))))))
      (is eq nil condition)
      (is equal "" err)
      (is equal "" out))
    (false (bd-events seen "response_write_failed"))))

;;; request_failed

(define-test boundary-a-failure-is-logged-with-the-condition-type
  (bd-with (port world application)
    (bd-get port "/api/v1/bd/boom")
    (let ((fields (first (bd-events world "request_failed"))))
      (is equal "SIMPLE-ERROR" (bd-field fields "condition"))
      (false (search "BOOM" (prin1-to-string (fk-reported world)))))))

;;; The listener's own probe

(define-test boundary-a-start-logs-no-failed-write
  (dotimes (n 5)
    (bd-with (port world application)
      (sleep 0.1)
      (is equal '() (bd-events world "response_write_failed"))
      (is = 1 (length (bd-events world "request_completed"))))))

;;; The exact fields of the events

(defun bd-names (fields)
  "The names of FIELDS, names and values in turn."
  (serapeum:nlet next ((rest fields) (names '()))
    (if (endp rest)
        (nreverse names)
        (next (cddr rest) (cons (first rest) names)))))

(defun bd-last (world code)
  (car (last (bd-events world code))))

(define-test boundary-the-events-hold-these-fields-and-no-others
  (bd-with (port world application :pairs '(("application.request.max-in-flight" . "1")))
    (flet ((get-secret (method path)
             (bd-send port (bd-lines (format nil "~A ~A?q=target-secret HTTP/1.1" method path)
                                     "Host: h" "Authorization: header-secret"
                                     "Cookie: cookie-secret" "X-Request-ID: client-1"))))
      (get-secret "GET" "/api/v1/bd/ok")
      (is equal '("request_id" "client_request_id")
          (bd-names (bd-last world "client_request_id")))
      (is equal '("request_id" "method" "status" "operation" "service" "duration_ms")
          (bd-names (bd-last world "request_completed")))
      (get-secret "HEAD" "/api/v1/bd/json")
      (is equal "HEAD" (bd-field (bd-last world "request_completed") "method"))
      (is equal '("request_id" "method" "status" "operation" "service" "duration_ms")
          (bd-names (bd-last world "request_completed")))
      (get-secret "GET" "/api/v1/bd/boom")
      (is equal '("service" "request_id" "condition")
          (bd-names (bd-last world "request_failed")))
      (let ((holder (hc-open port)))
        (unwind-protect
             (progn
               (hc-send holder (bd-target "/api/v1/bd/hold"))
               (dp-wait-until (lambda () (= 1 (application-in-flight application))))
               (get-secret "GET" "/api/v1/bd/ok")
               (is equal '("request_id" "method" "status" "duration_ms")
                   (bd-names (bd-last world "request_completed")))
               (is = 503 (bd-field (bd-last world "request_completed") "status")))
          (sb-thread:signal-semaphore *bd-hold*)
          (hc-read-all holder)
          (hc-close holder)))
      (bd-get port "/api/v1/bd/ok" "Content-Type: text/plain; charset=nope")
      (is equal '("condition") (bd-names (bd-last world "server_warning")))
      (let ((client (hc-open port)))
        (hc-send client (bd-target "/api/v1/bd/hold"))
        (dp-wait-until (lambda () (= 1 (application-in-flight application))))
        (hc-reset client)
        (sleep 0.1)
        (sb-thread:signal-semaphore *bd-hold*))
      (dp-wait-until (lambda () (bd-events world "response_write_failed")))
      (is equal '("condition" "request_id")
          (bd-names (bd-last world "response_write_failed"))))
    (false (search "-secret" (prin1-to-string (fk-reported world))))))

(define-test boundary-the-duration-is-that-of-the-application-clock
  (let ((now 1000))
    (bd-with (port world application :clock (lambda () now))
      (setf *bd-tick* (lambda () (incf now 250)))
      (bd-get port "/api/v1/bd/tick")
      (is = 250 (bd-field (bd-last world "request_completed") "duration_ms")))))

(define-test boundary-the-default-identifier-carries-the-wall-clock
  (bd-with (port world application)
    (let* ((identifier (bd-header (nth-value 1 (bd-get port "/health")) "x-request-id"))
           (milliseconds (konbini.lib.uuidv7:parse-uuidv7 identifier))
           (now (* 1000 (- (get-universal-time) (encode-universal-time 0 0 0 1 1 1970 0)))))
      (true (< (abs (- now milliseconds)) 10000) "~D against ~D" milliseconds now))))

(define-test boundary-a-bad-query-is-refused-outside-the-api-too
  (bd-with (port world application)
    (bd-problem port 400 "malformed_request" (bd-target "/health?a=%00"))
    (bd-problem port 400 "malformed_request" (bd-target "/health/ready?a=%ff"))))
