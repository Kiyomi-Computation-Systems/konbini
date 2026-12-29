(in-package #:konbini.service.spine-echo.http)

(defconstant +heap-array-size+ 10000000
  "The length of each array /exhaust-heap keeps (80 MB).")

(defconstant +collect-conses+ 18000000
  "The number of conses /collect keeps live: 16 bytes each,
about 275 MiB.")

(defun %ping (context request input)
  "The /ping operation: answer \"pong\" at once."
  (declare (ignore context request input))
  (list 200 '(:content-type "text/plain") "pong"))

(defun %exhaust-the-stack (depth)
  "Recurse without end, in no tail position, until the control stack of the
calling thread is exhausted. It never returns normally."
  (declare (notinline %exhaust-the-stack))
  (1+ (%exhaust-the-stack (1+ depth))))

(defun %exhaust (context request input)
  "The /exhaust operation (ADR 0015 AC 8): exhaust the control stack of the
calling thread. It handles nothing and never returns normally."
  (declare (ignore context request input))
  (%exhaust-the-stack 0))

(defun %exhaust-heap (context request input)
  "The /exhaust-heap operation (WP11a): allocate large arrays and keep every one
until the heap is exhausted. It handles nothing and never answers."
  (declare (ignore context request input))
  (labels ((keep (kept)
             (keep (cons (make-array +heap-array-size+ :initial-element 0) kept))))
    (keep '())))

(defun %exhaust-heap-slowly (context request input)
  "The /exhaust-heap-slowly operation (WP11a): keep small objects, one cons at a
time, until the heap is exhausted, so that almost nothing is free when it
is. It handles nothing and never answers."
  (declare (ignore context request input))
  (labels ((keep (kept count)
             (keep (cons count kept) (1+ count))))
    (keep '() 0)))

(defun %spawn-error (context request input)
  "The /spawn-error operation (WP11a): start a thread that signals the fixture's
own error and handles nothing, do not join it, and answer \"spawned\" with a
line feed."
  (declare (ignore context request input))
  (sb-thread:make-thread (lambda () (error 'spine-echo-fault :step "spawn-error"))
                         :name "spine-echo failing thread")
  (list 200 '(:content-type "text/plain") (format nil "spawned~%")))

(defun %collect (context request input)
  "The /collect operation (WP11a): build +COLLECT-CONSES+ live conses, run one
full collection while they are referenced, check the list survived whole,
let it go, and answer \"collected\" with a line feed."
  (declare (ignore context request input))
  (let ((live (labels ((build (count list)
                         (if (= count +collect-conses+)
                             list
                             (build (1+ count) (cons count list)))))
                (build 0 '()))))
    (sb-ext:gc :full t)
    ;; Used after the collection, so the list is live during it.
    (let ((survivors (length live)))
      (unless (= survivors +collect-conses+)
        (error 'spine-echo-fault :step "collect"))))
  (list 200 '(:content-type "text/plain") (format nil "collected~%")))

(defun %hold (echo)
  "The handler of /hold for ECHO: the request is held in ECHO (HOLD-REQUEST!)
until RELEASE-HELD-REQUESTS! (200, \"held\"), the end of the echo's
test.hold-ms (200, \"held\"), or, when test.hold-heeds-cancel is true, the
request's :CANCELLED? function answering true (a refusal
\"service_unavailable\", which the application answers as its 503 Problem)."
  (lambda (context request input)
    (declare (ignore context input))
    (ecase (hold-request! echo (getf request :cancelled?))
      ((:released :timed-out) (list 200 (list :content-type "text/plain") "held"))
      (:cancelled (make-refusal "service_unavailable")))))

(defun %operation (id template handler-for)
  "The data of one unauthenticated, non-JSON GET operation of spine-echo: its
public identifier \"spine-echo.\" and ID, its TEMPLATE, and a handler factory
that gives the handler HANDLER-FOR makes for the echo (a function of the echo)
to the application."
  (list :method :get
        :template template
        :operation-id (concatenate 'string "spine-echo." id)
        :kind :non-json
        :policy :public
        :contract (concatenate 'string "spine-echo/" id)
        :request (list :authentication :none)
        :handler-factory (lambda (echo context)
                           (declare (ignore context))
                           (make-operation-stages :handler (funcall handler-for echo)))))

(defun %submit (context request input)
  "The /submit operation (WP14): answer \"submitted\" once the stages have read
and parsed the JSON body."
  (declare (ignore context request input))
  (list 200 '(:content-type "text/plain") "submitted"))

(defun %private (context request input)
  "The /private operation (WP14): answer \"private\". The stages give it a
request only with a principal."
  (declare (ignore context request input))
  (list 200 '(:content-type "text/plain") "private"))

(defun %post-operation (id template handler authentication)
  "The data of one non-JSON POST operation of spine-echo that takes a JSON body
and declares AUTHENTICATION, as %OPERATION describes the rest."
  (list :method :post
        :template template
        :operation-id (concatenate 'string "spine-echo." id)
        :kind :non-json
        :policy (if (eq :none authentication) :public '(:authentication))
        :contract (concatenate 'string "spine-echo/" id)
        :request (list :authentication authentication :body :json)
        :handler-factory (lambda (echo context)
                           (declare (ignore echo context))
                           (make-operation-stages :handler handler))))

(defun spine-echo-manifest ()
  "The route manifest of the echo fixture, as plain data for the application to
read (a fresh list on each call): seven unauthenticated GET operations and two
POST operations with a JSON body, all of the non-JSON kind, with a
contract reference each and the policy :PUBLIC, or (:AUTHENTICATION) for the one
that needs a credential.

- /ping (\"spine-echo.ping\"): 200, text/plain, \"pong\", at once.
- /hold (\"spine-echo.hold\"): the request is held in the echo (see %HOLD).
- /exhaust (\"spine-echo.exhaust\"): exhausts the control stack of the calling
  thread.
- /exhaust-heap (\"spine-echo.exhaustHeap\"), /exhaust-heap-slowly
  (\"spine-echo.exhaustHeapSlowly\"): exhaust the heap, with arrays of 80 MB or
  one cons at a time.
- /spawn-error (\"spine-echo.spawnError\"): starts a thread that signals an
  error nothing handles; 200, \"spawned\".
- /collect (\"spine-echo.collect\"): one full collection over about 275 MiB of
  live conses; 200, \"collected\".
- POST /submit (\"spine-echo.submit\"): unauthenticated; 200, \"submitted\".
- POST /private (\"spine-echo.private\"): the one operation of the fixtures that
  requires authentication; 200, \"private\". A built profile denies it.

The handler factory of each is called with the echo, a SPINE-ECHO, and the
context of the application, and answers the operation's stages. A handler
takes the request context, the request, the property list the application
makes (:METHOD :PATH :PATH-PARAMETERS :QUERY :HEADERS :REQUEST-ID
:PEER-ADDRESS :CANCELLED?), and the input, and returns (STATUS HEADERS
BODY), or for /hold, cancelled, a refusal."
  (list :operations
        (list (%operation "ping" "/ping" (constantly #'%ping))
              (%operation "hold" "/hold" #'%hold)
              (%operation "exhaust" "/exhaust" (constantly #'%exhaust))
              (%operation "exhaustHeap" "/exhaust-heap" (constantly #'%exhaust-heap))
              (%operation "exhaustHeapSlowly" "/exhaust-heap-slowly"
                          (constantly #'%exhaust-heap-slowly))
              (%operation "spawnError" "/spawn-error" (constantly #'%spawn-error))
              (%operation "collect" "/collect" (constantly #'%collect))
              (%post-operation "submit" "/submit" #'%submit :none)
              (%post-operation "private" "/private" #'%private :required))))
