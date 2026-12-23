(in-package #:konbini.service.spine-echo.http)

(defconstant +heap-array-size+ 10000000
  "The length of each array /exhaust-heap keeps (80 MB).")

(defconstant +collect-conses+ 18000000
  "The number of conses /collect keeps live: 16 bytes each,
about 275 MiB.")

(defun %ping (request)
  "The /ping route: answer \"pong\" at once."
  (declare (ignore request))
  (list 200 '(:content-type "text/plain") "pong"))

(defun %exhaust-the-stack (depth)
  "Recurse without end, in no tail position, until the control stack of the
calling thread is exhausted. It never returns normally."
  (declare (notinline %exhaust-the-stack))
  (1+ (%exhaust-the-stack (1+ depth))))

(defun %exhaust (request)
  "The /exhaust route (ADR 0015 AC 8): exhaust the control stack of the
calling thread. It handles nothing and never returns normally."
  (declare (ignore request))
  (%exhaust-the-stack 0))

(defun %exhaust-heap (request)
  "The /exhaust-heap route (WP11a): allocate large arrays and keep every one
until the heap is exhausted. It handles nothing and never answers."
  (declare (ignore request))
  (labels ((keep (kept)
             (keep (cons (make-array +heap-array-size+ :initial-element 0) kept))))
    (keep '())))

(defun %exhaust-heap-slowly (request)
  "The /exhaust-heap-slowly route (WP11a): keep small objects, one cons at a
time, until the heap is exhausted, so that almost nothing is free when it
is. It handles nothing and never answers."
  (declare (ignore request))
  (labels ((keep (kept count)
             (keep (cons count kept) (1+ count))))
    (keep '() 0)))

(defun %spawn-error (request)
  "The /spawn-error route (WP11a): start a thread that signals the fixture's
own error and handles nothing, do not join it, and answer \"spawned\" with a
line feed."
  (declare (ignore request))
  (sb-thread:make-thread (lambda () (error 'spine-echo-fault :step "spawn-error"))
                         :name "spine-echo failing thread")
  (list 200 '(:content-type "text/plain") (format nil "spawned~%")))

(defun %collect (request)
  "The /collect route (WP11a): build +COLLECT-CONSES+ live conses, run one
full collection while they are referenced, check the list survived whole,
let it go, and answer \"collected\" with a line feed."
  (declare (ignore request))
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

(defun make-spine-echo-routes (echo)
  "The routes of ECHO, a SPINE-ECHO, as a fresh list of (METHOD PATH HANDLER),
all relative:

- (:GET \"/ping\"): 200, text/plain, \"pong\", at once.
- (:GET \"/hold\"): the request is held in ECHO (HOLD-REQUEST!) until
  RELEASE-HELD-REQUESTS! (200, \"held\"), the end of the echo's test.hold-ms
  (200, \"held\"), or, when test.hold-heeds-cancel is true, the request's
  :CANCELLED? function answering true (503, \"cancelled\").
- (:GET \"/exhaust\"): exhausts the control stack of the calling thread.
- (:GET \"/exhaust-heap\"), (:GET \"/exhaust-heap-slowly\"): exhaust the
  heap, with arrays of 80 MB or one cons at a time.
- (:GET \"/spawn-error\"): starts a thread that signals an error nothing
  handles; 200, \"spawned\".
- (:GET \"/collect\"): one full collection over about 275 MiB of live conses;
  200, \"collected\".

A handler takes the request, a property list (:METHOD :PATH :QUERY-STRING
:CANCELLED?), and returns (STATUS HEADERS BODY)."
  (list (list :get "/ping" #'%ping)
        (list :get "/hold"
              (lambda (request)
                (ecase (hold-request! echo (getf request :cancelled?))
                  ((:released :timed-out) (list 200 (list :content-type "text/plain") "held"))
                  (:cancelled (list 503 (list :content-type "text/plain") "cancelled")))))
        (list :get "/exhaust" #'%exhaust)
        (list :get "/exhaust-heap" #'%exhaust-heap)
        (list :get "/exhaust-heap-slowly" #'%exhaust-heap-slowly)
        (list :get "/spawn-error" #'%spawn-error)
        (list :get "/collect" #'%collect)))
