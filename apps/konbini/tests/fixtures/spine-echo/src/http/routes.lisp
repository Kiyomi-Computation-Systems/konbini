(in-package #:konbini.service.spine-echo.http)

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

(defun make-spine-echo-routes (echo)
  "The routes of ECHO, a SPINE-ECHO, as a fresh list of (METHOD PATH HANDLER),
all relative:

- (:GET \"/ping\"): 200, text/plain, \"pong\", at once.
- (:GET \"/hold\"): the request is held in ECHO (HOLD-REQUEST!) until
  RELEASE-HELD-REQUESTS! (200, \"held\"), the end of the echo's test.hold-ms
  (200, \"held\"), or, when test.hold-heeds-cancel is true, the request's
  :CANCELLED? function answering true (503, \"cancelled\").
- (:GET \"/exhaust\"): exhausts the control stack of the calling thread.

A handler takes the request, a property list (:METHOD :PATH :QUERY-STRING
:CANCELLED?), and returns (STATUS HEADERS BODY)."
  (list (list :get "/ping" #'%ping)
        (list :get "/hold"
              (lambda (request)
                (ecase (hold-request! echo (getf request :cancelled?))
                  ((:released :timed-out) (list 200 (list :content-type "text/plain") "held"))
                  (:cancelled (list 503 (list :content-type "text/plain") "cancelled")))))
        (list :get "/exhaust" #'%exhaust)))
