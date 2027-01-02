;;;; The fields a caller adds to the request. An observation, and no case: the safety
;;;; contract needs conditional requests. It shows If-None-Match sent and a 304 that
;;;; comes back with no body, what the request looks like, and which fields the hop
;;;; refuses, each before anything is sent. The last line says pass or fail.

(in-package #:fetch-client)

(defparameter *problems* '())

(defun expect! (what true?)
  (unless true?
    (push what *problems*))
  true?)

(defun visible (text)
  "TEXT with every control character, and every one past ASCII, as its code."
  (with-output-to-string (stream)
    (map nil (lambda (character)
               (if (<= 32 (char-code character) 126)
                   (write-char character stream)
                   (format stream "<~D>" (char-code character))))
         text)))

(defun refusal-of (server header)
  "The text of the hop's refusal of HEADER, or :NOT-REFUSED."
  (handler-case (progn (fetch-one-hop "http://site.test/" (server-address server)
                                      (server-port server) :headers (list header))
                       :not-refused)
    (refused-header (condition) (visible (princ-to-string condition)))))

(section "a conditional request, answered 304 with the Content-Length of the page")
(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 304 Not Modified" "ETag: \"v1\""
                                           "Content-Length: 5000")))))
  (let ((outcome (observe-outcome
                  (fetch-one-hop "http://site.test/feed" (server-address server)
                                 (server-port server)
                                 :headers '(("If-None-Match" . "\"v1\"")
                                            ("If-Modified-Since"
                                             . "Fri, 01 Jan 2027 00:00:00 GMT")
                                            ("User-Agent" . "spike")
                                            ("X-Empty" . ""))))))
    (observe "the request" (append (server-lines server "REQUEST") (server-lines server "HEADER")))
    (expect! "a 304 without a body" (and (answer-p outcome)
                                         (= 304 (answer-status outcome))
                                         (zerop (length (answer-body outcome)))))
    (expect! "If-None-Match as given"
             (member "HEADER 1 If-None-Match: \"v1\"" (server-lines server "HEADER")
                     :test #'string=))))

(section "a 304 followed by a body it must not have")
(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 304 Not Modified" "Content-Length: 5")
                               "hello"))))
  (let ((outcome (observe-outcome
                  (fetch-one-hop "http://site.test/feed" (server-address server)
                                 (server-port server)
                                 :headers '(("If-None-Match" . "\"v1\""))))))
    (expect! "its body left alone" (and (answer-p outcome)
                                        (zerop (length (answer-body outcome)))))))

(section "fields the hop refuses")
(with-server (server (start-scripted-server!
                      `((:await-request)
                        (:send ,(http-head "HTTP/1.1 200 OK" "Content-Length: 0")))))
  (dolist (header (append
                   (mapcar (lambda (name) (cons name "x")) *own-headers*)
                   (list (cons "HOST" "evil.test")
                         (cons "X" (format nil "a~C~CX-Injected: 1" #\Return #\Newline))
                         (cons "X" (format nil "a~CX-Injected: 1" #\Newline))
                         (cons "X" (format nil "a~Cb" #\Return))
                         (cons "X" (format nil "a~Cb" #\Nul))
                         (cons "X" (format nil "a~C" (code-char 955)))
                         (cons (format nil "X~C~CY" #\Return #\Newline) "a")
                         (cons (format nil "X~C" #\Nul) "a")
                         (cons "Host: evil.test" "a")
                         (cons "Host " "evil.test")
                         (cons "X;" "")
                         (cons "" "a"))))
    (let ((shown (format nil "~A: ~A" (visible (car header)) (visible (cdr header)))))
      (expect! (format nil "~A refused" shown)
               (stringp (observe shown (refusal-of server header))))))
  (sleep 0.3)
  (expect! "no connection for a refused field"
           (zerop (observe "connections the server accepted" (server-connections server))))
  (section "an octet past ASCII, which an entity tag may hold")
  (observe "refused" (refusal-of server (cons "If-None-Match" (format nil "\"~C\"" (code-char 233)))))
  (wait-until (lambda () (server-lines server "HEADER")) :timeout 2)
  (observe "as received, character codes"
           (let ((line (find "If-None-Match" (server-lines server "HEADER") :test #'search)))
             (and line (map 'list #'char-code (subseq line (position #\" line)))))))

(section "conclusion")
(observe "request headers"
         (if *problems*
             (format nil "fail: not so: ~{~A~^; ~}" (reverse *problems*))
             "pass: a conditional request gets its 304 without a body, and every field listed is refused before anything is sent"))
