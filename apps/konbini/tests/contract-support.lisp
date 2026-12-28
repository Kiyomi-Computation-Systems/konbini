;;;; The recorder of the HTTP contract suite (ADR 0008, "Route manifest and
;;;; coverage gate"; ADR 0003, "Contract coverage"): every response a test
;;;; receives is held to the composed document, and each one of an operation is
;;;; an entry of the ledger.

(in-package #:konbini.app.tests)

(defstruct (ct-recorder (:copier nil))
  "DOCUMENT, the composed document the responses are held to, and OBSERVATIONS,
the ledger: (OPERATION-ID STATUS CONTENT-TYPE), newest first."
  (document nil :read-only t)
  (observations '()))

(defun ct-record! (recorder operation-id status headers body &key head?)
  "Hold the response STATUS, HEADERS (an alist of (lowercase-name . value)) and
BODY (octets or NIL) to the document of RECORDER, as an answer of OPERATION-ID,
or of none when NIL, and add it to the ledger when it is one's. The answer to a
HEAD request (HEAD?) is held to the document and left out of the ledger: its
bodyless pair is no pair of the GET it is derived from. The findings of
RESPONSE-FINDINGS."
  (let ((content-type (cdr (assoc "content-type" headers :test #'string=))))
    (when (and operation-id (not head?))
      (push (list operation-id status content-type) (ct-recorder-observations recorder)))
    (konbini.lib.openapi:response-findings (ct-recorder-document recorder) operation-id
                                           status content-type headers body :head? head?)))

(defun ct-findings-text (findings)
  "FINDINGS as data that a failing assertion prints."
  (mapcar (lambda (finding)
            (list (konbini.lib.openapi:finding-reason finding)
                  (konbini.lib.openapi:finding-pointer finding)
                  (konbini.lib.openapi:finding-detail finding)))
          findings))

;;; The requests

(defun ct-request-text (method target headers body)
  "The bytes, as a string, of a request with METHOD, a keyword, for TARGET with
HEADERS, (NAME . VALUE) strings, and BODY, a string or NIL. A Content-Length
of BODY is added unless HEADERS give one."
  (let ((crlf (coerce (list #\Return #\Linefeed) 'string))
        (headers (append (list (cons "Host" "127.0.0.1"))
                         headers
                         (if (and body (not (assoc "Content-Length" headers :test #'string-equal)))
                             (list (cons "Content-Length" (princ-to-string (length body))))
                             '()))))
    (with-output-to-string (out)
      (format out "~A ~A HTTP/1.1~A" method target crlf)
      (mapc (lambda (header) (format out "~A: ~A~A" (car header) (cdr header) crlf)) headers)
      (write-string crlf out)
      (when body (write-string body out)))))

(defun ct-path (target)
  "TARGET without its query."
  (subseq target 0 (position #\? target)))

(defun ct-operation (recorder method target)
  "The operationId of the operation of RECORDER's document that the application
serves METHOD on TARGET with, or NIL: the path is read as the application reads
it, and a method that no operation may declare is no operation's. The query has
no say: a request refused for its query is still its path's operation's."
  (let ((path (and (member method konbini.lib.http:+route-methods+)
                   (values (parse-request-target (ct-path target))))))
    (and path
         (values (konbini.lib.openapi:find-operation (ct-recorder-document recorder)
                                                     method path)))))

(defun ct-answer! (recorder method target text)
  "What RECORDER makes of the raw response TEXT to a request of METHOD for
TARGET: five values, the status, the operationId (CT-OPERATION) or NIL, the
findings, the headers and the body's octets."
  (multiple-value-bind (status headers body) (hc-parse-response text)
    (let ((operation-id (ct-operation recorder method target))
          (octets (and body (plusp (length body))
                       (sb-ext:string-to-octets body :external-format :utf-8))))
      (values status
              operation-id
              (and status
                   (ct-record! recorder operation-id status headers octets
                               :head? (eq method :head)))
              headers
              octets))))

(defun ct-send! (recorder port method target &key headers body)
  "Send one request to PORT and record its answer: the values of CT-ANSWER!."
  (ct-answer! recorder method target
              (hc-exchange port (ct-request-text method target headers body) :timeout 30)))

(defun ct-check! (recorder port method target expected-status expected-operation
                  &key headers body)
  "Send one request and assert its status, its operation and that it holds to
the document. The response's headers."
  (multiple-value-bind (status operation findings response-headers)
      (ct-send! recorder port method target :headers headers :body body)
    (is eql expected-status status "~A ~A" method target)
    (is equal expected-operation operation "the operation of ~A ~A" method target)
    (is equal '() (ct-findings-text findings) "~A ~A answered ~D" method target status)
    response-headers))

;;; The listener with one addition

(alexandria:define-constant +ct-server-status-header+ "x-ct-server-status"
  :test #'string=
  :documentation
  "A request with this header is handed to the application as one the server
could not make a request of, which the listener does with :SERVER-STATUS 500.
An arranged answer: the suite uses it for the operations whose 500 no client
can cause at will.")

(defun ct-listen-function ()
  "The real listener's listen function, with +CT-SERVER-STATUS-HEADER+."
  (let ((real (make-listen-function)))
    (lambda (handler settings context)
      (funcall real
               (lambda (arrival)
                 (funcall handler
                          (if (and (not (getf arrival :notice))
                                   (assoc +ct-server-status-header+ (getf arrival :headers)
                                          :test #'string=))
                              (list* :server-status 500 :read-chunk (constantly nil) arrival)
                              arrival)))
               settings context))))
