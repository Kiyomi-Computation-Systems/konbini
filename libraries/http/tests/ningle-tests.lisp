(in-package #:konbini.lib.http.tests)

;;;; What Ningle does with a request's body, shown before the library builds
;;;; on it (decision 9 of the Phase 2 plan). Ningle makes a Lack request for
;;;; every call, and Lack parses the body it is handed before Ningle routes.
;;;; So the library never hands Ningle a body. Helpers of this file are
;;;; prefixed NINGLE-.

(defclass ningle-counting-stream (sb-gray:fundamental-binary-input-stream)
  ((left :initarg :left :accessor ningle-left)
   (taken :initform 0 :accessor ningle-taken))
  (:documentation "A body of LEFT octets that counts the octets read from it."))

(defmethod sb-gray:stream-read-byte ((stream ningle-counting-stream))
  (cond ((plusp (ningle-left stream))
         (decf (ningle-left stream))
         (incf (ningle-taken stream))
         65)
        (t :eof)))

(defmethod sb-gray:stream-read-sequence ((stream ningle-counting-stream) sequence
                                         &optional (start 0) end)
  (let ((count (min (ningle-left stream) (- (or end (length sequence)) start))))
    (fill sequence 65 :start start :end (+ start count))
    (decf (ningle-left stream) count)
    (incf (ningle-taken stream) count)
    (+ start count)))

(defmethod stream-element-type ((stream ningle-counting-stream))
  '(unsigned-byte 8))

(defun ningle-environment (method path content-type size body)
  "A request environment as Clack makes one, with BODY as its body stream
when BODY is not NIL, and no body at all otherwise."
  (let ((headers (make-hash-table :test 'equal)))
    (when content-type
      (setf (gethash "content-type" headers) content-type))
    (setf (gethash "content-length" headers) (princ-to-string size))
    (append (list :request-method method :script-name "" :path-info path
                  :request-uri path :query-string nil :server-name "localhost"
                  :server-port 8080 :server-protocol :http/1.1 :url-scheme "http"
                  :content-type content-type :content-length size :headers headers)
            (when body (list :raw-body body)))))

(defun ningle-outcome (method path content-type &key (hand-over-the-body? t))
  "Send a request with a body of 1 MiB through a Ningle application with one
route, POST /api/v1/things. A list: the status Ningle answered, the octets
read from the body in all, and the octets that had been read when the
route's handler ran (:NOT-RUN when it did not)."
  (let* ((size 1048576)
         (body (make-instance 'ningle-counting-stream :left size))
         (at-handler :not-run)
         (application (make-instance 'ningle:app)))
    (setf (ningle:route application "/api/v1/things" :method :post)
          (lambda (parameters)
            (declare (ignore parameters))
            (setf at-handler (ningle-taken body))
            "made"))
    (let ((response (lack.component:call
                     application
                     (ningle-environment method path content-type size
                                         (and hand-over-the-body? body)))))
      (list (first response) (ningle-taken body) at-handler))))

(define-test ningle-reads-a-whole-json-body-before-it-routes
  ;; The hazard: a path that does not exist costs the whole body.
  (is equal '(404 1048576 :not-run)
      (ningle-outcome :post "/api/v1/nowhere" "application/json"))
  (is equal '(404 1048576 :not-run)
      (ningle-outcome :post "/api/v1/nowhere" "application/x-www-form-urlencoded"))
  (is equal '(200 1048576 1048576)
      (ningle-outcome :post "/api/v1/things" "application/json")))

(define-test ningle-given-no-body-reads-none-and-still-routes
  (is equal '(404 0 :not-run)
      (ningle-outcome :post "/api/v1/nowhere" "application/json" :hand-over-the-body? nil))
  (is equal '(200 0 0)
      (ningle-outcome :post "/api/v1/things" "application/json" :hand-over-the-body? nil)))

(define-test ningle-answers-404-for-a-known-path-and-another-method
  ;; So 405 and its Allow set come from the route table, not from Ningle.
  (is equal '(404 0 :not-run)
      (ningle-outcome :put "/api/v1/things" "application/json" :hand-over-the-body? nil)))
