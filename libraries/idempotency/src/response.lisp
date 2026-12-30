(in-package #:konbini.lib.idempotency)

;;;; A stored response, and its headers as one text (ADR 0003, "Idempotency and
;;;; retries"). All pure. What a response says is the service's business.

(defstruct (stored-response (:copier nil) (:predicate nil)
                            (:constructor %make-stored-response
                                (%status %headers %media-type %body))
                            (:conc-name response-))
  "What a replay is made of. Immutable."
  (%status 200 :type (integer 200 599) :read-only t)
  (%headers '() :type list :read-only t)
  (%media-type nil :type (or null string) :read-only t)
  (%body nil :type (or null octet-vector) :read-only t))

(defmethod print-object ((response stored-response) stream)
  "Print the type only."
  (print-unreadable-object (response stream :type t)))

(defparameter *refused-headers*
  '(:content-type                       ; it has a place of its own
    :set-cookie                         ; a secret, and a replay would set it again
    ;; what the server writes for each answer itself
    :content-length :transfer-encoding :connection :server :date)
  "The headers that no record holds. This, with the rules of MAKE-STORED-RESPONSE, is
the library's own floor. The rules of the application still apply when a replay is
sent, and a response that passes here can fail there. Never modified.")

(defun header-name? (object)
  "True when OBJECT is a keyword whose name is letters A to Z, digits and hyphens,
and is none of *REFUSED-HEADERS*."
  (and (keywordp object)
       (not (member object *refused-headers* :test #'eq))
       (plusp (length (symbol-name object)))
       (every (lambda (character)
                (or (char<= #\A character #\Z) (char<= #\0 character #\9)
                    (char= #\- character)))
              (symbol-name object))))

(defun header-value? (object)
  "True when OBJECT is a string that a record holds as a header's value: not empty,
and Latin-1 with no control character but the tab, so with no line end."
  (and (stringp object)
       (plusp (length object))
       (every (lambda (character)
                (let ((code (char-code character)))
                  (or (= code 9) (<= 32 code 126) (<= 160 code 255))))
              object)))

(defun header-pairs (headers)
  "The (NAME . VALUE) conses of HEADERS, fresh and in order. Signals
IDEMPOTENCY-VALUE-INVALID :HEADERS unless it is a proper property list of
HEADER-NAME?s, each once, and HEADER-VALUE?s."
  (nlet next ((rest headers) (pairs '()))
    (cond ((null rest) (nreverse pairs))
          ((and (consp rest) (consp (rest rest))
                (header-name? (first rest)) (header-value? (second rest))
                ;; a response has a handful of headers
                (not (assoc (first rest) pairs)))
           (next (cddr rest) (acons (first rest) (fresh-text (second rest)) pairs)))
          (t (invalid! :headers)))))

(defun make-stored-response (status headers &key media-type body)
  "The STORED-RESPONSE of STATUS, 200 to 599, and HEADERS, a property list as a
handler gives it: keyword names with no lowercase letter, each once, and string
values, not empty and Latin-1 with no control character but the tab. BODY is the
octets of the representation and MEDIA-TYPE its Content-Type; both are given or
neither is, and neither for a 204, a 205 or a 304, which have no content.
:CONTENT-TYPE is not among HEADERS, nor is :SET-COOKIE, nor what the server writes
itself: :CONTENT-LENGTH, :TRANSFER-ENCODING, :CONNECTION, :SERVER and :DATE.

These rules are the library's own floor, there so that a record that could never be
replayed does not commit. They do not promise that a response can be sent: the
application judges a replay again, by its own rules. A replay takes STATUS and
HEADERS back into the answer of the gate as they were given, so a 204 with an ETag
passes that check as the first one did. The service decides what it
stores: a response it did not send, such as the 409 of an operation whose secret
cannot be sent twice, or a body that only names what the replay will read. It never
stores a raw secret (ADR 0012).

Everything is copied. Signals IDEMPOTENCY-VALUE-INVALID naming the argument that is
wrong."
  (unless (typep status '(integer 200 599)) (invalid! :status))
  (let ((pairs (header-pairs headers)))
    (when (if body (not (typep body 'octet-vector)) media-type) (invalid! :body))
    (when (and body (member status '(204 205 304))) (invalid! :body))
    (when (and body (not (header-value? media-type))) (invalid! :media-type))
    (%make-stored-response status pairs
                           (and media-type (fresh-text media-type))
                           (and body (copy-seq body)))))

(defun stored-response-status (response)
  "The status of RESPONSE, a STORED-RESPONSE."
  (require-type! :response response 'stored-response)
  (response-%status response))

(defun stored-response-headers (response)
  "The headers of RESPONSE, a STORED-RESPONSE, as a fresh property list of the
keywords and strings a handler gives."
  (require-type! :response response 'stored-response)
  (mapcan (lambda (pair) (list (car pair) (copy-seq (cdr pair)))) (response-%headers response)))

(defun stored-response-media-type (response)
  "The media type of the body of RESPONSE, a STORED-RESPONSE: a fresh string, or
NIL when it has no body."
  (require-type! :response response 'stored-response)
  (let ((media-type (response-%media-type response)))
    (and media-type (copy-seq media-type))))

(defun stored-response-body (response)
  "The body of RESPONSE, a STORED-RESPONSE: a fresh octet vector, or NIL."
  (require-type! :response response 'stored-response)
  (let ((body (response-%body response)))
    (and body (copy-seq body))))

;;; The column

(defun headers-text (response)
  "The headers of RESPONSE as the table holds them: for each one its name, a colon,
its value and a line feed. A name holds no colon and a value no line feed."
  (format nil "~:{~A:~A~%~}"
          (mapcar (lambda (pair) (list (symbol-name (car pair)) (cdr pair)))
                  (response-%headers response))))

(defun parse-headers (text)
  "The (NAME . VALUE) conses of TEXT, a HEADERS-TEXT. Signals
IDEMPOTENCY-VALUE-INVALID :HEADERS for a text that this library did not write."
  (nlet next ((start 0) (pairs '()))
    (if (= start (length text))
        (nreverse pairs)
        (let* ((end (position #\Newline text :start start))
               (colon (and end (position #\: text :start start :end end))))
          (unless colon (invalid! :headers))
          (next (1+ end)
                (acons (intern (subseq text start colon) '#:keyword)
                       (subseq text (1+ colon) end)
                       pairs))))))
