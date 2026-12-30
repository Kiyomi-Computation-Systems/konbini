(in-package #:konbini.lib.idempotency)

;;;; The key, the name of a record, and the digest of a request (ADR 0003,
;;;; "Idempotency and retries"; MD-LIF-109). All pure.

(deftype octet-vector ()
  '(simple-array (unsigned-byte 8) (*)))

(defun invalid! (member)
  "Signal IDEMPOTENCY-VALUE-INVALID of MEMBER, a keyword."
  (error 'idempotency-value-invalid :member member))

(defun require-type! (member value type)
  "Signal IDEMPOTENCY-VALUE-INVALID of MEMBER unless VALUE is of TYPE. CHECK-TYPE is
not used for an argument that a caller could give a key, a body or a response by
mistake: the report of its TYPE-ERROR prints the value."
  (unless (typep value type) (invalid! member)))

(defun storable-text? (object)
  "True when OBJECT is a string that SQLite stores and gives back: no NUL, and no
surrogate, which has no UTF-8 form. So two different texts have different octets."
  (and (stringp object)
       (notany (lambda (character)
                 (let ((code (char-code character)))
                   (or (zerop code) (<= #xD800 code #xDFFF))))
               object)))

(defun fresh-text (text)
  "A fresh simple string with the characters of TEXT."
  (coerce (copy-seq text) 'simple-string))

(defun checked-text (member value)
  "A fresh copy of VALUE, the argument MEMBER, which must be a text with a
character in it."
  (unless (and (storable-text? value) (plusp (length value)))
    (invalid! member))
  (fresh-text value))

(defun idempotency-key? (object)
  "True when OBJECT is an idempotency key: a string of 1 to 128 visible ASCII
characters, #\\! (0x21) to #\\~ (0x7E). It never signals. The rule is
KONBINI.LIB.HTTP.IDEMPOTENCY-KEY's, by which the request stages judge the header."
  (konbini.lib.http.idempotency-key:idempotency-key? object))

;;; The name of a record

(defstruct (record-name (:copier nil) (:predicate nil)
                        (:constructor %make-record-name
                            (%subject %method %path %operation %key))
                        (:conc-name name-))
  "What one record is found by: ADR 0003's scope of a key, and the key. Immutable."
  (%subject "" :type simple-string :read-only t)
  (%method "" :type simple-string :read-only t)
  (%path "" :type simple-string :read-only t)
  (%operation "" :type simple-string :read-only t)
  (%key "" :type simple-string :read-only t))

(defmethod print-object ((name record-name) stream)
  "Print the type only."
  (print-unreadable-object (name stream :type t)))

(defun checked-method (method)
  "The name of METHOD, a keyword or a string, in uppercase letters A to Z."
  (let ((text (if (keywordp method) (symbol-name method) method)))
    (unless (and (stringp text)
                 (plusp (length text))
                 (every (lambda (character) (char<= #\A character #\Z)) text))
      (invalid! :method))
    (fresh-text text)))

(defun make-record-name (&key subject method path operation key)
  "The RECORD-NAME of a request. SUBJECT is the authenticated subject's
identifier, METHOD the request's method, a keyword or its name in uppercase
letters (:POST or \"POST\"), PATH the canonical path as the application decoded it
\(the :PATH of its request value, the mount included), OPERATION the operation's
identifier, and KEY an IDEMPOTENCY-KEY?. All are required, and all are compared
exactly, letter case included.

The readers give each part back as a fresh string, METHOD as its name. A service
that must delete one record later keeps the five and makes the name of them again
\(DELETE-RECORD!).

Signals IDEMPOTENCY-VALUE-INVALID naming the first part that is no such text."
  (let ((subject (checked-text :subject subject))
        (method (checked-method method))
        (path (checked-text :path path))
        (operation (checked-text :operation operation)))
    (unless (idempotency-key? key)
      (invalid! :key))
    (%make-record-name subject method path operation (fresh-text key))))

(defun record-name-subject (name)
  "The subject of NAME, a RECORD-NAME: a fresh string."
  (require-type! :name name 'record-name)
  (copy-seq (name-%subject name)))

(defun record-name-method (name)
  "The method of NAME, a RECORD-NAME, as a fresh string: \"POST\"."
  (require-type! :name name 'record-name)
  (copy-seq (name-%method name)))

(defun record-name-path (name)
  "The path of NAME, a RECORD-NAME: a fresh string."
  (require-type! :name name 'record-name)
  (copy-seq (name-%path name)))

(defun record-name-operation (name)
  "The operation of NAME, a RECORD-NAME: a fresh string."
  (require-type! :name name 'record-name)
  (copy-seq (name-%operation name)))

(defun record-name-key (name)
  "The key of NAME, a RECORD-NAME: a fresh string."
  (require-type! :name name 'record-name)
  (copy-seq (name-%key name)))

;;; The digest

(defun utf-8 (text)
  "TEXT in UTF-8 as an octet vector."
  (coerce (sb-ext:string-to-octets text :external-format :utf-8) 'octet-vector))

(defun framed (octets)
  "The octet vectors that stand for OCTETS, one part of a request, or NIL for a
part that is absent: the decimal number of octets, a colon, the octets and a line
feed; or a hyphen and a line feed."
  (if (null octets)
      (list (utf-8 (format nil "-~%")))
      (list (utf-8 (format nil "~D:" (length octets))) octets (utf-8 (string #\Newline)))))

(defun digest-parts (body query validator)
  "The octet vectors whose concatenation is digested: BODY, an octet vector, then
QUERY and VALIDATOR, each a string or NIL, every one as FRAMED. The input can be
read back, so two different requests never have the same one."
  (append (framed body)
          (framed (and query (utf-8 query)))
          (framed (and validator (utf-8 validator)))))

(defun request-digest (body query validator)
  "The SHA-256 of DIGEST-PARTS, 32 octets."
  (let ((digest (ironclad:make-digest :sha256)))
    (mapc (lambda (part) (ironclad:update-digest digest part))
          (digest-parts body query validator))
    (coerce (ironclad:produce-digest digest) 'octet-vector)))

;;; A request that carries a key

(defstruct (keyed-request (:copier nil) (:predicate nil)
                          (:constructor %make-keyed-request (%name %digest))
                          (:conc-name keyed-))
  "The name of a request's record and the digest of the request. Immutable. It
holds nothing else of the request."
  (%name nil :type record-name :read-only t)
  (%digest nil :type octet-vector :read-only t))

(defmethod print-object ((keyed keyed-request) stream)
  "Print the type only."
  (print-unreadable-object (keyed stream :type t)))

(defun make-keyed-request (name &key body query validator)
  "The KEYED-REQUEST of the request whose record is NAME, a RECORD-NAME. BODY is
the octets of the body as the client sent them, a (simple-array (unsigned-byte 8)
\(*)), empty for a request without one; it is required. QUERY is the raw query
string, or NIL when there is none. VALIDATOR is the value of If-Match where the
operation declares a validator, else NIL.

Two requests are the same when all three are equal as they were sent. NIL and the
empty string differ, and a body with its members in another order is another
request (MD-LIF-109).

Never make one of a request whose body holds a password or another secret: such an
operation takes no key (ADR 0003). Signals IDEMPOTENCY-VALUE-INVALID naming the
argument that is wrong, :NAME when NAME is no RECORD-NAME."
  (require-type! :name name 'record-name)
  (require-type! :body body 'octet-vector)
  (unless (or (null query) (storable-text? query)) (invalid! :query))
  (unless (or (null validator) (storable-text? validator)) (invalid! :validator))
  (%make-keyed-request name (request-digest body query validator)))

(defun keyed-request-name (keyed)
  "The RECORD-NAME of KEYED, a KEYED-REQUEST."
  (require-type! :request keyed 'keyed-request)
  (keyed-%name keyed))
