(in-package #:konbini.lib.http)

;;;; The cursor codec (ADR 0003, "Cursor properties"). Pure: the key, the time
;;;; and the greatest age are arguments.
;;;;
;;;; A token is the base64url text, without padding, of:
;;;;
;;;;   octet 0          the version, 1
;;;;   octets 1 to 8    the issue time, milliseconds, big-endian
;;;;   octets 9 to n-33 the page position, a JSON array of integers and strings
;;;;   the last 32      HMAC-SHA-256
;;;;
;;;; The HMAC is taken over these fields, each preceded by its length in four
;;;; octets, big-endian, so that no field can run into the next: the string
;;;; "konbini.cursor", the subject, the capability, the operation, the sort, the
;;;; number of filters, each filter's name and value (sorted by name, then
;;;; value), and the payload (every octet before the HMAC). The scope is
;;;; authenticated and is not carried.
;;;;
;;;; The token is not encrypted: a client can read the version, the issue time
;;;; and the position. A position holds no secret.

(defconstant +cursor-lifetime-ms+ (* 24 60 60 1000)
  "The greatest age of a cursor, 24 hours, in milliseconds. A cursor this old
or older is expired (ADR 0003 words its windows so).")

(defconstant +cursor-clock-skew-ms+ 60000
  "How far, in milliseconds, a cursor's issue time may be after \"now\" and
the cursor still be taken, as one of age 0: a wall clock that an NTP step put
back must not refuse a cursor just issued.")

(defconstant +cursor-maximum-length+ 4096
  "The longest token, in characters. A longer one is refused before it is
decoded, and none longer is issued.")

(defconstant +cursor-version+ 1)
(defconstant +cursor-head-length+ 9)
(defconstant +cursor-mac-length+ 32)
(defconstant +cursor-key-length+ 32)

(define-condition cursor-unencodable (error)
  ()
  (:report "A page position is too large for a cursor.")
  (:documentation "ENCODE-CURSOR was given a position whose token would be
longer than +CURSOR-MAXIMUM-LENGTH+. It carries nothing of the position."))

(defstruct (cursor-key (:constructor %make-cursor-key (%octets))
                       (:copier nil)
                       (:predicate cursor-key?))
  "The secret that signs cursors. It prints nothing of itself."
  (%octets (make-array 0 :element-type '(unsigned-byte 8))
   :type (simple-array (unsigned-byte 8) (*)) :read-only t))

(defmethod print-object ((key cursor-key) stream)
  (print-unreadable-object (key stream)
    (write-string "CURSOR-KEY" stream)))

(defmethod describe-object ((key cursor-key) stream)
  "As PRINT-OBJECT: the default description would list the octets."
  (format stream "~&~S~%" key))

(defun %require-unshown (true? expected)
  "Signal a TYPE-ERROR for EXPECTED that holds no datum, unless TRUE?. For an
argument that may be a secret or a subject's data, which CHECK-TYPE's report
would print."
  (unless true?
    (error 'type-error :datum :redacted :expected-type expected)))

(defun %key-octets? (value)
  (and (typep value '(vector (unsigned-byte 8)))
       (= (length value) +cursor-key-length+)))

(defun make-cursor-key (octets)
  "The CURSOR-KEY of OCTETS, a vector of 32 octets, which is copied. Anything
else is a TYPE-ERROR that does not hold the argument: it may be most of a
secret."
  (%require-unshown (%key-octets? octets) '(satisfies %key-octets?))
  (%make-cursor-key (replace (make-array +cursor-key-length+ :element-type '(unsigned-byte 8))
                             octets)))

(defstruct (cursor-scope (:constructor %make-cursor-scope
                             (%subject %capability %operation %filters %sort))
                         (:copier nil)
                         (:predicate cursor-scope?))
  "What a cursor is good for. Immutable."
  (%subject "" :type string :read-only t)
  (%capability "" :type string :read-only t)
  (%operation "" :type string :read-only t)
  (%filters '() :type list :read-only t)
  (%sort "" :type string :read-only t))

(defmethod print-object ((scope cursor-scope) stream)
  "Print the type only: the subject and the filters are of a request."
  (print-unreadable-object (scope stream)
    (write-string "CURSOR-SCOPE" stream)))

(defun %text? (value)
  "True when VALUE is a string with no surrogate, so that UTF-8 can encode it."
  (and (stringp value)
       (notany (lambda (char) (<= #xD800 (char-code char) #xDFFF)) value)))

(defun %name-text? (value)
  "True when VALUE is a non-empty %TEXT?."
  (and (%text? value) (plusp (length value))))

(defun %filter-list? (value)
  (and (%proper-list? value)
       (every (lambda (pair)
                (and (consp pair) (%text? (car pair)) (%text? (cdr pair))))
              value)))

(defun %filter< (left right)
  (or (string< (car left) (car right))
      (and (string= (car left) (car right))
           (string< (cdr left) (cdr right)))))

(defun make-cursor-scope (&key subject capability operation filters sort)
  "The CURSOR-SCOPE of one paginated request.

  SUBJECT     the authenticated subject, or the authorization scope
  CAPABILITY  the capability's name
  OPERATION   the operation identifier
  FILTERS     the effective filters, (NAME . VALUE) strings, defaults applied;
              never limit or cursor. Their order does not matter; a repeated
              pair counts.
  SORT        the effective sort

SUBJECT, CAPABILITY, OPERATION and SORT are non-empty strings. No string of
the scope holds a surrogate. Anything else is a TYPE-ERROR, whose report
prints it: never show or log it."
  (check-type subject (satisfies %name-text?))
  (check-type capability (satisfies %name-text?))
  (check-type operation (satisfies %name-text?))
  (check-type sort (satisfies %name-text?))
  (check-type filters (satisfies %filter-list?))
  (%make-cursor-scope (copy-seq subject) (copy-seq capability) (copy-seq operation)
                      (stable-sort (mapcar (lambda (pair)
                                             (cons (copy-seq (car pair)) (copy-seq (cdr pair))))
                                           filters)
                                   #'%filter<)
                      (copy-seq sort)))

(defun %utf-8 (text)
  (sb-ext:string-to-octets text :external-format :utf-8))

(defun %big-endian (integer count)
  "A fresh vector of the low COUNT octets of INTEGER, most significant first."
  (let ((octets (make-array count :element-type '(unsigned-byte 8))))
    (dotimes (index count octets)
      (setf (aref octets index) (ldb (byte 8 (* 8 (- count index 1))) integer)))))

(defun %mac (key scope payload)
  "The HMAC-SHA-256 of PAYLOAD in SCOPE under KEY. The MAC object is made and
dropped here: Ironclad's are not thread safe."
  (let ((mac (ironclad:make-mac :hmac (cursor-key-%octets key) :sha256)))
    (flet ((field (octets)
             (ironclad:update-mac mac (%big-endian (length octets) 4))
             (ironclad:update-mac mac octets)))
      (field (%utf-8 "konbini.cursor"))
      (field (%utf-8 (cursor-scope-%subject scope)))
      (field (%utf-8 (cursor-scope-%capability scope)))
      (field (%utf-8 (cursor-scope-%operation scope)))
      (field (%utf-8 (cursor-scope-%sort scope)))
      (field (%big-endian (length (cursor-scope-%filters scope)) 4))
      (dolist (pair (cursor-scope-%filters scope))
        (field (%utf-8 (car pair)))
        (field (%utf-8 (cdr pair))))
      (field payload))
    (ironclad:produce-mac mac)))

(defun %sign (key scope payload)
  "The token of PAYLOAD, a simple octet vector, in SCOPE under KEY."
  (base64url-text (concatenate '(simple-array (unsigned-byte 8) (*))
                           payload (%mac key scope payload))))

(defun %position-item? (value)
  (typecase value
    ((signed-byte 64) t)
    (string (json-value? value))
    (t nil)))

(defun %position? (value)
  (and (%proper-list? value)
       (consp value)
       (every #'%position-item? value)))

(defun encode-cursor (key scope position &key now)
  "The cursor, a string, of the page position POSITION in SCOPE, a
CURSOR-SCOPE, under KEY, a CURSOR-KEY, issued at NOW, a non-negative integer
of milliseconds.

POSITION is a non-empty list of integers of 64 bits and strings with no NUL
and no surrogate: the sort key values of the last item of the page and its
tie-breaker. No double. The client can read it.

Signals CURSOR-UNENCODABLE when the token would be longer than
+CURSOR-MAXIMUM-LENGTH+, and a TYPE-ERROR for an argument that is not as
described; the one for KEY or POSITION does not hold the argument. A string of
POSITION with a surrogate is such a TYPE-ERROR."
  (%require-unshown (cursor-key? key) 'cursor-key)
  (check-type scope cursor-scope)
  (%require-unshown (%position? position) '(satisfies %position?))
  (check-type now (unsigned-byte 64))
  (let ((token (%sign key scope
                      (concatenate '(simple-array (unsigned-byte 8) (*))
                                   (vector +cursor-version+)
                                   (%big-endian now 8)
                                   (%utf-8 (write-json (json-array-from-list position)))))))
    (if (> (length token) +cursor-maximum-length+)
        (error 'cursor-unencodable)
        token)))

(defun %read-position (octets)
  "The position of OCTETS, or NIL when they hold none."
  (multiple-value-bind (value read?)
      (handler-case (values (parse-json octets) t)
        (json-malformed () (values nil nil)))
    (and read?
         (json-array? value)
         (let ((position (coerce value 'list)))
           (and (%position? position) position)))))

(defun decode-cursor (key scope token &key now max-age)
  "The position of TOKEN, a string, as ENCODE-CURSOR was given it; or NIL when
TOKEN cannot be used, for whatever reason: it is longer than
+CURSOR-MAXIMUM-LENGTH+, is no token, was changed, was made under another KEY
or for another SCOPE, has a version this code does not know, was issued more
than +CURSOR-CLOCK-SKEW-MS+ after NOW, or is MAX-AGE milliseconds old or
older. An issue time after NOW by no more than that counts as age 0. The
reason is not told. NOW is as ENCODE-CURSOR takes it, MAX-AGE a positive
integer. A TOKEN with a surrogate is no token. The cost is linear in the
length of TOKEN, up to the maximum. The TYPE-ERROR for a KEY that is none does
not hold it."
  (%require-unshown (cursor-key? key) 'cursor-key)
  (check-type scope cursor-scope)
  (check-type token string)
  (check-type now (unsigned-byte 64))
  (check-type max-age (integer 1))
  (let ((octets (and (<= (length token) +cursor-maximum-length+)
                     (handler-case (base64url-octets token)
                       (base64url-invalid () nil)))))
    (and octets
         (> (length octets) (+ +cursor-head-length+ +cursor-mac-length+))
         (let* ((end (- (length octets) +cursor-mac-length+))
                (payload (subseq octets 0 end)))
           ;; The MAC is verified before anything of the payload is read, and
           ;; the position parsed last: the order is deliberate, so that no
           ;; text of a client that was not signed here reaches the parser.
           (and (ironclad:constant-time-equal (%mac key scope payload) (subseq octets end))
                (= +cursor-version+ (aref payload 0))
                (let ((age (- now (reduce (lambda (sum octet) (+ (* 256 sum) octet))
                                          payload :start 1 :end +cursor-head-length+))))
                  (and (<= (- +cursor-clock-skew-ms+) age)
                       (< (max 0 age) max-age)))
                (%read-position (subseq payload +cursor-head-length+)))))))
