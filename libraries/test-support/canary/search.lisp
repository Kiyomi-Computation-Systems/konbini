(in-package #:konbini.lib.test-support.canary)

;;;; The secret-canary search (the verification plan, "Secret-canary evidence (Koseki)"): known
;;;; values take the place of every secret, and no copy of one may turn up in an answer, a log
;;;; event, a condition or a database file. A keyed verifier and an Argon2id PHC string are the
;;;; only stored forms allowed, and neither is searched for.
;;;;
;;;; A finding is a list of a place, a canary's name and a form, and never holds the value. An
;;;; answer that must carry a secret once is not given to the search.
;;;;
;;;; Nothing here may print what it was given: that may be a canary. So a value of a wrong type
;;;; is refused by one of the two conditions below, and never by a CHECK-TYPE, an ETYPECASE or a
;;;; DESTRUCTURING-BIND, whose conditions print the value.

(define-condition content-unsearchable (error)
  ((place :initarg :place :reader content-unsearchable-place)
   (type :initarg :type :reader content-unsearchable-type))
  (:report (lambda (condition stream)
             (format stream "What was given for the ~A cannot be searched: it is of the class ~(~A~)."
                     (content-unsearchable-place condition)
                     (content-unsearchable-type condition))))
  (:documentation "A value the search cannot look into, which it must not pass over. It names
the place and the class, and does not hold the value."))

(defun refuse-content (place value)
  "Signal CONTENT-UNSEARCHABLE for VALUE at PLACE."
  (error 'content-unsearchable :place place :type (class-name (class-of value))))

(define-condition canary-refused (error)
  ((reason :initarg :reason :reader canary-refused-reason
           :documentation "One of :NAME (it is not a text), :NEITHER-TEXT-NOR-OCTETS,
:TOO-SHORT (under 4 octets, the least the index can hold), :ESCAPED-IN-JSON (it holds a
quotation mark or a backslash) and :NO-CANARY-HELD (a request body without one)."))
  (:report (lambda (condition stream)
             (format stream "A canary was refused (~(~A~))." (canary-refused-reason condition))))
  (:documentation "A canary, or a request body that should hold one, that cannot be searched
for. It does not hold the value."))

(defun content-octets (content)
  "The octets of CONTENT, a text, octets, a number, which stands for its digits, or NIL, which
is empty. A second value is false when it is none of these."
  (typecase content
    (null (values (utf-8 "") t))
    (real (values (utf-8 (princ-to-string content)) t))
    (string (values (utf-8 content) t))
    ((vector (unsigned-byte 8)) (values (coerce content 'octets) t))
    (t (values (utf-8 "") nil))))

(defstruct (canary (:constructor %make-canary (name octets ends?)) (:copier nil))
  "The value of one secret, under a name that may be printed. With ENDS? its first and last
+END-OCTETS+ octets are searched for too."
  (name "" :read-only t :type string)
  (octets nil :read-only t :type octets)
  (ends? nil :read-only t :type boolean))

(defmethod print-object ((canary canary) stream)
  "Print the name only."
  (print-unreadable-object (canary stream :type t)
    (write-string (canary-name canary) stream)))

(defconstant +end-octets+ 8
  "The length of the two ends of a value that are searched for by themselves: what a hint, a
truncated field or a masked value shows. Eight characters of Base64url are 48 bits, so a random
secret's ends do not stand in other data by chance.")

(defun make-canary (name value &key ends?)
  "The canary NAME of VALUE, a text or octets. Give a credential twice: once as the text a
client sends, once as the octets of its secret. With ENDS?, for a password or the secret part of
a credential, the first and the last 8 octets are searched for as they are, besides the whole;
a VALUE no longer than that has no ends of its own. A value that the search could not find is
CANARY-REFUSED. Octets may be any: they stand in no JSON text but encoded, so nothing is escaped."
  (flet ((refuse! (reason) (error 'canary-refused :reason reason)))
    (unless (stringp name) (refuse! :name))
    (unless (typep value '(or string (vector (unsigned-byte 8)))) (refuse! :neither-text-nor-octets))
    (let ((octets (content-octets value)))
      (when (< (length octets) 4) (refuse! :too-short))
      (when (and (stringp value) (or (find 34 octets) (find 92 octets))) (refuse! :escaped-in-json))
      (%make-canary name octets (and ends? t)))))

;;; What the search finds of a value: the value as it is and in each of *ENCODINGS*; the
;;; digits of Base64 and Base64url that it alone decides when one or two octets stand before
;;; it, as "ada:" does in a Basic credential (none or a multiple of three is :BASE64 and
;;; :BASE64URL); its digests; and, for a canary made with ENDS?, its first and last 8 octets.
;;;
;;; What the search does NOT find. A package that puts a secret where one of these can happen
;;; needs a canary, or a test, of its own.
;;;
;;; - \uXXXX escapes in a JSON text;
;;; - a value percent-encoded in part, or with digits of both cases;
;;; - hexadecimal with separators, or with digits of both cases;
;;; - Base64 of a part of a value, or padded or wrapped into lines within the value;
;;; - Base64 whose letters were made all upper or lower case;
;;; - a value split over two log events, two headers or two columns;
;;; - octets printed as a vector of numbers;
;;; - a part of a value, but its first and last 8 octets, as they are, of a canary made with
;;;   ENDS?; and a digest cut short;
;;; - a digest not listed in *DIGESTS*, and the digest of a request body the search was not given;
;;; - a slot of a condition that neither its report nor its printed form shows;
;;; - in a JSON text, a value with a quotation mark or a backslash, which JSON escapes: such a
;;;   canary is refused.

;;; The forms

(defun encoded-forms (kind octets)
  "OCTETS in each encoding, as a list of (FORM . OCTETS), a form KIND, a list, and the
encoding."
  (mapcar (lambda (encoding)
            (cons (append kind (list (car encoding))) (funcall (cdr encoding) octets)))
          *encodings*))

(defun digested-forms (kind octets digests)
  "Each of DIGESTS of OCTETS in each encoding."
  (alexandria:mappend (lambda (digest)
                        (encoded-forms (append kind (list (car digest)))
                                       (funcall (cdr digest) octets)))
                      digests))

(defun stored-request-digest (body)
  "The digest konbini.lib.idempotency stores of a request with BODY, no query and no
validator. The library exports no such function; a test holds this one to what it stores."
  (sha-256 (concatenate 'octets (utf-8 (format nil "~D:" (length body))) body
                        (utf-8 (format nil "~%-~%-~%")))))

(defun aligned-base64 (octets offset last-two)
  "The digits of Base64, LAST-TWO its last two, that OCTETS alone decide when OFFSET octets, 1
or 2, stand before them and any text after: a digit that holds bits of a neighbour is left out."
  (let ((shifted (concatenate 'octets (make-array offset :element-type '(unsigned-byte 8)
                                                        :initial-element 0)
                              octets)))
    (subseq (%base64 shifted last-two t) (ecase offset (1 2) (2 3)))))

(defun aligned-forms (octets)
  (alexandria:mappend
   (lambda (row)
     (destructuring-bind (encoding offset last-two) row
       (list (cons (list :value encoding) (aligned-base64 octets offset last-two)))))
   '((:base64-at-1 1 "+/") (:base64-at-2 2 "+/") (:base64url-at-1 1 "-_") (:base64url-at-2 2 "-_"))))

(defun end-forms (octets)
  (if (<= (length octets) +end-octets+)
      '()
      (list (cons '(:value :first-8) (subseq octets 0 +end-octets+))
            (cons '(:value :last-8) (subseq octets (- (length octets) +end-octets+))))))

(defun value-forms (canary)
  (let ((octets (canary-octets canary)))
    (append (encoded-forms '(:value) octets)
            (aligned-forms octets)
            (digested-forms '(:value) octets *digests*)
            (and (canary-ends? canary) (end-forms octets)))))

(defun body-forms (octets)
  "The forms of a request body that held a canary: its digests only."
  (digested-forms '(:request-body) octets
                  (append *digests* (list (cons :stored-request #'stored-request-digest)))))

;;; The search

(defun searchable-octets (place content)
  "The octets of CONTENT, or CONTENT-UNSEARCHABLE."
  (multiple-value-bind (octets searchable?) (content-octets content)
    (if searchable? octets (refuse-content place content))))

(defstruct (canary-search (:constructor %make-canary-search (forms index)) (:copier nil))
  "FORMS, the names of the forms looked for, and INDEX, a table from the first four octets of
a form, as a number, to the list of (NAME FORM . OCTETS) that begin so."
  (forms '() :read-only t :type list)
  (index nil :read-only t :type hash-table))

(defmethod print-object ((search canary-search) stream)
  "Print the type only: the index holds the values."
  (print-unreadable-object (search stream :type t)))

(defun make-canary-search (canaries &key (request-bodies '()))
  "The search for CANARIES, and for the digests of REQUEST-BODIES, texts or octets that held
one of them. A finding of such a digest has the name of the first canary its body holds."
  (dolist (canary canaries)
    (unless (canary-p canary) (refuse-content "canaries" canary)))
  (let ((index (make-hash-table))
        (names '()))
    (flet ((enter! (name forms)
             (dolist (entry forms)
               (destructuring-bind (form . octets) entry
                 (pushnew form names :test #'equal)
                 (push (list* name form octets) (gethash (word-32 octets 0) index))))))
      (dolist (canary canaries)
        (enter! (canary-name canary) (value-forms canary)))
      (dolist (body request-bodies)
        (let* ((octets (searchable-octets "request body" body))
               (held (find-if (lambda (canary) (search (canary-octets canary) octets))
                              canaries)))
          (unless held (error 'canary-refused :reason :no-canary-held))
          (enter! (canary-name held) (body-forms octets)))))
    (%make-canary-search names index)))

(defun search-octets (search place octets)
  "The findings in OCTETS, each once. One pass, whatever the number of forms: the last four
octets read are looked up in the index."
  (declare (type octets octets))
  (let ((index (canary-search-index search)))
    (nlet next ((position 0) (window 0) (found '()))
      (if (= position (length octets))
          (nreverse found)
          (let* ((window (logior (ash (ldb (byte 24 0) window) 8) (aref octets position)))
                 (start (- position 3)))
            (next (1+ position) window
                  (reduce (lambda (found candidate)
                            (destructuring-bind (name form . wanted) candidate
                              (let ((end (+ start (length wanted))))
                                (if (and (<= 0 start) (<= end (length octets))
                                         (not (mismatch wanted octets :start2 start :end2 end)))
                                    (adjoin (list place name form) found :test #'equal)
                                    found))))
                          (gethash window index) :initial-value found)))))))

(defun shown-place (search place)
  "PLACE, or a text in its stead when it holds a canary itself."
  (if (search-octets search place (utf-8 place)) "a place whose name holds a canary" place))

(defun search-content (search place content)
  "The findings of SEARCH in CONTENT, a text, octets, a number or NIL. PLACE, a text, says
where it is. Anything else is CONTENT-UNSEARCHABLE: it is not passed over."
  (multiple-value-bind (octets searchable?) (content-octets content)
    (if searchable?
        (mapcar (lambda (finding) (cons (shown-place search place) (rest finding)))
                (search-octets search place octets))
        (refuse-content (shown-place search place) content))))

;;; The places

(defun joined-body (place body)
  "BODY of an answer, a list of texts or octets as one vector, anything else as it is."
  (cond ((not (consp body)) body)
        ((not (alexandria:proper-list-p body)) (refuse-content place body))
        (t (let ((other (find-if-not (lambda (part)
                                       (typep part '(or string (vector (unsigned-byte 8)))))
                                     body)))
             (when other (refuse-content place other))
             (coerce (alexandria:mappend (lambda (part) (coerce (content-octets part) 'list)) body)
                     'octets)))))

(defun search-header (search label name value)
  "The findings in the header NAME, a symbol or a text, as it is written and in lowercase, and
in its VALUE."
  (let ((place (format nil "answer ~A header name" label)))
    (unless (typep name '(or string symbol)) (refuse-content place name))
    (append (remove-duplicates
             (alexandria:mappend (lambda (text) (search-content search place text))
                                 (list (string name) (string-downcase name)))
             :test #'equal)
            (search-content search (format nil "answer ~A header ~A" label (string-downcase name))
                            value))))

(defun search-answer (search label answer)
  "The findings in ANSWER, a list (STATUS HEADERS BODY) of any status with HEADERS a property
list, which the test calls LABEL."
  (flet ((place (part) (format nil "answer ~A~A" label part)))
    (unless (and (alexandria:proper-list-p answer) (= 3 (length answer)))
      (refuse-content (place "") answer))
    (let ((headers (second answer)))
      (unless (and (alexandria:proper-list-p headers) (evenp (length headers)))
        (refuse-content (place " headers") headers))
      (append (alexandria:mappend (lambda (header)
                                    (search-header search label (car header) (cdr header)))
                                  (alexandria:plist-alist headers))
              (search-content search (place " body")
                              (joined-body (place " body") (third answer)))))))

(defun search-condition (search condition)
  "The findings in the report of CONDITION, and in CONDITION as the debugger prints it."
  (let ((type (type-of condition)))
    (append (search-content search (format nil "report of ~(~A~)" type)
                            (princ-to-string condition))
            (search-content search (format nil "printed form of ~(~A~)" type)
                            (prin1-to-string condition)))))

(defun table-parts (sql)
  "The texts between the commas of the outer parentheses of SQL, a CREATE TABLE statement. A
quoted text and an inner parenthesis are passed over."
  (nlet next ((index 0) (depth 0) (closing nil) (start 0) (parts '()))
    (if (= index (length sql))
        (nreverse parts)
        (let ((character (char sql index)))
          (cond (closing (next (1+ index) depth (if (char= closing character) nil closing) start
                               parts))
                ((find character "'\"`") (next (1+ index) depth character start parts))
                ((char= #\( character)
                 (next (1+ index) (1+ depth) nil (if (zerop depth) (1+ index) start) parts))
                ((or (and (= 1 depth) (char= #\, character))
                     (and (= 1 depth) (char= #\) character)))
                 (next (1+ index) (if (char= #\) character) 0 1) nil (1+ index)
                       (cons (subseq sql start index) parts)))
                ((char= #\) character) (next (1+ index) (1- depth) nil start parts))
                (t (next (1+ index) depth nil start parts)))))))

(defun table-columns (sql)
  "The column names in SQL, a CREATE TABLE statement as sqlite_schema holds it. The library
refuses the pragma that would tell them."
  (let ((blanks '(#\Space #\Newline #\Tab)))
    (flet ((first-word (part)
             (let* ((text (string-trim blanks part))
                    (end (position-if (lambda (character) (member character (cons #\( blanks)))
                                      text)))
               (string-trim "\"`" (subseq text 0 end)))))
      (remove-if (lambda (word)
                   (member word '("CONSTRAINT" "PRIMARY" "UNIQUE" "CHECK" "FOREIGN")
                           :test #'string-equal))
                 (mapcar #'first-word (table-parts sql))))))

(defun search-table (search connection database table sql)
  "The findings in every column of TABLE, which SQL created."
  (let ((columns (table-columns sql)))
    (remove-duplicates
     (alexandria:mappend
      (lambda (row)
        (assert (= (length row) (length columns)) () "The columns of ~A were not read." table)
        (alexandria:mappend
         (lambda (column value)
           (search-content search
                           (format nil "database ~A table ~A column ~A" database table column)
                           value))
         columns row))
      (query-rows connection (format nil "SELECT * FROM \"~A\"" table)))
     :test #'equal :from-end t)))

(defun search-database (search path)
  "The findings in the database at PATH: in every column of every table, which says where and
finds a value that spans two pages; in the octets of its write-ahead log, where a removed row
still stands until the log is moved into the file; and in the octets of the file, which hold
the schema's own text too. The file keeps no removed row: the pinned SQLite is built with
SECURE_DELETE, which writes zeros over it.

Close every connection that is writing first. Reading the file drops the locks that SQLite
holds on it for this process."
  (append
   (alexandria:mappend (lambda (file)
                         (when (probe-file file)
                           (search-content search (format nil "file ~A" (file-namestring file))
                                           (alexandria:read-file-into-byte-vector file))))
                       (list path (concatenate 'string path "-wal")))
   (let ((connection (open-connection! path :verifier)))
     (unwind-protect
          (with-read-transaction (connection)
            (alexandria:mappend (lambda (row)
                                  (destructuring-bind (table sql) row
                                    (search-table search connection (file-namestring path) table sql)))
                                (query-rows connection "SELECT name, sql FROM sqlite_schema WHERE type = 'table' AND name NOT LIKE 'sqlite\\_%' ESCAPE '\\' ORDER BY name")))
       (close-connection! connection)))))
