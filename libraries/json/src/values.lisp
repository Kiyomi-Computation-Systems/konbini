(in-package #:konbini.lib.json)

;;;; The transport value model. See the package documentation for the seven
;;;; kinds of value.

(defconstant +json-max-depth+ 64
  "The deepest nesting of arrays and objects PARSE-JSON accepts, and that
JSON-VALUE? and WRITE-JSON allow. A scalar at the top has depth 0; [] has
depth 1; [[]] has depth 2. It is fixed in code and is no configuration key
\(decision 6). Strings, members and arrays have no limit of their own: the
request body's byte limit bounds them.")

(deftype %name ()
  "The type of the name of a member: a simple string of characters."
  '(simple-array character (*)))

(define-condition json-duplicate-member (error)
  ()
  (:documentation "Two members given to JSON-OBJECT or JSON-OBJECT-FROM-ALIST
have the same name. It carries nothing of the names: a name may be a secret.")
  (:report "Two members of a JSON object have the same name."))

(defstruct (json-object (:constructor %make-json-object (members count vector order))
                        (:copier nil)
                        (:predicate json-object?)
                        (:conc-name %json-object-))
  "A transport object: MEMBERS is a list of (name . value) conses in order, COUNT
their number, VECTOR the same conses as a simple vector, and ORDER a simple
vector of the positions in VECTOR sorted by name, which JSON-OBJECT-GET
searches by halves. Names are compared by code point and no hash of a name is
taken: a client could choose names that collide. Nothing changes a slot after
construction."
  (members '() :read-only t :type list)
  (count 0 :read-only t :type fixnum)
  (vector (vector) :read-only t :type simple-vector)
  (order (vector) :read-only t :type simple-vector))

(defmethod print-object ((object json-object) stream)
  "Prints the number of members and nothing else: names and values may be
secrets."
  (print-unreadable-object (object stream :type t)
    (format stream "~D member~:P" (%json-object-count object))))

(defmethod describe-object ((object json-object) stream)
  "Describes OBJECT by its member count and nothing else, as PRINT-OBJECT does:
the default description would list the members."
  (format stream "~&~S~%" object))

(defun %checked-list-length (list)
  "The length of the proper list LIST, or a TYPE-ERROR when it is circular."
  (or (list-length list)
      (error 'type-error :datum :circular-list :expected-type 'list)))

(defun %fresh-name (name)
  "A fresh simple string of characters with the characters of the string NAME."
  (let ((copy (make-string (length name))))
    (replace copy name)
    copy))

(defun %name< (left right)
  "True when the name LEFT sorts before the name RIGHT, by code point."
  (declare (type %name left right))
  (let ((left-length (length left))
        (right-length (length right)))
    (dotimes (index (min left-length right-length) (< left-length right-length))
      (let ((left-code (char-code (schar left index)))
            (right-code (char-code (schar right index))))
        (cond ((< left-code right-code) (return t))
              ((> left-code right-code) (return nil)))))))

(defun %name= (left right)
  "True when the names LEFT and RIGHT hold the same characters."
  (declare (type %name left right))
  (and (= (length left) (length right))
       (dotimes (index (length left) t)
         (unless (char= (schar left index) (schar right index))
           (return nil)))))

(defun %build-json-object (members)
  "Two values: a JSON-OBJECT over MEMBERS, a list of (name . value) conses
that the caller gives up, whose names are of type %NAME; and NIL. When two
names hold the same characters, NIL and T. The values are not checked. The
cost is that of sorting the names once."
  (let* ((vector (coerce members 'simple-vector))
         (count (length vector))
         (order (make-array count)))
    (dotimes (position count)
      (setf (svref order position) position))
    (let ((sorted (sort order #'%name< :key (lambda (position) (car (svref vector position))))))
      (if (do ((position 1 (1+ position)))
              ((>= position count) nil)
            (when (%name= (car (svref vector (svref sorted (1- position))))
                          (car (svref vector (svref sorted position))))
              (return t)))
          (values nil t)
          (values (%make-json-object members count vector sorted) nil)))))

(defun %checked-member (name value)
  "A fresh (name . value) cons with a private copy of NAME, after checking
that NAME is a string holding no NUL and no surrogate code point and VALUE a
transport value."
  (check-type name (and string (satisfies %clean-string?)))
  (check-type value (satisfies json-value?))
  (cons (%fresh-name name) value))

(defun %object-from-members (members)
  "The JSON-OBJECT of MEMBERS, a fresh list of checked members, or a
JSON-DUPLICATE-MEMBER when two names are the same."
  (multiple-value-bind (object duplicate?) (%build-json-object members)
    (when duplicate?
      (error 'json-duplicate-member))
    object))

(defun %even-length? (list)
  "True when the proper list LIST has an even number of elements."
  (evenp (length list)))

(defun json-object (&rest names-and-values)
  "A JSON-OBJECT of NAMES-AND-VALUES, alternately a member name and its
value, in that order: (json-object \"id\" 1 \"tags\" (json-array)). With no
argument it is the empty object.

Signals a TYPE-ERROR (by CHECK-TYPE) when the count of arguments is odd,
when a name is not a string or holds a NUL or a surrogate code point, or when
a value is not a transport value by JSON-VALUE?; and JSON-DUPLICATE-MEMBER
\(an ERROR, no TYPE-ERROR) when two names hold the same characters. The
report of that TYPE-ERROR prints the offending argument: never show or log it
where the argument could hold a secret. A value is checked as a root, so an
object may hold a value nested +JSON-MAX-DEPTH+ deep and so be one level
deeper than the limit; JSON-VALUE? and WRITE-JSON then refuse it. The object
is immutable: nothing in this package changes one after it is made, and it
shares no list structure and no name string with the arguments. For a
computed list use JSON-OBJECT-FROM-ALIST: APPLY with a very long list
exhausts the stack."
  (check-type names-and-values (satisfies %even-length?))
  (%object-from-members
   (nreverse
    (do ((tail names-and-values (cddr tail))
         (members '() (cons (%checked-member (first tail) (second tail)) members)))
        ((endp tail) members)))))

(defun json-object-from-alist (alist)
  "A JSON-OBJECT of ALIST, a proper list of (name . value) conses, in that
order. The same refusals as JSON-OBJECT: a TYPE-ERROR for a name that is no
clean string, a value that is no transport value, an ALIST that is not a
proper list of conses (a circular one is a TYPE-ERROR and does not hang), and
JSON-DUPLICATE-MEMBER for two equal names. The report of that TYPE-ERROR
prints the offending argument: never show or log it where the argument could
hold a secret. ALIST is not kept: a later change to it does not change the
object."
  (check-type alist list)
  (%checked-list-length alist)
  (%object-from-members
   (mapcar (lambda (entry)
             (check-type entry cons)
             (%checked-member (car entry) (cdr entry)))
           alist)))

(defun json-object-members (object)
  "The members of OBJECT as a fresh list of fresh (name . value) conses with
fresh name strings, in the object's order; the values are the object's own.
Changing the list or a name does not change OBJECT."
  (check-type object json-object)
  (mapcar (lambda (member) (cons (%fresh-name (car member)) (cdr member)))
          (%json-object-members object)))

(defun json-object-count (object)
  "The number of members of OBJECT."
  (check-type object json-object)
  (%json-object-count object))

(defun %find-member (object name)
  "The (name . value) cons of OBJECT whose name holds the characters of NAME,
a %NAME, or NIL; a search by halves of the names in code point order."
  (let ((vector (%json-object-vector object))
        (order (%json-object-order object)))
    (labels ((search-between (low high)
               (if (>= low high)
                   nil
                   (let* ((middle (floor (+ low high) 2))
                          (member (svref vector (svref order middle))))
                     (cond ((%name< name (car member)) (search-between low middle))
                           ((%name< (car member) name) (search-between (1+ middle) high))
                           (t member))))))
      (search-between 0 (length order)))))

(defun json-object-get (object name)
  "Two values: the value of the member of OBJECT named NAME, a string, and
T; or NIL and NIL when OBJECT has no such member. Names are compared by code
point, so \"Id\" does not find \"id\". A member whose value is :NULL or
:FALSE answers that keyword and T. The cost is that of a search by halves:
the logarithm of the member count, whatever the names are."
  (check-type object json-object)
  (check-type name string)
  (let ((member (%find-member object (coerce name '%name))))
    (if member
        (values (cdr member) t)
        (values nil nil))))

(defun %checked-elements (values)
  "A fresh simple vector of VALUES, a proper list of transport values."
  (check-type values list)
  (%checked-list-length values)
  (mapc (lambda (value) (check-type value (satisfies json-value?))) values)
  (coerce values 'simple-vector))

(defun json-array (&rest values)
  "A fresh simple vector of VALUES, each a transport value; with no argument
the empty array. Signals a TYPE-ERROR when a value is not a transport
value. The report of that TYPE-ERROR prints the offending argument: never
show or log it where the argument could hold a secret. For a computed list
use JSON-ARRAY-FROM-LIST: APPLY with a very long list exhausts the stack."
  (%checked-elements values))

(defun json-array-from-list (values)
  "A fresh simple vector of the proper list VALUES, each a transport value.
(json-array-from-list '()) is the empty array, which is how a caller turns
an empty Lisp list into [] on purpose. A list that is not proper, and a
circular one, is a TYPE-ERROR and does not hang."
  (%checked-elements values))

(defun json-array? (value)
  "True when VALUE is a simple vector (and so not a string). It does not
look at the elements; JSON-VALUE? does."
  (simple-vector-p value))

(defun %clean-string? (string)
  "True when STRING holds no NUL and no surrogate code point."
  (every (lambda (character)
           (let ((code (char-code character)))
             (and (plusp code) (not (<= #xD800 code #xDFFF)))))
         string))

(defun %scalar-value? (value)
  "True when VALUE, which is not a simple vector, is a transport value."
  (typecase value
    (json-object t)
    (string (%clean-string? value))
    (integer t)
    (double-float (not (or (sb-ext:float-nan-p value) (sb-ext:float-infinity-p value))))
    (symbol (and (member value '(:true :false :null)) t))
    (t nil)))

(defun %expand-container (container depth pending)
  "The work list PENDING with each container directly inside CONTAINER pushed
on it as (element . DEPTH + 1), or :BAD when something directly inside is no
transport value: a bad scalar, or a member name that holds a NUL or a
surrogate code point."
  (flet ((push-element (more element)
           (cond ((eq more :bad) :bad)
                 ((or (simple-vector-p element) (json-object? element))
                  (cons (cons element (1+ depth)) more))
                 ((%scalar-value? element) more)
                 (t :bad))))
    (if (simple-vector-p container)
        (reduce #'push-element container :initial-value pending)
        (reduce (lambda (more member)
                  (if (and (not (eq more :bad)) (%clean-string? (car member)))
                      (push-element more (cdr member))
                      :bad))
                (%json-object-members container) :initial-value pending))))

(defun %scan-value (root stop-when-too-deep?)
  "One of :OK when ROOT is a transport value all the way down within
+JSON-MAX-DEPTH+, :BAD when something inside it is no transport value, and
:TOO-DEEP when it is nothing worse than too deep or cyclic. STOP-WHEN-TOO-DEEP?
answers :TOO-DEEP at the first container beyond the limit, without looking at
what is beyond; otherwise the scan goes on, so that :BAD wins over :TOO-DEEP.

The scan keeps its own work list, so the stack it uses does not depend on
ROOT. A table from each container to the greatest depth it has been reached
at, capped one beyond the limit, makes a container be visited again only when
it is reached deeper: at most +JSON-MAX-DEPTH+ + 1 times, so shared parts
cost little and a cycle ends."
  (if (not (or (simple-vector-p root) (json-object? root)))
      (if (%scalar-value? root) :ok :bad)
      (let ((reached (make-hash-table :test 'eq))
            (beyond (1+ +json-max-depth+)))
        (labels ((walk (pending too-deep?)
                   (if (endp pending)
                       (if too-deep? :too-deep :ok)
                       (let* ((container (car (first pending)))
                              (depth (min beyond (cdr (first pending))))
                              (seen (gethash container reached)))
                         (cond ((and seen (>= seen depth)) (walk (rest pending) too-deep?))
                               ((and stop-when-too-deep? (> depth +json-max-depth+)) :too-deep)
                               (t (setf (gethash container reached) depth)
                                  (let ((more (%expand-container container depth (rest pending))))
                                    (if (eq more :bad)
                                        :bad
                                        (walk more (or too-deep? (> depth +json-max-depth+))))))))))) 
          (walk (list (cons root 1)) nil)))))

(defun json-value? (value)
  "True when VALUE is a transport value all the way down: a JSON-OBJECT whose
member values are transport values; a simple vector whose elements are; a
string that holds no NUL (code 0) and no surrogate code point (#xD800 to
#xDFFF); an integer; a double-float that is neither an infinity nor a NaN; or
one of :TRUE, :FALSE and :NULL. NIL, T, a list, a single-float, a ratio, a
symbol, a character and a vector that is not simple are not.

A value nested deeper than +JSON-MAX-DEPTH+ is not (an empty array is depth
1), and so no cyclic value is: a vector that holds itself, or an object that
holds a vector that holds the object. Containers are walked with a work list
and a table of the greatest depth each was reached at, revisited only when
reached deeper, so a value that shares parts (2 ** 64 paths over 64 vectors)
is checked in a short time and the stack does not depend on VALUE.

An array is a mutable vector, so a value that was valid when an object was
built can be made invalid later by changing the array: JSON-VALUE? and
WRITE-JSON then report it. JSON-VALUE? is true of a value exactly when
WRITE-JSON writes it. It never signals, whatever VALUE is."
  (eq :ok (%scan-value value t)))
