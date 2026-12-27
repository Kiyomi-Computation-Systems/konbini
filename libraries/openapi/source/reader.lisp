(in-package #:konbini.lib.openapi.source)

;;;; The strict reader of the OpenAPI sources (ADR 0008, "Source layout and
;;;; fragment profile": "YAML anchors, aliases, custom tags, multiple
;;;; documents, duplicate keys, merge keys, and non-JSON scalar values are
;;;; rejected"). libyaml parses; this reads its event stream, refuses what the
;;;; profile forbids and builds a konbini.lib.json value. The events are
;;;; copied out of C and freed one at a time, so that what is left is a pure
;;;; walk over Lisp values. Nothing here reads a file, the environment or the
;;;; network.

(defconstant +source-max-depth+ +json-max-depth+
  "The deepest nesting of mappings and sequences READ-SOURCE accepts, the
root mapping being depth 1: the depth of the JSON parser, so that a value
read here can be written and read as JSON.")

(defconstant +source-max-octets+ 1048576
  "The most octets of UTF-8 READ-SOURCE accepts, 1 MiB. No record sets this
limit. It bounds what libyaml and the JSON library can be made to do with one
source: a fragment or a base document is a small fraction of it, and the
JSON library bounds neither a string nor a document.")

(defconstant +%excerpt-length+ 40
  "The most characters of a source line a refusal's message shows.")

(define-condition source-refused (error)
  ((reason :initarg :reason :initform :unspecified :reader source-refused-reason
           :documentation "One of the keywords READ-SOURCE documents.")
   (line :initarg :line :initform 1 :reader source-refused-line
         :documentation "The line of the fault, from 1.")
   (column :initarg :column :initform 1 :reader source-refused-column
           :documentation "The column of the fault, from 1, in characters.")
   (message :initarg :message :initform "The source is refused."
            :reader source-refused-message
            :documentation "A sentence that says what the fault is, with at most a short
excerpt of the line it is in."))
  (:documentation "A source that READ-SOURCE does not accept.")
  (:report (lambda (condition stream)
             (format stream "Source refused at line ~D, column ~D: ~A"
                     (source-refused-line condition)
                     (source-refused-column condition)
                     (source-refused-message condition)))))

(defun %description (reason)
  "The sentence for REASON."
  (ecase reason
    (:too-long "the source is longer than the limit.")
    (:invalid-utf-8 "the source is not well-formed UTF-8.")
    (:raw-line-break "a raw U+0085, U+2028 or U+2029 is not allowed: write an escape.")
    (:syntax "libyaml cannot read this.")
    (:empty "the source holds no document.")
    (:anchor "an anchor is not allowed.")
    (:alias "an alias is not allowed.")
    (:tag "a tag is not allowed.")
    (:merge-key "a merge key is not allowed.")
    (:duplicate-key "the mapping already has this key.")
    (:second-document "a second document is not allowed.")
    (:directive "a %YAML or %TAG directive is not allowed.")
    (:key-not-scalar "a key must be a scalar.")
    (:key-not-a-string "a key must read as a string: quote it.")
    (:root-not-mapping "the document must be a mapping.")
    (:too-deep "mappings and sequences are nested too deeply.")
    (:empty-value "an empty plain value is not allowed: write null or ''.")
    (:forbidden-character "a scalar may not hold a NUL or a surrogate.")
    (:number-out-of-range "the number is beyond the limits of the JSON library.")))

;;; Positions and excerpts

(defun %line-break? (character)
  "True when libyaml counts a line break at CHARACTER, a CR before a LF being
counted with the LF. libyaml counts one at U+0085, U+2028 and U+2029 too,
which %SOURCE-TEXT refuses before libyaml sees the source."
  (member character '(#\Linefeed #\Return)))

(defun %raw-line-break? (character)
  "True for U+0085, U+2028 and U+2029: YAML 1.1 ends a line at each, so that
libyaml would fold one to a space or a line feed, or drop the spaces beside
it, and the text would be read as another."
  (member (char-code character) '(#x85 #x2028 #x2029)))

(defun %position-of (text index)
  "Two values: the line and the column, from 1, of the character of TEXT at
INDEX, which may be the length of TEXT."
  (nlet next ((position 0) (line 1) (column 1))
    (if (>= position index)
        (values line column)
        (let ((character (char text position)))
          (cond ((and (char= character #\Return)
                      (< (1+ position) (length text))
                      (char= (char text (1+ position)) #\Linefeed))
                 (next (1+ position) line column))
                ((%line-break? character) (next (1+ position) (1+ line) 1))
                (t (next (1+ position) line (1+ column))))))))

(defun %line-start (text line)
  "The index at which the line LINE of TEXT, from 1, begins, or NIL."
  (nlet next ((position 0) (current 1))
    (cond ((= current line) position)
          ((>= position (length text)) nil)
          (t (let ((character (char text position)))
               (next (1+ position)
                     (if (and (%line-break? character)
                              (not (and (char= character #\Return)
                                        (< (1+ position) (length text))
                                        (char= (char text (1+ position)) #\Linefeed))))
                         (1+ current)
                         current)))))))

(defun %excerpt (text line column)
  "At most +%EXCERPT-LENGTH+ characters of the line LINE of TEXT from the
column COLUMN, with what does not print as a question mark; the empty string
when there is no such place."
  (let ((start (%line-start text line)))
    (if (null start)
        ""
        (let* ((end (or (position-if #'%line-break? text :start start) (length text)))
               (from (min end (+ start (1- column))))
               (to (min end (+ from +%excerpt-length+))))
          (map 'string (lambda (character)
                         (if (and (graphic-char-p character) (not (%raw-line-break? character)))
                             character
                             #\?))
               (subseq text from to))))))

(defun %refuse (reason line column &optional text problem)
  "Signals SOURCE-REFUSED with REASON at LINE and COLUMN. TEXT, the source,
is used for the excerpt of the message; PROBLEM is libyaml's own sentence."
  (error 'source-refused
         :reason reason :line line :column column
         :message (format nil "~A~@[ (libyaml: ~A)~]~@[ Near: ~S~]"
                          (%description reason)
                          problem
                          (let ((excerpt (and text (%excerpt text line column))))
                            (and excerpt (plusp (length excerpt)) excerpt)))))

;;; UTF-8

(defun %sequence-length (lead)
  "The number of octets of the UTF-8 sequence that LEAD begins, or 1 when
LEAD begins none."
  (cond ((< lead #xC0) 1)
        ((< lead #xE0) 2)
        ((< lead #xF0) 3)
        ((< lead #xF8) 4)
        (t 1)))

(defun %decode (octets start end)
  "The string of OCTETS from START to END, or NIL when they are not UTF-8."
  (handler-case (sb-ext:octets-to-string octets :start start :end end :external-format :utf-8)
    (sb-int:character-decoding-error () nil)))

(defun %refuse-invalid-utf-8 (octets)
  "Refuses OCTETS, which are not UTF-8, at the first sequence that does not
decode."
  (nlet next ((index 0) (decoded '()))
    (let* ((end (min (length octets) (+ index (%sequence-length (aref octets index)))))
           (piece (%decode octets index end)))
      (if (and piece (< end (length octets)))
          (next end (cons piece decoded))
          (let ((text (format nil "~{~A~}" (nreverse decoded))))
            (multiple-value-bind (line column) (%position-of text (length text))
              (%refuse :invalid-utf-8 line column)))))))

(defun %decoded-source (source)
  "Two values: SOURCE, a string or a vector of octets, as a string and as
UTF-8 octets. Refuses a source beyond +SOURCE-MAX-OCTETS+ or that is not
UTF-8."
  (flet ((bound (length)
           (when (> length +source-max-octets+)
             (%refuse :too-long 1 1))))
    (bound (length source))
    (etypecase source
      (string
       (let ((surrogate (position-if (lambda (character)
                                       (<= #xD800 (char-code character) #xDFFF))
                                     source)))
         (when surrogate
           (multiple-value-bind (line column) (%position-of source surrogate)
             (%refuse :invalid-utf-8 line column))))
       (let ((octets (sb-ext:string-to-octets source :external-format :utf-8)))
         (bound (length octets))
         (values source octets)))
      ((vector (unsigned-byte 8))
       (let* ((octets (coerce source '(simple-array (unsigned-byte 8) (*))))
              (text (%decode octets 0 (length octets))))
         (if text
             (values text octets)
             (%refuse-invalid-utf-8 octets)))))))

(defun %without-mark (text)
  "TEXT without the byte order mark it may begin with, which is no character
of a line: positions and excerpts are of this."
  (if (and (plusp (length text)) (char= (char text 0) (code-char #xFEFF)))
      (subseq text 1)
      text))

(defun %source-text (source)
  "Three values: SOURCE, a string or a vector of octets, as the string that
positions are counted in; the UTF-8 octets libyaml reads, the byte order mark
included; and the number of octets of that mark, 3 or 0. Refuses what
%DECODED-SOURCE refuses, and a raw line break of %RAW-LINE-BREAK?."
  (multiple-value-bind (decoded octets) (%decoded-source source)
    (let* ((text (%without-mark decoded))
           (raw (position-if #'%raw-line-break? text)))
      (when raw
        (multiple-value-bind (line column) (%position-of text raw)
          (%refuse :raw-line-break line column text)))
      (values text octets (if (eq text decoded) 0 3)))))

;;; libyaml

(defstruct (event (:copier nil))
  "What one libyaml event says, copied out of C."
  (kind nil :read-only t :type keyword)
  (line 1 :read-only t :type (integer 1))
  (column 1 :read-only t :type (integer 1))
  (anchor? nil :read-only t)
  (tag? nil :read-only t)
  (directive? nil :read-only t)
  (value "" :read-only t :type string)
  (plain? nil :read-only t))

(defun %data-pointer (event member)
  "The pointer to the member MEMBER of the data union of the event at EVENT."
  (cffi:foreign-slot-pointer
   (cffi:foreign-slot-pointer event '(:struct libyaml.event:event-t) 'libyaml.event:data)
   '(:union libyaml.event:data-t)
   member))

(defun %slot-pointer (struct-pointer struct slot)
  "The pointer held in the slot SLOT of the STRUCT at STRUCT-POINTER."
  (cffi:mem-ref (cffi:foreign-slot-pointer struct-pointer struct slot) :pointer))

(defun %null-slot? (struct-pointer struct slot)
  (cffi:null-pointer-p (%slot-pointer struct-pointer struct slot)))

(defun %mark-position (mark)
  "Two values: the line and column, from 1, of the libyaml mark at MARK."
  (values (1+ (libyaml.basic::mark-line mark))
          (1+ (libyaml.basic::mark-column mark))))

(defun %copy-event (event)
  "The EVENT struct of the libyaml event at EVENT."
  (let ((kind (libyaml.event:event-type event))
        (start (cffi:foreign-slot-pointer event '(:struct libyaml.event:event-t)
                                          'libyaml.event:start-mark)))
    (multiple-value-bind (line column) (%mark-position start)
      (case kind
        (:scalar-event
         (let ((data (%data-pointer event 'libyaml.event::scalar))
               (type '(:struct libyaml.event::scalar-t)))
           (make-event
            :kind kind :line line :column column
            :anchor? (not (%null-slot? data type 'libyaml.event::anchor))
            :tag? (not (%null-slot? data type 'libyaml.event::tag))
            ;; with its length: a scalar may hold a NUL
            :value (cffi:foreign-string-to-lisp
                    (%slot-pointer data type 'libyaml.event::value)
                    :count (cffi:foreign-slot-value data type 'libyaml.event::length)
                    :encoding :utf-8)
            :plain? (eq (cffi:foreign-slot-value data type 'libyaml.event::style)
                        :plain-scalar-style))))
        ((:sequence-start-event :mapping-start-event)
         (let ((data (%data-pointer event (if (eq kind :sequence-start-event)
                                              'libyaml.event::sequence-start
                                              'libyaml.event::mapping-start)))
               (type (if (eq kind :sequence-start-event)
                         '(:struct libyaml.event::sequence-start-t)
                         '(:struct libyaml.event::mapping-start-t))))
           (make-event :kind kind :line line :column column
                       :anchor? (not (%null-slot? data type 'libyaml.event::anchor))
                       :tag? (not (%null-slot? data type 'libyaml.event::tag)))))
        (:document-start-event
         (let* ((data (%data-pointer event 'libyaml.event::document-start))
                (type '(:struct libyaml.event::document-start-t))
                (tags (cffi:foreign-slot-pointer data type 'libyaml.event::tag-directives))
                (tags-type '(:struct libyaml.event::tag-directives-t)))
           (make-event
            :kind kind :line line :column column
            :directive? (not (and (%null-slot? data type 'libyaml.event::version-directive)
                                  (cffi:pointer-eq
                                   (%slot-pointer tags tags-type 'libyaml.event::start)
                                   (%slot-pointer tags tags-type 'libyaml.event::end)))))))
        (t (make-event :kind kind :line line :column column))))))

(defun %parser-refusal (parser text mark-octets)
  "Refuses TEXT with what the libyaml parser at PARSER says is wrong.
MARK-OCTETS is the length of the byte order mark before TEXT."
  (let ((type '(:struct libyaml.parser:parser-t)))
    (let ((kind (cffi:foreign-slot-value parser type 'libyaml.parser::error))
          (problem (cffi:foreign-slot-value parser type 'libyaml.parser::problem)))
      (if (eq kind :reader-error)
          ;; a reader error has a byte offset and no mark
          (let* ((offset (cffi:foreign-slot-value parser type 'libyaml.parser::problem-offset))
                 (prefix (%decode (sb-ext:string-to-octets text :external-format :utf-8)
                                  0 (max 0 (- offset mark-octets)))))
            (multiple-value-bind (line column) (%position-of text (length (or prefix "")))
              (%refuse :syntax line column text problem)))
          (multiple-value-bind (line column)
              (%mark-position (cffi:foreign-slot-pointer parser type 'libyaml.parser::problem-mark))
            (%refuse :syntax line column text problem))))))

(defun %next-event (parser event text mark-octets)
  "The next event of the libyaml parser at PARSER, read into the event at
EVENT and freed from it; TEXT is the source, for a refusal."
  (unless (libyaml.parser:parse parser event)
    (%parser-refusal parser text mark-octets))
  (unwind-protect (%copy-event event)
    (libyaml.event:event-delete event)))

(defun %call-with-events! (text octets mark-octets function)
  "The value of FUNCTION called with a function of no arguments that answers
the next event of OCTETS, the UTF-8 of TEXT. Every C object made here is
freed before this returns or unwinds: the parser and event structs have the
extent of this call, and libyaml's own memory and the copy of the source are
freed by hand."
  (cffi:with-foreign-objects ((parser '(:struct libyaml.parser:parser-t))
                              (event '(:struct libyaml.event:event-t)))
    (let ((buffer (cffi:foreign-alloc :uint8 :count (max 1 (length octets)))))
      (unwind-protect
           (progn
             (dotimes (index (length octets))
               (setf (cffi:mem-aref buffer :uint8 index) (aref octets index)))
             (when (zerop (libyaml.parser:initialize parser))
               (%refuse :syntax 1 1 text "out of memory"))
             (unwind-protect
                  (progn
                    (libyaml.parser:set-input-string parser buffer (length octets))
                    ;; The encoding is not set: that would skip libyaml's
                    ;; removal of a byte order mark. %SOURCE-TEXT has seen
                    ;; that the source is UTF-8.
                    (funcall function
                             (lambda () (%next-event parser event text mark-octets))))
               (libyaml.parser:parser-delete parser)))
        (cffi:foreign-free buffer)))))

;;; Values

(defun %digits-end (text start)
  "The index of the first character of TEXT from START that is no ASCII digit."
  (or (position-if-not (lambda (character) (char<= #\0 character #\9)) text :start start)
      (length text)))

(defun %json-number? (text)
  "True when TEXT is a number by the grammar of RFC 8259, section 6."
  (flet ((at (index set)
           (and (< index (length text)) (find (char text index) set)))
         (digit-at? (index)
           (and (< index (length text)) (char<= #\0 (char text index) #\9))))
    (let* ((integer (if (at 0 "-") 1 0)))
      (and (digit-at? integer)
           (let* ((integer-end (if (char= (char text integer) #\0)
                                   (1+ integer)
                                   (%digits-end text integer)))
                  (fraction-end (if (at integer-end ".")
                                    (and (digit-at? (1+ integer-end))
                                         (%digits-end text (1+ integer-end)))
                                    integer-end)))
             (and fraction-end
                  (let ((end (if (at fraction-end "eE")
                                 (let ((digits (if (at (1+ fraction-end) "+-")
                                                   (+ fraction-end 2)
                                                   (1+ fraction-end))))
                                   (and (digit-at? digits) (%digits-end text digits)))
                                 fraction-end)))
                    (eql end (length text)))))))))

(defun %plain-literal (text)
  "Two values for the plain scalar TEXT: its transport value and T for true,
false and null; NIL and :NUMBER for a number by JSON's grammar, which the
caller reads; and NIL and NIL for a string."
  (cond ((string= text "true") (values :true t))
        ((string= text "false") (values :false t))
        ((string= text "null") (values :null t))
        ((%json-number? text) (values nil :number))
        (t (values nil nil))))

(defun %scalar-value (event text)
  "The transport value of the scalar EVENT of the source TEXT, in the place
of a value."
  (let ((value (event-value event))
        (line (event-line event))
        (column (event-column event)))
    (when (find (code-char 0) value)
      (%refuse :forbidden-character line column text))
    (if (event-plain? event)
        (progn
          (when (zerop (length value))
            (%refuse :empty-value line column text))
          (multiple-value-bind (literal kind) (%plain-literal value)
            (case kind
              ((nil) value)
              (:number
               (handler-case
                   (parse-json (sb-ext:string-to-octets value :external-format :utf-8))
                 (json-malformed () (%refuse :number-out-of-range line column text))))
              (t literal))))
        value)))

(defun %key-name (event seen text)
  "The member name of the scalar EVENT of the source TEXT in the place of a
key, after the checks of a key. SEEN is the table of the names the mapping
already has."
  (let ((name (event-value event))
        (line (event-line event))
        (column (event-column event)))
    (when (find (code-char 0) name)
      (%refuse :forbidden-character line column text))
    (when (event-plain? event)
      (when (zerop (length name))
        (%refuse :empty-value line column text))
      (when (string= name "<<")
        (%refuse :merge-key line column text))
      (when (nth-value 1 (%plain-literal name))
        (%refuse :key-not-a-string line column text)))
    (when (gethash name seen)
      (%refuse :duplicate-key line column text))
    name))

(defstruct (frame (:copier nil))
  "A mapping or sequence being read: its KIND, :MAPPING or :SEQUENCE; the
ITEMS read, latest first; the KEY waiting for its value, or NIL; and SEEN,
the names of a mapping, a table this frame alone holds."
  (kind :mapping :read-only t :type (member :mapping :sequence))
  (items '() :read-only t :type list)
  (key nil :read-only t)
  (seen nil :read-only t))

(defun %add (frame value)
  "FRAME with VALUE read: a member when it waits for one, an element otherwise."
  (ecase (frame-kind frame)
    (:sequence (make-frame :kind :sequence :items (cons value (frame-items frame))))
    (:mapping (make-frame :kind :mapping
                          :items (acons (frame-key frame) value (frame-items frame))
                          :seen (frame-seen frame)))))

(defun %key-place? (frame)
  "True when what FRAME reads next is a key."
  (and frame (eq (frame-kind frame) :mapping) (not (frame-key frame))))

(defun %frame-value (frame)
  "The transport value that FRAME, complete, holds."
  (ecase (frame-kind frame)
    (:sequence (json-array-from-list (reverse (frame-items frame))))
    (:mapping (json-object-from-alist (reverse (frame-items frame))))))

(defun %read-events (next text)
  "The transport value of the one document that NEXT, a function of no
arguments that answers events, gives, for the source TEXT."
  (nlet step! ((frames '()) (depth 0) (documents 0) (root nil))
    (let* ((event (funcall next))
           (kind (event-kind event))
           (line (event-line event))
           (column (event-column event))
           (top (first frames)))
      (flet ((refuse (reason)
               (%refuse reason line column text))
             (deliver (value)
               (if frames
                   (values (cons (%add top value) (rest frames)) root)
                   (values '() value))))
        (when (event-anchor? event) (refuse :anchor))
        (when (event-tag? event) (refuse :tag))
        (ecase kind
          ((:stream-start-event :document-end-event)
           (step! frames depth documents root))
          (:document-start-event
           (when (event-directive? event) (refuse :directive))
           (when (plusp documents) (refuse :second-document))
           (step! frames depth (1+ documents) root))
          (:stream-end-event
           (unless root (refuse :empty))
           root)
          (:alias-event (refuse :alias))
          ((:mapping-start-event :sequence-start-event)
           (cond ((%key-place? top) (refuse :key-not-scalar))
                 ((and (null frames) (eq kind :sequence-start-event)) (refuse :root-not-mapping))
                 ((>= depth +source-max-depth+) (refuse :too-deep)))
           (step! (cons (if (eq kind :mapping-start-event)
                            (make-frame :kind :mapping :seen (make-hash-table :test 'equal))
                            (make-frame :kind :sequence))
                        frames)
                  (1+ depth) documents root))
          ((:mapping-end-event :sequence-end-event)
           (let ((value (%frame-value top))
                 (rest (rest frames)))
             (if rest
                 (step! (cons (%add (first rest) value) (rest rest)) (1- depth) documents root)
                 (step! '() 0 documents value))))
          (:scalar-event
           (cond ((null frames) (refuse :root-not-mapping))
                 ((%key-place? top)
                  (let ((name (%key-name event (frame-seen top) text)))
                    (setf (gethash name (frame-seen top)) t)
                    (step! (cons (make-frame :kind :mapping :items (frame-items top)
                                             :key name :seen (frame-seen top))
                                 (rest frames))
                           depth documents root)))
                 (t (multiple-value-bind (more root*) (deliver (%scalar-value event text))
                      (step! more depth documents root*))))))))))

(defun read-source (source)
  "The konbini.lib.json value of SOURCE, one OpenAPI source document written
as JSON-compatible YAML (ADR 0008, \"Source layout and fragment profile\"):
SOURCE is a string, or a vector of (unsigned-byte 8) holding UTF-8, and
anything else is a TYPE-ERROR. A byte order mark may begin it, and is left out
of positions. The result is a JSON-OBJECT whose members keep
their order.

A plain scalar that is exactly JSON's true, false or null, or a number by
JSON's grammar, is that value (:TRUE, :FALSE, :NULL, an integer, or a double
for a fraction or an exponent, with the limits of PARSE-JSON). Every other
plain scalar, and every quoted or block scalar, is a string. A mapping key is
a scalar whose value is a string: a plain key that reads as another value is
refused.

Every refusal signals SOURCE-REFUSED with a line, a column and one of these
reasons:

  :TOO-LONG             more than +SOURCE-MAX-OCTETS+ octets.
  :INVALID-UTF-8        the source is not well-formed UTF-8, or holds a
                        surrogate.
  :RAW-LINE-BREAK       the source holds a raw U+0085, U+2028 or U+2029,
                        anywhere. The escapes \\N, \\L, \\P and \\u0085 and the
                        like in a double-quoted scalar give the characters.
  :SYNTAX               libyaml cannot read the source.
  :EMPTY                the source holds no document.
  :ANCHOR  :ALIAS  :TAG the source has one; any tag, the bare ! included.
  :MERGE-KEY            a plain << as a key. A quoted one is an ordinary key.
  :DUPLICATE-KEY        a mapping has two keys of the same characters.
  :SECOND-DOCUMENT      a second document, a trailing --- included.
  :DIRECTIVE            a %YAML or %TAG directive.
  :KEY-NOT-SCALAR       a mapping or sequence as a key.
  :KEY-NOT-A-STRING     a plain key that is true, false, null or a number
                        (ADR 0008: response status keys are quoted strings).
  :ROOT-NOT-MAPPING     the document is not a mapping.
  :TOO-DEEP             nesting deeper than +SOURCE-MAX-DEPTH+.
  :EMPTY-VALUE          an empty plain scalar, as in a: with nothing after it.
  :FORBIDDEN-CHARACTER  a scalar holds a NUL, written \\0 or \\x00.
  :NUMBER-OUT-OF-RANGE  a number beyond the limits of PARSE-JSON.

When a source is wrong in several ways, which reason is given is not
promised."
  (check-type source (or string (vector (unsigned-byte 8))))
  (multiple-value-bind (text octets mark-octets) (%source-text source)
    (%call-with-events! text octets mark-octets
                        (lambda (next) (%read-events next text)))))
