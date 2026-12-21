(in-package #:konbini.lib.logging)

;;;; Levels and events. Everything here is pure.

(alexandria:define-constant +levels+ '(:debug :info :warn :error)
  :test #'equal
  :documentation "The levels, least severe first.")

(alexandria:define-constant +unprintable+ "<unprintable>"
  :test #'string=
  :documentation "What an event holds in place of a field value that is not
of a loggable type.")

(defun level? (object)
  "True when OBJECT is one of +LEVELS+."
  (and (member object +levels+ :test #'eq) t))

(defun level-name (level)
  "The name of LEVEL as a log line and a configuration value spell it:
\"debug\", \"info\", \"warn\" or \"error\". LEVEL must be a level."
  (check-type level (satisfies level?))
  (ecase level
    (:debug "debug")
    (:info "info")
    (:warn "warn")
    (:error "error")))

(defun parse-level (text)
  "The level whose LEVEL-NAME is exactly TEXT, a string, or NIL. Case
matters and nothing is trimmed: \"INFO\" and \" info\" give NIL."
  (check-type text string)
  (find text +levels+ :key #'level-name :test #'string=))

(defun level-enabled? (level minimum)
  "True when LEVEL is at least as severe as MINIMUM. Both must be levels."
  (check-type level (satisfies level?))
  (check-type minimum (satisfies level?))
  (<= (position minimum +levels+) (position level +levels+)))

(defun %name-character? (character first?)
  "True when CHARACTER can stand in an event code or a field name, at the
start when FIRST? is true."
  (or (char<= #\a character #\z)
      (and (not first?)
           (or (char<= #\0 character #\9) (char= #\_ character)))))

(defun %name? (object)
  "True when OBJECT is a string of 1 to 64 characters of the grammar of
EVENT-CODE?."
  (and (stringp object)
       (<= 1 (length object) 64)
       (nlet scan ((index 0))
         (cond ((= index (length object)) t)
               ((%name-character? (char object index) (zerop index)) (scan (1+ index)))
               (t nil)))))

(defun event-code? (object)
  "True when OBJECT is a string that can be an event code: 1 to 64
characters, each an ASCII lower-case letter, an ASCII digit or an
underscore, the first a letter. no_active_admin is one; NoAdmin, 1st and
the empty string are not."
  (%name? object))

(defun field-name? (object)
  "True when OBJECT is a string that can be a field name. The grammar is
that of EVENT-CODE?. The reserved names time, level and event satisfy it;
MAKE-EVENT refuses them separately."
  (%name? object))

(defstruct (event (:copier nil) (:constructor %make-event))
  "One log event: TIME-MS, a non-negative integer of milliseconds since
1970-01-01T00:00:00Z; LEVEL, a level; CODE, a stable event code; FIELDS, an
alist of (name . value) in the order given to MAKE-EVENT. An event is
immutable and shares no string with the code that made it."
  (time-ms 0 :read-only t :type (integer 0))
  (level :info :read-only t :type keyword)
  (code "" :read-only t :type string)
  (fields '() :read-only t :type list))

(defun %loggable? (value)
  "True when VALUE is a type an event keeps. Nothing here prints VALUE."
  (typep value '(or string integer (member :true :false :null))))

(defun %copy-field (field)
  "A fresh (name . value) for FIELD, a cons whose name is a string. A value of a type
an event does not keep becomes +UNPRINTABLE+, unprinted."
  (let ((value (cdr field)))
    (cons (copy-seq (car field))
          (cond ((stringp value) (copy-seq value))
                ((%loggable? value) value)
                (t +unprintable+)))))

(defun %check-field-names (fields)
  "Signal INVALID-EVENT unless every name in FIELDS satisfies FIELD-NAME?,
none is reserved and none is repeated. The reasons are reported in that
order over all of FIELDS."
  (unless (every (lambda (field) (field-name? (car field))) fields)
    (error 'invalid-event :reason :field-name))
  (when (some (lambda (field)
                (let ((name (car field)))
                  (or (string= name "time") (string= name "level") (string= name "event"))))
              fields)
    (error 'invalid-event :reason :reserved-field-name))
  (let ((seen (make-hash-table :test 'equal)))
    (nlet scan ((rest fields))
      (unless (endp rest)
        (let ((name (car (first rest))))
          (when (gethash name seen)
            (error 'invalid-event :reason :duplicate-field-name))
          (setf (gethash name seen) t)
          (scan (rest rest)))))))

(defun %check-level (level)
  "Signal INVALID-EVENT with reason :LEVEL unless LEVEL is a level."
  (unless (level? level) (error 'invalid-event :reason :level)))

(defun %check-code (code)
  "Signal INVALID-EVENT with reason :CODE unless CODE satisfies EVENT-CODE?."
  (unless (event-code? code) (error 'invalid-event :reason :code)))

(defun %check-fields (fields)
  "Signal INVALID-EVENT, in the order MAKE-EVENT documents, unless FIELDS
is a proper list of conses with valid, unreserved, distinct names."
  (unless (and (alexandria:proper-list-p fields) (every #'consp fields))
    (error 'invalid-event :reason :fields))
  (%check-field-names fields))

(defun make-event (time-ms level code &optional fields)
  "The event at TIME-MS of LEVEL with CODE and FIELDS.

FIELDS is an alist of (name . value). A value is kept when it is a string,
an integer, or one of :TRUE, :FALSE and :NULL; a string is copied. Any
other value (a secret handle, a condition, a pathname, a float, a symbol,
a list, anything) is replaced by +UNPRINTABLE+ without being printed,
described or inspected in any way: an object's print method is never run.

Signal INVALID-EVENT, with the reason in brackets, when
- LEVEL is not a level (:LEVEL);
- TIME-MS is not an integer from 0 to 253402300799999, the last
  millisecond of the year 9999 (:TIME);
- CODE does not satisfy EVENT-CODE? (:CODE);
- FIELDS is not a proper list of conses (:FIELDS);
- a field name does not satisfy FIELD-NAME? (:FIELD-NAME);
- a field name is time, level or event (:RESERVED-FIELD-NAME);
- two fields have the same name (:DUPLICATE-FIELD-NAME).
When several hold, the first in this order is the one reported. Neither
FIELDS nor any string in it is changed."
  (%check-level level)
  (unless (typep time-ms '(integer 0 253402300799999))
    (error 'invalid-event :reason :time))
  (%check-code code)
  (%check-fields fields)
  (%make-event :time-ms time-ms
               :level level
               :code (copy-seq code)
               :fields (mapcar #'%copy-field fields)))

;;; The garbage collection event (ADR 0015, "Garbage collection").

(defconstant +gc-pause-threshold-ms+ 100
  "A collection that paused the process for longer than this many
milliseconds is logged (the Phase 1 plan, decision 8).")

(defun gc-event (time-ms pause-ms heap-bytes)
  "The event for a collection that ended at TIME-MS, paused every thread
for PAUSE-MS milliseconds and left HEAP-BYTES bytes in use: level :INFO,
code gc_pause, fields pause_ms then heap_bytes. NIL when PAUSE-MS is not
above +GC-PAUSE-THRESHOLD-MS+. PAUSE-MS and HEAP-BYTES are non-negative
integers."
  (check-type pause-ms (integer 0))
  (check-type heap-bytes (integer 0))
  (when (> pause-ms +gc-pause-threshold-ms+)
    (make-event time-ms :info "gc_pause"
                (list (cons "pause_ms" pause-ms) (cons "heap_bytes" heap-bytes)))))
