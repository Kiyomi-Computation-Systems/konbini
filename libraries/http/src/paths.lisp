(in-package #:konbini.lib.http)

;;;; Mounts and route templates (ADR 0003, "Mount validation", "Provider
;;;; route validation", "Canonical path grammar").

(alexandria:define-constant +api-version-root+ "/api/v1" :test #'string=
  :documentation "The API version root (ADR 0003, \"API version root\").")

;;; Lists

(defun %proper-list? (value)
  "True when VALUE is a proper list: NIL, or conses ending in NIL. Answers NIL
for a dotted list, a circular list and any non-list, and always terminates
(Floyd's tortoise and hare). The one proper-list test of this library."
  (labels ((walk (slow fast)
             (cond ((null fast) t)
                   ((atom fast) nil)
                   ((null (cdr fast)) t)
                   ((atom (cdr fast)) nil)
                   (t (let ((slow (cdr slow))
                            (fast (cddr fast)))
                        (if (eq slow fast)
                            nil
                            (walk slow fast)))))))
    (walk value value)))

;;; Characters and segments shared by mounts and templates

(defun %non-ascii? (character)
  "True when CHARACTER's code is above 127."
  (> (char-code character) 127))

(defun %kebab-character? (character)
  "True for the ASCII letters a to z, the digits 0 to 9 and the hyphen."
  (or (char<= #\a character #\z)
      (char<= #\0 character #\9)
      (char= #\- character)))

(defun %kebab-segment? (segment)
  "True when SEGMENT is one or more of a to z, 0 to 9 and the hyphen, and
neither begins nor ends with a hyphen."
  (let ((end (length segment)))
    (and (plusp end)
         (every #'%kebab-character? segment)
         (char/= #\- (char segment 0))
         (char/= #\- (char segment (1- end))))))

(defun %dot-segment? (segment)
  "True when SEGMENT is \".\" or \"..\"."
  (or (string= "." segment) (string= ".." segment)))

(defun %split-segments (text)
  "A fresh list of the segments of TEXT, which begins with a slash: the
pieces between its slashes, empty ones included."
  (labels ((walk (start segments)
             (let ((slash (position #\/ text :start start)))
               (if slash
                   (walk (1+ slash) (cons (subseq text start slash) segments))
                   (nreverse (cons (subseq text start) segments))))))
    (walk 1 '())))

(defun %keyword-bindings? (value)
  "True when VALUE is a proper list of conses whose cars are keywords."
  (and (%proper-list? value)
       (every (lambda (binding) (and (consp binding) (keywordp (car binding)))) value)))

(deftype keyword-bindings ()
  "A proper list of conses (KEYWORD . MOUNT): what VALIDATE-MOUNTS takes."
  '(satisfies %keyword-bindings?))

(defun %version-root-segments ()
  "The segments of +API-VERSION-ROOT+ from the left: the one place they are
derived from it."
  (%split-segments +api-version-root+))

(defun %begins-with-version-root? (segments)
  "True when the first segments of SEGMENTS, strings or lists, are the
literals of +API-VERSION-ROOT+."
  (let ((root (%version-root-segments)))
    (and (rest segments)
         (equal (first root) (first segments))
         (equal (second root) (second segments)))))

(defun %type-error! (datum expected-type)
  "Signal a TYPE-ERROR for DATUM against EXPECTED-TYPE."
  (error 'type-error :datum datum :expected-type expected-type))

(defun mount-fault (value)
  "NIL when VALUE is a canonical public mount by rules 1 to 6 of ADR 0003,
\"Mount validation\"; otherwise a keyword that says why not. It never
signals, whatever VALUE is, and it changes nothing: a value that would need
case folding, slash removal, decoding or dot-segment resolution is refused,
never corrected.

The faults are looked for in this order, and the first found is answered:

  :NOT-A-STRING          VALUE is not a string.
  :EMPTY                 the empty string.
  :NOT-ASCII             a character whose code is above 127.
  :NOT-ABSOLUTE          the first character is not a slash.
  :QUERY                 a question mark anywhere.
  :FRAGMENT              a number sign anywhere.
  :PERCENT-ESCAPE        a percent sign anywhere.
  :BACKSLASH             a backslash anywhere.
  :ROUTER-SYNTAX         one of { } : * anywhere: a route parameter, a
                         wildcard or a router's own syntax.
  :TRAILING-SLASH        the last character is a slash (so \"/\" is this).
  :EMPTY-SEGMENT         two slashes in a row.
  :DOT-SEGMENT           a segment that is \".\" or \"..\".
  :BAD-SEGMENT           a segment that is not one or more of the ASCII
                         letters a to z, the digits 0 to 9 and the hyphen,
                         or that begins or ends with a hyphen. An uppercase
                         letter, an underscore, a space, a control character
                         and a dot inside a segment are all this.
  :OUTSIDE-VERSION-ROOT  the first two segments are not \"api\" and \"v1\".
  :VERSION-ROOT-ITSELF   it is exactly \"/api/v1\".

So \"/api/v1/archives\" and \"/api/v1/my-team/feed-reader2\" are mounts;
\"/api/v1\", \"/api/v10/x\", \"/api/v1x\", \"/API/v1/x\", \"/api/v1/x/\",
\"api/v1/x\", \"/api/v1//x\", \"/api/v1/-x\", \"/api/v1/x-\" and
\"/api/v1/a_b\" are not. Two hyphens in a row inside a segment are allowed."
  (cond ((not (stringp value)) :not-a-string)
        ((zerop (length value)) :empty)
        ((some #'%non-ascii? value) :not-ascii)
        ((char/= #\/ (char value 0)) :not-absolute)
        ((find #\? value) :query)
        ((find #\# value) :fragment)
        ((find #\% value) :percent-escape)
        ((find #\\ value) :backslash)
        ((find-if (lambda (character) (find character "{}:*")) value) :router-syntax)
        ((char= #\/ (char value (1- (length value)))) :trailing-slash)
        ((search "//" value) :empty-segment)
        (t (let ((segments (%split-segments value)))
             (cond ((some #'%dot-segment? segments) :dot-segment)
                   ((notevery #'%kebab-segment? segments) :bad-segment)
                   ((not (%begins-with-version-root? segments)) :outside-version-root)
                   ((null (cddr segments)) :version-root-itself)
                   (t nil))))))

(defun mounts-overlap? (mount other)
  "True when MOUNT and OTHER, two canonical mounts, are equal or one is a
segment-prefix ancestor of the other (rule 8). The comparison is by whole
segments: \"/api/v1/arch\" and \"/api/v1/archives\" do not overlap, and
\"/api/v1/archives\" and \"/api/v1/archives/old\" do. Signals a TYPE-ERROR
when either is not a string; what it answers for a string that is not a
canonical mount is not promised."
  (check-type mount string)
  (check-type other string)
  (flet ((ancestor? (short long)
           (let ((end (length short)))
             (and (< end (length long))
                  (string= short long :end2 end)
                  (char= #\/ (char long end))))))
    (or (string= mount other)
        (ancestor? mount other)
        (ancestor? other mount))))

(defstruct (mount-map (:constructor %make-mount-map (%entries))
                      (:copier nil)
                      (:predicate mount-map?))
  "The validated mounts of an application: one canonical mount for each
capability. Immutable. Made only by VALIDATE-MOUNTS."
  (%entries '() :type list :read-only t))

(defun validate-mounts (bindings)
  "The MOUNT-MAP of BINDINGS, a proper list of conses (CAPABILITY . MOUNT)
where CAPABILITY is a keyword and MOUNT is the configured value. The empty
list gives an empty map. Signals a TYPE-ERROR when BINDINGS is not a proper
list of conses whose cars are keywords (NIL is not a capability), and a
MOUNT-INVALID when the mounts break a rule:

  a reason of MOUNT-FAULT   one mount breaks rules 1 to 6. CAPABILITY is
                            its capability.
  :DUPLICATE-CAPABILITY     one capability is bound twice. CAPABILITY and
                            OTHER-CAPABILITY are both that capability.
  :DUPLICATE                two capabilities have the same mount (rule 7).
  :OVERLAP                  one capability's mount is a segment-prefix
                            ancestor of another's (rule 8), whatever routes
                            either has.

Which fault is reported does not depend on the order of BINDINGS. A
capability bound twice is reported first; then the capabilities are taken
in ascending order of their names (STRING<) and the first with a fault of
its own mount is reported; then the pairs, in the same order, with
CAPABILITY the lesser name and OTHER-CAPABILITY the greater, and for one
CAPABILITY the least OTHER-CAPABILITY.

Rule 9 (the capability is enabled and has exactly one provider) is the
application's and is not looked at here. The map copies the mounts: changing
BINDINGS or its strings afterwards changes nothing."
  (unless (typep bindings 'keyword-bindings)
    (%type-error! bindings 'keyword-bindings))
  (let* ((sorted (stable-sort (copy-list bindings) #'string< :key #'car))
         (fault (or (%duplicate-capability-fault sorted)
                    (%mount-fault-of-bindings sorted)
                    (%pair-fault sorted))))
    (when fault
      (destructuring-bind (reason capability &optional other) fault
        (error 'mount-invalid :reason reason :capability capability
                              :other-capability other)))
    (%make-mount-map (mapcar (lambda (binding)
                               (cons (car binding) (copy-seq (cdr binding))))
                             sorted))))

(defun %duplicate-capability-fault (sorted)
  "(:DUPLICATE-CAPABILITY name name) for the least capability that SORTED, a
list of bindings ascending by capability name, binds twice, or NIL."
  (labels ((walk (remaining)
             (cond ((endp (rest remaining)) nil)
                   ((eq (car (first remaining)) (car (second remaining)))
                    (list :duplicate-capability (car (first remaining))
                          (car (first remaining))))
                   (t (walk (rest remaining))))))
    (walk sorted)))

(defun %mount-fault-of-bindings (sorted)
  "(reason capability) for the first binding of SORTED whose mount breaks a
rule of MOUNT-FAULT, or NIL."
  (labels ((walk (remaining)
             (if (endp remaining)
                 nil
                 (let ((fault (mount-fault (cdr (first remaining)))))
                   (if fault
                       (list fault (car (first remaining)))
                       (walk (rest remaining)))))))
    (walk sorted)))

(defun %pair-fault (sorted)
  "(reason lesser greater) for the first pair of SORTED, in name order, whose
mounts are equal or overlap, or NIL. The mounts are all valid strings."
  (labels ((against (binding others)
             (cond ((endp others) nil)
                   ((string= (cdr binding) (cdr (first others)))
                    (list :duplicate (car binding) (car (first others))))
                   ((mounts-overlap? (cdr binding) (cdr (first others)))
                    (list :overlap (car binding) (car (first others))))
                   (t (against binding (rest others)))))
           (walk (remaining)
             (if (endp remaining)
                 nil
                 (or (against (first remaining) (rest remaining))
                     (walk (rest remaining))))))
    (walk sorted)))

(defun mount-map-entries (map)
  "A fresh list of fresh conses (CAPABILITY . MOUNT) for every capability of
MAP, in ascending order of the capabilities' names (STRING<). The mounts are
fresh strings. Signals a TYPE-ERROR when MAP is not a MOUNT-MAP."
  (check-type map mount-map)
  (mapcar (lambda (entry) (cons (car entry) (copy-seq (cdr entry))))
          (mount-map-%entries map)))

(defun mount-of (map capability)
  "The mount of CAPABILITY in MAP as a fresh string, or NIL when MAP binds
no such capability. Signals a TYPE-ERROR when MAP is not a MOUNT-MAP or
CAPABILITY is not a keyword."
  (check-type map mount-map)
  (check-type capability keyword)
  (let ((entry (assoc capability (mount-map-%entries map))))
    (and entry (copy-seq (cdr entry)))))

(defstruct (route-template (:constructor %make-route-template (%segments))
                           (:copier nil)
                           (:predicate route-template?))
  "A mount-relative route template: \"/bookmarks/{bookmark_id}\". Immutable.
Made only by PARSE-ROUTE-TEMPLATE."
  (%segments '() :type list :read-only t))

(defun parse-route-template (text)
  "The ROUTE-TEMPLATE that TEXT, a string, spells (ADR 0003, \"Provider
route validation\"). A template is one or more segments, each after one
slash. A segment is a literal, in lowercase kebab-case, or a parameter: a
snake_case name (SNAKE-CASE-NAME? of konbini.lib.json) between one { and
one }, which is the whole segment.

Signals a TYPE-ERROR when TEXT is not a string, and a TEMPLATE-INVALID with
the first of these reasons, looked for in this order:

  :EMPTY                  the empty string.
  :NOT-ASCII              a character whose code is above 127.
  :NO-LEADING-SLASH       the first character is not a slash.
  :QUERY                  a question mark anywhere.
  :FRAGMENT               a number sign anywhere.
  :PERCENT-ESCAPE         a percent sign anywhere.
  :BACKSLASH              a backslash anywhere.
  :WILDCARD               an asterisk anywhere: no catch-all is approved.
  :TRAILING-SLASH         the last character is a slash. \"/\" alone is
                          this: a provider has no operation at its mount
                          itself.
  :EMPTY-SEGMENT          two slashes in a row.
  :DOT-SEGMENT            a segment that is \".\" or \"..\".
  then, for each segment from the left, the first of:
  :BAD-PARAMETER          the segment holds a { or a } and is not exactly
                          {name} with a snake_case name: \"{}\", \"{a\",
                          \"a{b}\", \"{a}{b}\", \"{bookmarkId}\", \"{a-b}\".
  :DUPLICATE-PARAMETER    a parameter name used by an earlier segment.
  :BAD-LITERAL            a literal that is not one or more of a to z, 0 to
                          9 and the hyphen, or that begins or ends with a
                          hyphen. An uppercase letter, an underscore, a
                          colon and a dot are this.
  and last:
  :INCLUDES-VERSION-ROOT  the first two segments are the literals \"api\"
                          and \"v1\": a template omits the version root.

So \"/bookmarks\", \"/bookmarks/{bookmark_id}\", \"/sessions/current\" and
\"/locations/{location_id}/forecast\" are templates. A template cannot say
which mount it is under, so that it omits its mount is not checked here."
  (check-type text string)
  (multiple-value-bind (segments reason) (%parse-template text)
    (when reason
      (error 'template-invalid :reason reason))
    (%make-route-template segments)))

(defun %template-text-fault (text)
  "The reason, a keyword, of the first fault in TEXT that is looked for on
the whole string, or NIL."
  (cond ((zerop (length text)) :empty)
        ((some #'%non-ascii? text) :not-ascii)
        ((char/= #\/ (char text 0)) :no-leading-slash)
        ((find #\? text) :query)
        ((find #\# text) :fragment)
        ((find #\% text) :percent-escape)
        ((find #\\ text) :backslash)
        ((find #\* text) :wildcard)
        ((char= #\/ (char text (1- (length text)))) :trailing-slash)
        ((search "//" text) :empty-segment)
        ((some #'%dot-segment? (%split-segments text)) :dot-segment)
        (t nil)))

(defun %parameter-name (segment)
  "The name in SEGMENT when it is exactly {name} with a snake_case name, else
NIL."
  (let ((end (length segment)))
    (and (> end 2)
         (char= #\{ (char segment 0))
         (char= #\} (char segment (1- end)))
         (let ((name (subseq segment 1 (1- end))))
           (and (snake-case-name? name) name)))))

(defun %parse-template (text)
  "(values SEGMENTS NIL) for a valid TEXT, where SEGMENTS holds fresh strings
and fresh lists (:PARAMETER name), or (values NIL REASON)."
  (let ((fault (%template-text-fault text)))
    (if fault
        (values nil fault)
        (let ((seen (make-hash-table :test 'equal)))
          (labels ((walk (remaining parsed)
                     (if (endp remaining)
                         (%check-version-root (nreverse parsed))
                         (let ((segment (first remaining)))
                           (cond ((or (find #\{ segment) (find #\} segment))
                                  (let ((name (%parameter-name segment)))
                                    (cond ((null name) (values nil :bad-parameter))
                                          ((gethash name seen)
                                           (values nil :duplicate-parameter))
                                          (t (setf (gethash name seen) t)
                                             (walk (rest remaining)
                                                   (cons (list :parameter name) parsed))))))
                                 ((not (%kebab-segment? segment)) (values nil :bad-literal))
                                 (t (walk (rest remaining) (cons segment parsed))))))))
            (walk (%split-segments text) '()))))))

(defun %check-version-root (segments)
  "(values SEGMENTS NIL), or (values NIL :INCLUDES-VERSION-ROOT) when the
first two of SEGMENTS are the literals \"api\" and \"v1\"."
  (if (%begins-with-version-root? segments)
      (values nil :includes-version-root)
      (values segments nil)))

(defun %copy-segments (segments)
  "A fresh copy of SEGMENTS, strings and (:PARAMETER name) lists alike."
  (mapcar (lambda (segment)
            (if (stringp segment)
                (copy-seq segment)
                (list :parameter (copy-seq (second segment)))))
          segments))

(defun %template-text (template parameter-format)
  "The text of TEMPLATE, writing each parameter with PARAMETER-FORMAT."
  (with-output-to-string (stream)
    (dolist (segment (route-template-%segments template))
      (write-char #\/ stream)
      (if (stringp segment)
          (write-string segment stream)
          (format stream parameter-format (second segment))))))

(defun template-string (template)
  "The canonical text of TEMPLATE as a fresh string, equal (STRING=) to the
text it was parsed from. Signals a TYPE-ERROR for anything but a
ROUTE-TEMPLATE."
  (check-type template route-template)
  (%template-text template "{~A}"))

(defun template-segments (template)
  "A fresh list of the segments of TEMPLATE from the left: a literal is a
fresh string, and a parameter is a fresh list (:PARAMETER name) with the
name a fresh string. Signals a TYPE-ERROR for anything but a
ROUTE-TEMPLATE."
  (check-type template route-template)
  (%copy-segments (route-template-%segments template)))

(defun template-parameter-names (template)
  "A fresh list of the parameter names of TEMPLATE, fresh strings, from the
left; the empty list when it has none. Signals a TYPE-ERROR for anything
but a ROUTE-TEMPLATE."
  (check-type template route-template)
  (mapcar (lambda (segment) (copy-seq (second segment)))
          (remove-if #'stringp (route-template-%segments template))))

(defun template-structural-key (template)
  "The text of TEMPLATE with every parameter's name erased, as a fresh
string: \"/bookmarks/{}\" for \"/bookmarks/{bookmark_id}\". Two templates
are structurally ambiguous (ADR 0003, \"Route composition and collision
detection\") exactly when their keys are STRING=. A literal segment never
gives the same key as a parameter. Signals a TYPE-ERROR for anything but a
ROUTE-TEMPLATE."
  (check-type template route-template)
  (%template-text template "{}"))
