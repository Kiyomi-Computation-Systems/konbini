(in-package #:konbini.lib.http)

;;;; The composed route table and its lookup (ADR 0003, "Route composition
;;;; and collision detection", "Trailing slashes", "Method errors and
;;;; unknown paths"; ADR 0008, "Route manifest and coverage gate").
;;;;
;;;; Paths are matched by Ningle (decision 9 of the Phase 2 plan). Ningle is
;;;; given a request environment with no body in it: handed a body, it reads
;;;; and buffers all of it before it routes, even for a path that does not
;;;; exist (tests/ningle-tests.lisp shows both). It answers 404 for a known
;;;; path and another method, so the method is looked up here, in the table.

(defstruct (route (:constructor %make-route (%method %path-template %capability %operation))
                  (:copier nil)
                  (:predicate route?)
                  (:conc-name %route-))
  "One composed route: the descriptor of ADR 0008. Immutable. Made only by
COMPOSE-ROUTE-TABLE."
  (%method nil :read-only t)
  (%path-template "" :type string :read-only t)
  (%capability nil :read-only t)
  (%operation nil :read-only t))

(defstruct (route-table (:constructor %make-route-table (%routes %matcher))
                        (:copier nil)
                        (:predicate route-table?))
  "The composed route table of an application. Immutable for the life of
the process. Made only by COMPOSE-ROUTE-TABLE. %MATCHER is the Ningle
application that matches paths; it is built once and never changed."
  (%routes '() :type list :read-only t)
  (%matcher nil :read-only t))

(defstruct (group (:constructor %make-group (%segments %keys %names %routes))
                  (:copier nil)
                  (:predicate nil)
                  (:conc-name %group-))
  "The routes whose composed templates have one structure (the same
templates but for the parameters' names, which are then the same: ADR 0003
refuses two templates of one structure that are not STRING=). The path is
matched against the structure; the method then picks the route. %SEGMENTS are
the composed segments from the left (a string, or (:PARAMETER name)); %KEYS
the keyword Ningle hands each parameter's value under, in the same order;
%NAMES the parameters' names, in the same order."
  (%segments '() :type list :read-only t)
  (%keys '() :type list :read-only t)
  (%names '() :type list :read-only t)
  (%routes '() :type list :read-only t))

(defstruct (candidate (:constructor %make-candidate (%route %segments %structure))
                      (:copier nil)
                      (:predicate nil)
                      (:conc-name %candidate-))
  "An operation on its way into the table: its route, its composed segments
and its composed structural key."
  (%route nil :read-only t)
  (%segments '() :type list :read-only t)
  (%structure "" :type string :read-only t))

(defvar *match* nil
  "Bound around each call into Ningle by %MATCH-WITH. The handler of a route
puts (GROUP . PARAMETERS) here, so that threads never meet.")

(defun %manifest-entries? (value)
  "True when VALUE is a proper list of conses of a keyword and a
ROUTE-MANIFEST."
  (and (%proper-list? value)
       (every (lambda (entry)
                (and (consp entry)
                     (keywordp (car entry))
                     (route-manifest? (cdr entry))))
              value)))

(deftype manifest-entries ()
  "A proper list of conses (CAPABILITY . ROUTE-MANIFEST): what
COMPOSE-ROUTE-TABLE takes."
  '(satisfies %manifest-entries?))

;;; Composition

(defun %check-manifests (manifests)
  "Signal a TYPE-ERROR unless MANIFESTS is a MANIFEST-ENTRIES."
  (unless (typep manifests 'manifest-entries)
    (%type-error! manifests 'manifest-entries)))

(defun %buckets (items key-function test)
  "A fresh hash table of TEST from each KEY-FUNCTION value to the list of the
ITEMS that have it, the last item first."
  (let ((buckets (make-hash-table :test test)))
    (mapc (lambda (item)
            (push item (gethash (funcall key-function item) buckets '())))
          items)
    buckets))

(defun %repeated (items key-function test)
  "The members of ITEMS whose KEY-FUNCTION value is shared with another
member, as a fresh list. TEST is EQ or EQUAL."
  (alexandria:mappend (lambda (members)
                        (and (rest members) (copy-list members)))
                      (alexandria:hash-table-values (%buckets items key-function test))))

(defun %sorted-capabilities (capabilities)
  "The keywords of the fresh list CAPABILITIES, each once, sorted by name."
  (sort (remove-duplicates capabilities :test #'eq) #'string<))

(defun %check-capabilities (mounts manifests)
  "Signal the first COMPOSITION-INVALID about the capabilities of MANIFESTS:
a capability twice, then one with no mount."
  (let ((twice (%sorted-capabilities (mapcar #'car (%repeated manifests #'car 'eq)))))
    (when twice
      (error 'composition-invalid :reason :duplicate-capability :operations '()
                                  :capabilities twice)))
  (let ((unmounted (%sorted-capabilities
                    (remove-if (lambda (capability) (mount-of mounts capability))
                               (mapcar #'car manifests)))))
    (when unmounted
      (error 'composition-invalid :reason :unmounted-capability :operations '()
                                  :capabilities unmounted))))

(defun %composed-segments (mount template)
  "The segments of MOUNT followed by those of TEMPLATE, from the left."
  (append (%split-segments mount) (template-segments template)))

(defun %candidate-of (mounts capability operation)
  "The candidate of OPERATION in the manifest of CAPABILITY."
  (let* ((mount (mount-of mounts capability))
         (template (operation-template operation)))
    (%make-candidate
     (%make-route (operation-method operation)
                  (concatenate 'string mount (template-string template))
                  capability
                  operation)
     (%composed-segments mount template)
     (concatenate 'string mount (template-structural-key template)))))

(defun %candidates (mounts manifests administration)
  "The candidates of every operation of MANIFESTS, after every refusal of
COMPOSE-ROUTE-TABLE has been looked for in its order."
  (%check-capabilities mounts manifests)
  (let ((candidates
          (alexandria:mappend
           (lambda (entry)
             (mapcar (lambda (operation) (%candidate-of mounts (car entry) operation))
                     (manifest-operations (cdr entry))))
           manifests)))
    (%check-operations candidates administration)
    candidates))

(defun %route-id (route)
  (operation-id (%route-%operation route)))

(defun %candidate-id (candidate)
  (%route-id (%candidate-%route candidate)))

(defun %candidate-template (candidate)
  (%route-%path-template (%candidate-%route candidate)))

(defun %capability-prefix (capability)
  "The identifier prefix of CAPABILITY: its name in lowercase and a dot."
  (concatenate 'string (string-downcase (symbol-name capability)) "."))

(defun %outside-ids (candidates administration)
  "The identifiers of the operations whose identifier does not begin with
their capability's prefix."
  (declare (ignore administration))
  (mapcar #'%route-id
          (remove-if (lambda (route)
                       (let ((prefix (%capability-prefix (%route-%capability route)))
                             (id (%route-id route)))
                         (and (>= (length id) (length prefix))
                              (string= prefix id :end2 (length prefix)))))
                     (mapcar #'%candidate-%route candidates))))

(defun %repeated-ids (candidates key-function test)
  "The identifiers of the operations that share their KEY-FUNCTION value
with another operation."
  (mapcar #'%route-id
          (%repeated (mapcar #'%candidate-%route candidates) key-function test)))

(defun %duplicate-id-ids (candidates administration)
  (declare (ignore administration))
  (%repeated-ids candidates #'%route-id 'equal))

(defun %duplicate-route-ids (candidates administration)
  (declare (ignore administration))
  (%repeated-ids candidates
                 (lambda (route)
                   (cons (%route-%method route) (%route-%path-template route)))
                 'equal))

(defun %structure-buckets (candidates)
  "The lists of CANDIDATES that have one composed structure, as a fresh list."
  (alexandria:hash-table-values (%buckets candidates #'%candidate-%structure 'equal)))

(defun %ambiguous-ids (candidates administration)
  "The identifiers of the operations on composed templates that have the
structure of another that is not STRING= to them (ADR 0003), whatever the
methods."
  (declare (ignore administration))
  (mapcar #'%candidate-id
          (alexandria:mappend
           (lambda (members)
             (let ((template (%candidate-template (first members))))
               (and (some (lambda (member) (string/= template (%candidate-template member)))
                          (rest members))
                    (copy-list members))))
           (%structure-buckets candidates))))

(defun %crossing? (left right)
  "True when the composed segment lists LEFT and RIGHT have the same length,
some path matches both, and each has a literal where the other has a
parameter."
  (labels ((walk (left right left-literal? right-literal?)
             (cond ((and (endp left) (endp right)) (and left-literal? right-literal?))
                   ((or (endp left) (endp right)) nil)
                   (t (let ((a (first left))
                            (b (first right)))
                        (cond ((and (stringp a) (stringp b))
                               (and (string= a b)
                                    (walk (rest left) (rest right) left-literal? right-literal?)))
                              ((stringp a) (walk (rest left) (rest right) t right-literal?))
                              ((stringp b) (walk (rest left) (rest right) left-literal? t))
                              (t (walk (rest left) (rest right) left-literal? right-literal?))))))))
    (walk left right nil nil)))

(defun %crossing-ids (candidates administration)
  "The identifiers of the operations on a composed template that crosses
another (see COMPOSE-ROUTE-TABLE). Each structure holds one template by now,
so its candidates are compared with those of the structures after it."
  (declare (ignore administration))
  (labels ((ids (members) (mapcar #'%candidate-id members))
           (walk (remaining found)
             (if (endp remaining)
                 found
                 (let ((head (first remaining)))
                   (walk (rest remaining)
                         (reduce (lambda (found other)
                                   (if (%crossing? (%candidate-%segments (first head))
                                                   (%candidate-%segments (first other)))
                                       (append (ids head) (ids other) found)
                                       found))
                                 (rest remaining)
                                 :initial-value found))))))
    (walk (%structure-buckets candidates) '())))

(defun %policy-data (operation)
  "The policy of OPERATION as data that EQUAL compares."
  (let ((policy (operation-policy operation)))
    (if (policy? policy) (policy-form policy) policy)))

(defun %head-ids (candidates administration)
  "The identifiers of the HEAD operations with no GET operation of the same
composed template, kind, policy, authentication, principal, rules for a token and
validator."
  (declare (ignore administration))
  (let* ((routes (mapcar #'%candidate-%route candidates))
         (gets (make-hash-table :test 'equal)))
    (mapc (lambda (route)
            (when (eq :get (%route-%method route))
              (setf (gethash (%route-%path-template route) gets) route)))
          routes)
    (mapcar #'%route-id
            (remove-if-not
             (lambda (route)
               (and (eq :head (%route-%method route))
                    (let ((get (gethash (%route-%path-template route) gets)))
                      (not (and get
                                (eq (operation-kind (%route-%operation route))
                                    (operation-kind (%route-%operation get)))
                                (equal (%policy-data (%route-%operation route))
                                       (%policy-data (%route-%operation get)))
                                (eq (operation-principal (%route-%operation route))
                                    (operation-principal (%route-%operation get)))
                                (equal (operation-token-rules (%route-%operation route))
                                       (operation-token-rules (%route-%operation get)))
                                (eq (operation-authentication (%route-%operation route))
                                    (operation-authentication (%route-%operation get)))
                                (eq (operation-validator (%route-%operation route))
                                    (operation-validator (%route-%operation get))))))))
             routes))))

(defun %administration-outside-ids (candidates administration)
  (mapcar #'%route-id
          (remove-if-not
           (lambda (route)
             (and (eq :administration (operation-kind (%route-%operation route)))
                  (not (eq administration (%route-%capability route)))))
           (mapcar #'%candidate-%route candidates))))

(defun %normal-under-administration-ids (candidates administration)
  "The identifiers of the :NORMAL operations in the manifest of ADMINISTRATION."
  (mapcar #'%route-id
          (remove-if-not
           (lambda (route)
             (and (eq administration (%route-%capability route))
                  (eq :normal (operation-kind (%route-%operation route)))))
           (mapcar #'%candidate-%route candidates))))

(defun %idempotency-key-ids (candidates administration)
  "The identifiers of the operations that declare an idempotency key
:ACCEPTED."
  (declare (ignore administration))
  (mapcar #'%route-id
          (remove-if-not
           (lambda (route)
             (eq :accepted (operation-idempotency-key (%route-%operation route))))
           (mapcar #'%candidate-%route candidates))))

(defun %check-operations (candidates administration)
  "Signal a COMPOSITION-INVALID with the first of the operation faults, in
the documented order, and every operation that has it."
  (labels ((walk (checks)
             (unless (endp checks)
               (let ((ids (funcall (cdr (first checks)) candidates administration)))
                 (if ids
                     (error 'composition-invalid
                            :reason (car (first checks))
                            :operations (sort (remove-duplicates ids :test #'string=) #'string<))
                     (walk (rest checks)))))))
    (walk (list (cons :operation-outside-capability #'%outside-ids)
                (cons :duplicate-operation-id #'%duplicate-id-ids)
                (cons :duplicate-route #'%duplicate-route-ids)
                (cons :ambiguous-templates #'%ambiguous-ids)
                (cons :crossing-templates #'%crossing-ids)
                (cons :head-inconsistent #'%head-ids)
                (cons :administration-outside-admin #'%administration-outside-ids)
                (cons :normal-under-administration #'%normal-under-administration-ids)
                (cons :idempotency-key-unavailable #'%idempotency-key-ids)))))

(defun %method-index (method)
  (position method +route-methods+))

(defun %route< (left right)
  "True when LEFT comes before RIGHT in ROUTE-TABLE-ROUTES."
  (let ((left-template (%route-%path-template left))
        (right-template (%route-%path-template right)))
    (if (string= left-template right-template)
        (< (%method-index (%route-%method left)) (%method-index (%route-%method right)))
        (and (string< left-template right-template) t))))

(defun %sorted-routes (candidates)
  (sort (mapcar #'%candidate-%route candidates) #'%route<))

;;; Matching

(defun %segment< (left right)
  "True when the segment LEFT is before RIGHT: a literal before a parameter,
literals by STRING<."
  (cond ((and (stringp left) (stringp right)) (and (string< left right) t))
        ((stringp left) t)
        (t nil)))

(defun %segments< (left right)
  "True when the segment list LEFT is before RIGHT: at the first segment
where they differ, the literal comes first; a shorter list before a longer
one it begins."
  (labels ((walk (left right)
             (cond ((endp left) (not (endp right)))
                   ((endp right) nil)
                   ((%segment< (first left) (first right)) t)
                   ((%segment< (first right) (first left)) nil)
                   (t (walk (rest left) (rest right))))))
    (walk left right)))

(defun %parameter-key (index)
  "The keyword Ningle hands the value of the parameter INDEX under: P0, P1."
  (intern (format nil "P~D" index) :keyword))

(defun %parameter-keys (segments)
  "The keywords Ningle hands the values of SEGMENTS' parameters under: P0,
P1, and so on, from the left."
  (mapcar #'%parameter-key (alexandria:iota (count-if-not #'stringp segments))))

(defun %ningle-pattern (segments)
  "The Ningle path pattern of SEGMENTS: parameters as :P0, :P1 ..."
  (labels ((walk (remaining index parts)
             (cond ((endp remaining) (format nil "~{/~A~}" (nreverse parts)))
                   ((stringp (first remaining))
                    (walk (rest remaining) index (cons (first remaining) parts)))
                   (t (walk (rest remaining) (1+ index)
                            (cons (format nil ":P~D" index) parts))))))
    (walk segments 0 '())))

(defun %make-groups (candidates)
  "The groups of CANDIDATES, one for each composed structure, in the order
Ningle must try them: at the first segment where two differ, the one with
the literal first."
  (sort (mapcar (lambda (members)
                  (let ((segments (%candidate-%segments (first members))))
                    (%make-group segments
                                 (%parameter-keys segments)
                                 (mapcar #'second (remove-if #'stringp segments))
                                 (mapcar #'%candidate-%route members))))
                (%structure-buckets candidates))
        #'%segments< :key #'%group-%segments))

(defun %make-matcher (groups)
  "A Ningle application with one route for each of GROUPS, in order, for
every method. Its handler leaves the group and the parameters in *MATCH*.
Built under the standard reader settings: Myway reads each parameter's name
with the reader, and a table made while the reader folds case differently
would be given other keys than %PARAMETER-KEYS makes."
  (with-standard-io-syntax
    (let ((application (make-instance 'ningle:app)))
      (mapc (lambda (group)
              (setf (ningle:route application (%ningle-pattern (%group-%segments group))
                                  :method :any)
                    (lambda (parameters)
                      (setf *match* (cons group parameters))
                      "")))
            groups)
      application)))

(defun %environment (path)
  "A request environment for PATH, as Clack makes one, with no body in it."
  (list :request-method :get :script-name "" :path-info path
        :request-uri path :query-string nil :server-name "localhost"
        :server-port 8080 :server-protocol :http/1.1 :url-scheme "http"
        :content-type nil :content-length nil
        :headers (make-hash-table :test 'equal)))

(defun %rebuild (segments values)
  "The path that SEGMENTS spell with VALUES put in for the parameters, or NIL
when a value is not a string."
  (labels ((walk (segments values parts)
             (cond ((endp segments) (format nil "~{/~A~}" (nreverse parts)))
                   ((stringp (first segments))
                    (walk (rest segments) values (cons (first segments) parts)))
                   ((stringp (first values))
                    (walk (rest segments) (rest values) (cons (first values) parts)))
                   (t nil))))
    (walk segments values '())))

(defun %match-with (matcher path)
  "Two values: the group that Ningle's MATCHER finds for PATH when PATH
spells it exactly, and the values of its parameters in order; or NIL. The
check that PATH is spelt exactly is a guard that should not fire: %FINDABLE?
has already kept out what Ningle matches loosely (a newline after a literal)."
  (let ((*match* nil))
    (lack.component:call matcher (%environment path))
    (let ((match *match*))
      (when match
        (let* ((group (car match))
               (found (mapcar (lambda (key) (cdr (assoc key (cdr match))))
                              (%group-%keys group)))
               (rebuilt (%rebuild (%group-%segments group) found)))
          (when (and rebuilt (string= path rebuilt))
            (values group found)))))))

(defun %control-character? (character)
  "True when the code of CHARACTER is below 32 or is 127."
  (let ((code (char-code character)))
    (or (< code 32) (= code 127))))

(defun %findable? (path)
  "True when PATH can be the path of a route: it begins with a slash, holds
no control character and has no segment that is \".\" or \"..\"."
  (and (plusp (length path))
       (char= #\/ (char path 0))
       (notany #'%control-character? path)
       (notany #'%dot-segment? (%split-segments path))))

(defun %match (table path)
  "Two values: the group of TABLE that PATH matches exactly, and the values
of its parameters in order; or NIL."
  (if (%findable? path)
      (%match-with (route-table-%matcher table) path)
      nil))

(defun compose-route-table (mounts manifests &key (administration :admin))
  "The ROUTE-TABLE of MOUNTS, a MOUNT-MAP, and MANIFESTS, a proper list of
conses (CAPABILITY . ROUTE-MANIFEST). Each operation's composed path
template is its capability's mount followed by its template:
\"/api/v1/archives\" and \"/bookmarks/{bookmark_id}\" give
\"/api/v1/archives/bookmarks/{bookmark_id}\". ADMINISTRATION is the
capability that owns the administration namespace.

A capability with a mount and no manifest contributes no route. Signals a
TYPE-ERROR when MOUNTS is not a MOUNT-MAP, MANIFESTS is not a proper list of
conses of a keyword and a ROUTE-MANIFEST, or ADMINISTRATION is not a
keyword. Signals a COMPOSITION-INVALID with the first of these reasons,
looked for in this order. OPERATIONS then holds the identifier of every
operation that has that fault, each once, in ascending order:

  :DUPLICATE-CAPABILITY   two manifests for one capability. No operations;
                          COMPOSITION-INVALID-CAPABILITIES holds each
                          capability that has two, sorted by name.
  :UNMOUNTED-CAPABILITY   a manifest whose capability has no mount in
                          MOUNTS. No operations;
                          COMPOSITION-INVALID-CAPABILITIES holds each such
                          capability, sorted by name.
  :OPERATION-OUTSIDE-CAPABILITY  an operation whose identifier does not
                          begin with its capability's name in lowercase and
                          a dot (ADR 0008): \"reader.listFeeds\" in the
                          manifest of :ARCHIVES.
  :DUPLICATE-OPERATION-ID two operations with one identifier, in one
                          manifest or in two.
  :DUPLICATE-ROUTE        two operations with one method and one composed
                          path template (STRING=).
  :AMBIGUOUS-TEMPLATES    two operations, whatever their methods, whose
                          composed templates differ only in parameter
                          names (they are not STRING= and have one
                          structure): \"/items/{item_id}\" and
                          \"/items/{id}\", even as a GET and a POST (ADR
                          0003). The operations of one structure thus
                          share their parameter names.
  :CROSSING-TEMPLATES     two operations, whatever their methods, whose
                          composed templates have as many segments, can
                          match one path (at every position they have
                          equal literals, or at least one has a
                          parameter), and each has a literal at some
                          position where the other has a parameter:
                          \"/a/{x}/c\" and \"/a/b/{y}\", which both match
                          \"/a/b/c\". OPERATIONS holds every operation on a
                          crossing template, each once.
  :HEAD-INCONSISTENT      an operation of method :HEAD for which there is
                          no operation of method :GET with the same
                          composed path template (STRING=), or whose kind,
                          policy, :AUTHENTICATION, :PRINCIPAL or :VALIDATOR
                          declaration differs from that GET operation's. The HEAD
                          operation is the one reported.
  :ADMINISTRATION-OUTSIDE-ADMIN  an operation of kind :ADMINISTRATION in the
                          manifest of a capability other than
                          ADMINISTRATION.
  :NORMAL-UNDER-ADMINISTRATION   an operation of kind :NORMAL in the
                          manifest of ADMINISTRATION (kinds :ADMINISTRATION
                          and :NON-JSON compose there).
  :IDEMPOTENCY-KEY-UNAVAILABLE  an operation that declares
                          :IDEMPOTENCY-KEY :ACCEPTED in its :REQUEST: the
                          idempotency library does not exist before
                          Phase 3.

A literal segment and a parameter at one position are not a fault:
\"/sessions/current\" beside \"/sessions/{session_id}\" composes, as does
\"/a/{x}/c\" beside \"/a/b/d\" (no path matches both). Of any two templates
that match one path, one then has literals wherever the other has and
more. A route
outside its provider's mount cannot be made: a template is mount-relative
and the mount is prefixed here. The table does not depend on the order of
MANIFESTS or of the operations in a manifest: two orders give tables whose
ROUTE-TABLE-ROUTES are equal by their readers (ROUTE-METHOD,
ROUTE-PATH-TEMPLATE, ROUTE-CAPABILITY and the OPERATION-ID of
ROUTE-OPERATION, route for route) and whose FIND-ROUTE answers are equal
by the same readers for every request. No handler factory is called."
  (check-type mounts mount-map)
  (check-type administration keyword)
  (%check-manifests manifests)
  (let ((candidates (%candidates mounts manifests administration)))
    (%make-route-table (%sorted-routes candidates)
                       (%make-matcher (%make-groups candidates)))))

(defun route-table-routes (table)
  "A fresh list of the routes of TABLE, one for each declared operation, in
ascending order of composed path template (STRING<) and then of method in
the order of +ROUTE-METHODS+. A HEAD that is only derived from a GET is not
in the list. Signals a TYPE-ERROR for anything but a ROUTE-TABLE."
  (check-type table route-table)
  (copy-list (route-table-%routes table)))

(defun route-method (route)
  "The method of ROUTE, one of +ROUTE-METHODS+. This and the three readers
after it signal a TYPE-ERROR for anything but a ROUTE."
  (check-type route route)
  (%route-%method route))

(defun route-path-template (route)
  "The composed, canonical path template of ROUTE as a fresh string:
\"/api/v1/archives/bookmarks/{bookmark_id}\"."
  (check-type route route)
  (copy-seq (%route-%path-template route)))

(defun route-capability (route)
  "The capability of ROUTE, a keyword. Never a service's or a provider's
name."
  (check-type route route)
  (%route-%capability route))

(defun route-operation (route)
  "The OPERATION of ROUTE, with its identifier, kind, policy, contract and
handler factory."
  (check-type route route)
  (%route-%operation route))

(defun %group-route (group method)
  "The route of GROUP for METHOD: its own, or for HEAD the GET's."
  (let ((routes (%group-%routes group)))
    (or (find method routes :key #'%route-%method)
        (and (eq :head method)
             (find :get routes :key #'%route-%method)))))

(defun %parameters (group values)
  "The parameters of GROUP, fresh conses of fresh strings, with VALUES."
  (mapcar (lambda (name value) (cons (copy-seq name) (copy-seq value)))
          (%group-%names group)
          values))

(defun find-route (table method path)
  "What TABLE answers for a request of METHOD, a keyword, to PATH, a string
that holds the request's path and nothing else: no query, and decoded
already by the caller. Three values:

  :FOUND, the ROUTE, and the parameters: a fresh list of fresh conses
      (NAME . VALUE) of fresh strings, in the template's order from the
      left; the empty list when the template has none.
  :METHOD-NOT-ALLOWED, the Allow set, and NIL: PATH matches a composed
      template and no operation there has METHOD. The Allow set is a fresh
      list of every method that would be :FOUND for PATH, in the order of
      +ROUTE-METHODS+. It is never empty.
  :NOT-FOUND, NIL and NIL: PATH matches no composed template.

HEAD is derived (ADR 0003: \"HEAD has the GET status and headers without a
body\"): for a template with a :GET operation and no :HEAD operation, a
:HEAD request is :FOUND with the GET route, whose ROUTE-METHOD is :GET, and
:HEAD is in the Allow set whenever :GET is. OPTIONS is not derived and is
never in the Allow set: it is the application's.

Matching is exact and case-sensitive, on whole segments, with nothing
normalized: a trailing slash, an empty segment, another case and a dot
segment are each :NOT-FOUND, and so is a path under a mount with no
operations. A parameter matches one segment of one or more characters, of
any characters but the slash and the question mark (Ningle's matcher ends a
parameter at either; a path that holds a question mark after decoding
matches no parameter); its value is that segment unchanged. A path that has
a segment \".\" or \"..\", or holds any character whose code is below 32 or
is 127, is :NOT-FOUND, whatever the table: no parameter takes such a segment
or such a character. A match is exact to the last character: a path with
anything after what the template spells is :NOT-FOUND.

Where a path matches more than one template, the template with the literal
wins (ADR 0003). COMPOSE-ROUTE-TABLE refuses a table in which two templates
that match one path do not have this shape (:AMBIGUOUS-TEMPLATES,
:CROSSING-TEMPLATES): of any two templates that match one path, one has
literals wherever the other does and more, and that one is taken. So the
answer is never a matter of the order of templates. So \"/sessions/current\" goes to
\"/sessions/current\" and never to \"/sessions/{session_id}\", for every
method: when \"/sessions/current\" has only :GET, a :DELETE to it is
:METHOD-NOT-ALLOWED and does not reach a :DELETE of
\"/sessions/{session_id}\".

The ROUTE of :FOUND is the very route that ROUTE-TABLE-ROUTES of the same
table holds (EQ), the GET route for a derived HEAD included.

Signals a TYPE-ERROR when TABLE is not a ROUTE-TABLE, METHOD is not a
keyword or PATH is not a string. A method that is no HTTP method at all is
:METHOD-NOT-ALLOWED or :NOT-FOUND like any other. It signals no other
condition, whatever PATH holds, reads no body, and may be called from many
threads at once."
  (check-type table route-table)
  (check-type method keyword)
  (check-type path string)
  (multiple-value-bind (group found) (%match table path)
    (if (null group)
        (values :not-found nil nil)
        (let ((route (%group-route group method)))
          (if route
              (values :found route (%parameters group found))
              (values :method-not-allowed
                      (mapcan (lambda (candidate)
                                (when (%group-route group candidate)
                                  (list candidate)))
                              +route-methods+)
                      nil))))))
