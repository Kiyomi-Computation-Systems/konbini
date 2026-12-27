(in-package #:konbini.lib.openapi)

;;;; What the evaluator asks of a string: the formats of ADR 0003 and the
;;;; regular expressions of the `pattern` and `patternProperties` keywords.
;;;; Every function here is pure and keeps no state between calls.

(defparameter *checked-formats* '("uuid" "date-time" "date")
  "The formats that are checked, each to ADR 0003's rule (owner's decision,
2026-12-27). They are allowed under both profiles.")

(defparameter *noted-formats* '("uri-reference" "email" "media-range")
  "The formats of the official schema. They are notes: any string holds. They
are allowed under the :OFFICIAL profile only.")

(defun format-allowed? (name profile)
  "True when a schema read under PROFILE, one of +SCHEMA-PROFILES+, may name
the format NAME, a string: under :FRAGMENT a member of *CHECKED-FORMATS*,
under :OFFICIAL a member of that or of *NOTED-FORMATS*."
  (let ((checked? (and (member name *checked-formats* :test #'string=) t)))
    (ecase profile
      (:fragment checked?)
      (:official (or checked?
                     (and (member name *noted-formats* :test #'string=) t))))))

(defun %wire-date-time? (text)
  "True when TEXT is the wire's spelling of an instant."
  (handler-case (string= text (format-wire-timestamp (parse-wire-timestamp text)))
    (wire-timestamp-malformed () nil)))

(defun %wire-date? (text)
  "True when TEXT is a date of the years 0001 to 9999. The calendar is the
wire's: TEXT is a date when its midnight is a wire timestamp."
  ;; Only ten characters can make the wire's twenty-four, so a text that
  ;; passes the first test has a year to look at.
  (and (%wire-date-time? (concatenate 'string text "T00:00:00.000Z"))
       (string/= "0000" text :end2 4)))

(defun format-holds? (name text)
  "True when the string TEXT holds to the format NAME, a string that
FORMAT-ALLOWED? accepts under some profile.

  uuid       a UUIDv7 in lower case, as KONBINI.LIB.UUIDV7:UUIDV7? judges.
  date-time  the one form the wire writes (ADR 0003, \"Timestamps\"): TEXT is
             what FORMAT-WIRE-TIMESTAMP writes for the instant
             PARSE-WIRE-TIMESTAMP reads from it, so exactly three fractional
             digits and Z. A timestamp PARSE-WIRE-TIMESTAMP refuses does not
             hold; neither does one it accepts in another spelling.
  date       YYYY-MM-DD, ten characters, ASCII digits, a day that exists in
             the proleptic Gregorian calendar, year 0001 to 9999.
  a noted format   always true.

The evaluator calls this for strings only: a value that is no string holds
to every format, by JSON Schema's rule, and that is the caller's to say."
  (cond ((string= name "uuid") (uuidv7? text))
        ((string= name "date-time") (%wire-date-time? text))
        ((string= name "date") (%wire-date? text))
        ((member name *noted-formats* :test #'string=) t)
        (t (error 'type-error
                  :datum name
                  :expected-type (cons 'member (append *checked-formats*
                                                       *noted-formats*))))))

;;; The patterns. PATTERN is read here, by ECMA-262's grammar for the
;;; supported subset, into a cl-ppcre parse tree. cl-ppcre never sees the
;;; text, so none of Perl's readings of it can apply. Characters are code
;;; points.
;;;
;;; cl-ppcre keeps the state of a count, and of a repetition whose body can
;;; match the empty string, in one place per expression, and does not restore
;;; it when an outer repetition enters the inner one again: nested counts then
;;; answer wrongly, and some expressions never stop. So the tree uses only the
;;; two repetitions that keep no state, x? and x* over a body that always
;;; takes a character: a finite count is written out as copies of its body,
;;; and the body of a * is narrowed to its matches that are not empty. Only
;;; whether there is a match is asked, so neither rewrite changes an answer,
;;; and a lazy count is the same as a greedy one.

(defconstant +%maximum-tree-size+ 10000
  "The largest parse tree, in nodes, that one group or count of a pattern may
come to once its counts are written out.")

(defconstant +%maximum-group-depth+ 100
  "How many groups of a pattern may stand one inside another. Reading a group
recurses, here and in cl-ppcre.")

(defparameter *%any-but-line-terminator*
  (list :inverted-char-class #\Newline #\Return (code-char #x2028) (code-char #x2029))
  "ECMA-262's `.`. Never modified.")

(defparameter *%any-character*
  (list :alternation #\Newline (list :inverted-char-class #\Newline))
  "ECMA-262's `[^]`. Never modified.")

(defparameter *%no-character* (list :negative-lookahead :void)
  "ECMA-262's `[]`, which matches nothing. Never modified.")

(defparameter *%digit* (list :range #\0 #\9)
  "`\\d` as a member of a class. Never modified.")

;;; A piece is a part of an expression, as three cl-ppcre trees: TREE matches
;;; what the part matches; EMPTY is the assertion under which it matches the
;;; empty string, and NIL when it never does; TAKING matches its matches that
;;; are not empty, and is NIL when it has none. SIZE counts the nodes of TREE
;;; and TAKING-SIZE those of TAKING, which is in the answer only where an
;;; outer repetition uses it.

(defstruct (%piece (:constructor %make-piece
                       (tree empty taking size &optional (taking-size size)))
                   (:copier nil))
  (tree :void :read-only t)
  (empty nil :read-only t)
  (taking nil :read-only t)
  (size 1 :read-only t :type (integer 1))
  (taking-size 1 :read-only t :type (integer 0)))

(defun %atom-piece (tree &optional (size 1))
  "The piece of TREE, which matches one character or nothing at all, and
comes to SIZE nodes."
  (%make-piece tree nil tree size))

(defun %assertion-piece (tree)
  "The piece of TREE, an anchor or :VOID, which takes no character."
  (%make-piece tree tree nil 1))

(defun %either (trees)
  "The tree that matches what one of TREES does; NIL for no tree."
  (cond ((endp trees) nil)
        ((endp (rest trees)) (first trees))
        (t (cons :alternation trees))))

(defun %in-turn (trees)
  "The tree that matches TREES one after another."
  (let ((trees (remove :void trees)))
    (cond ((endp trees) :void)
          ((endp (rest trees)) (first trees))
          (t (cons :sequence trees)))))

(defun %total-size (pieces)
  "The nodes of PIECES and of the one that joins them."
  (reduce #'+ pieces :key #'%piece-size :initial-value 1))

(defun %sequence-taking (pieces)
  "What the sequence of PIECES, each of which can match the empty string,
takes when it takes something: for some I, the pieces before the Ith match
empty, the Ith takes a character and the rest match as they will. Two values:
the tree, or NIL, and its size. It stops short once the size passes the
limit, and a tree cut short that way never reaches the answer."
  (nlet next ((pieces pieces) (before '()) (branches '()) (size 0))
    (if (or (endp pieces) (> size +%maximum-tree-size+))
        (values (%either (reverse branches)) size)
        (let* ((piece (first pieces))
               (taking (%piece-taking piece)))
          (next (rest pieces)
                (cons (%piece-empty piece) before)
                (if taking
                    (cons (%in-turn (append (reverse before)
                                            (cons taking
                                                  (mapcar #'%piece-tree (rest pieces)))))
                          branches)
                    branches)
                (if taking
                    (+ size (%total-size (rest pieces)) (%piece-taking-size piece))
                    size))))))

(defun %sequence-piece (pieces)
  "The piece of PIECES one after another."
  (cond ((endp pieces) (%assertion-piece :void))
        ((endp (rest pieces)) (first pieces))
        (t (let ((tree (%in-turn (mapcar #'%piece-tree pieces)))
                 (size (%total-size pieces)))
             (if (every #'%piece-empty pieces)
                 (multiple-value-bind (taking taking-size) (%sequence-taking pieces)
                   (%make-piece tree
                                (%in-turn (mapcar #'%piece-empty pieces))
                                taking size taking-size))
                 (%make-piece tree nil tree size))))))

(defun %alternation-piece (pieces)
  "The piece of one of PIECES, of which there is at least one."
  (if (endp (rest pieces))
      (first pieces)
      (let ((empties (remove nil (mapcar #'%piece-empty pieces))))
        (%make-piece (cons :alternation (mapcar #'%piece-tree pieces))
                     (if (member :void empties) :void (%either empties))
                     (%either (remove nil (mapcar #'%piece-taking pieces)))
                     (%total-size pieces)
                     (reduce #'+ pieces :key #'%piece-taking-size :initial-value 1)))))

(defun %optional-piece (piece)
  "The piece of PIECE or nothing."
  (%make-piece (list :greedy-repetition 0 1 (%piece-tree piece))
               :void
               (%piece-taking piece)
               (1+ (%piece-size piece))
               (%piece-taking-size piece)))

(defun %star-piece (piece)
  "The piece of PIECE any number of times. A round that takes nothing adds
nothing, so only the rounds that take a character are written."
  (let ((body (%piece-taking piece)))
    (if body
        (let ((tree (list :greedy-repetition 0 nil body))
              (size (1+ (%piece-taking-size piece))))
          (%make-piece tree :void (list :sequence body tree)
                       size (+ size (%piece-taking-size piece))))
        (%assertion-piece :void))))

(defun %counted-piece (piece least most)
  "The piece of PIECE from LEAST to MOST times, or without bound when MOST is
NIL; NIL when writing it out would pass +%MAXIMUM-TREE-SIZE+."
  (when (<= (* (%piece-size piece) (max 1 (or most least)))
            +%maximum-tree-size+)
    (let ((tail (if most
                    (nlet next ((rounds (- most least))
                                (tail (%assertion-piece :void)))
                      (if (<= rounds 0)
                          tail
                          (next (1- rounds)
                                (%optional-piece
                                 (if (eq :void (%piece-tree tail))
                                     piece
                                     (%sequence-piece (list piece tail)))))))
                    (%star-piece piece))))
      (%sequence-piece
       (append (make-list least :initial-element piece)
               (unless (eql most least) (list tail)))))))

(defun %class-tree (negated? members)
  "The parse tree of a class of MEMBERS. cl-ppcre refuses an empty class."
  (cond (members (cons (if negated? :inverted-char-class :char-class) members))
        (negated? *%any-character*)
        (t *%no-character*)))

(defun %parse-pattern (pattern)
  "The cl-ppcre parse tree of PATTERN, or NIL when PATTERN is not an
expression of the supported subset, nests its groups too deep or is too large
once its counts are written out."
  (let ((end (length pattern)))
    (block parse
      (labels
          ((refuse () (return-from parse nil))
           (peek (position)
             (and (< position end) (char pattern position)))
           (at? (position character)
             (eql (peek position) character))
           (fitting (piece)
             (if (and piece (<= (%piece-size piece) +%maximum-tree-size+))
                 piece
                 (refuse)))
           (alternation (position depth)
             (nlet next-branch ((position position) (branches '()))
               (multiple-value-bind (branch after) (branch position depth)
                 (if (at? after #\|)
                     (next-branch (1+ after) (cons branch branches))
                     (values (%alternation-piece (reverse (cons branch branches)))
                             after)))))
           (branch (position depth)
             (nlet next-term ((position position) (terms '()))
               (if (member (peek position) '(nil #\| #\)))
                   (values (fitting (%sequence-piece (reverse terms))) position)
                   (multiple-value-bind (term after) (term position depth)
                     (next-term after (cons term terms))))))
           (term (position depth)
             (case (peek position)
               ;; An assertion takes no count: what follows it is read as
               ;; the next term, and a count is no term.
               (#\^ (values (%assertion-piece :modeless-start-anchor) (1+ position)))
               (#\$ (values (%assertion-piece :modeless-end-anchor-no-newline)
                            (1+ position)))
               (t (multiple-value-bind (atom after) (atom-at position depth)
                    (quantified atom after)))))
           (one (tree position)
             (values (%atom-piece tree) position))
           (atom-at (position depth)
             (let ((character (peek position)))
               (case character
                 ((#\* #\+ #\? #\{ #\} #\]) (refuse))
                 (#\. (one *%any-but-line-terminator* (1+ position)))
                 (#\[ (class-at (1+ position)))
                 (#\( (group (1+ position) (1+ depth)))
                 (#\\ (multiple-value-bind (escaped after) (escape (1+ position))
                        (one (if (eq escaped :digit)
                                 (%class-tree nil (list *%digit*))
                                 escaped)
                             after)))
                 (t (one character (1+ position))))))
           (escape (position)
             ;; The character after a backslash: itself, or :DIGIT.
             (let ((character (peek position)))
               (cond ((null character) (refuse))
                     ((char= character #\d) (values :digit (1+ position)))
                     ((alphanumericp character) (refuse))
                     (t (values character (1+ position))))))
           (group (position depth)
             (when (> depth +%maximum-group-depth+) (refuse))
             (let ((start (cond ((not (at? position #\?)) position)
                                ((at? (1+ position) #\:) (+ position 2))
                                (t (refuse)))))
               (multiple-value-bind (piece after) (alternation start depth)
                 (unless (at? after #\)) (refuse))
                 (values (fitting piece) (1+ after)))))
           (class-at (position)
             (let ((negated? (at? position #\^)))
               (nlet next-member ((position (if negated? (1+ position) position))
                                  (members '())
                                  (size 1))
                 (case (peek position)
                   ((nil) (refuse))
                   ;; A class is its members too: cl-ppcre goes through them
                   ;; for every written-out copy.
                   (#\] (values (%atom-piece (%class-tree negated? (reverse members))
                                             size)
                                (1+ position)))
                   (t (multiple-value-bind (member after) (class-member position)
                        (next-member after (cons member members) (1+ size))))))))
           (class-atom (position)
             (if (at? position #\\)
                 (escape (1+ position))
                 (values (peek position) (1+ position))))
           (class-member (position)
             (multiple-value-bind (low after) (class-atom position)
               ;; A - between two atoms makes a range; first or last in the
               ;; class it is itself.
               (if (and (at? after #\-)
                        (not (member (peek (1+ after)) '(nil #\]))))
                   (multiple-value-bind (high past) (class-atom (1+ after))
                     (unless (and (characterp low) (characterp high) (char<= low high))
                       (refuse))
                     (values (list :range low high) past))
                   (values (if (eq low :digit) *%digit* low) after))))
           (digits (position)
             ;; The number that the ASCII digits from POSITION spell, or
             ;; NIL when none is there, and the position after them. A count
             ;; past the size limit can never be written out, so no more of
             ;; it is read.
             (nlet next-digit ((position position) (number nil))
               (let* ((character (peek position))
                      (value (and character (position character "0123456789"))))
                 (if value
                     (let ((longer (+ (* 10 (or number 0)) value)))
                       (when (> longer +%maximum-tree-size+) (refuse))
                       (next-digit (1+ position) longer))
                     (values number position)))))
           (counts (position)
             ;; The count that starts at POSITION: its least, its most or
             ;; NIL, and the position after it; NIL when no count is there.
             (case (peek position)
               (#\* (values 0 nil (1+ position)))
               (#\+ (values 1 nil (1+ position)))
               (#\? (values 0 1 (1+ position)))
               (#\{ (braces (1+ position)))
               (t (values nil nil position))))
           (braces (position)
             (multiple-value-bind (least after) (digits position)
               (unless least (refuse))
               (multiple-value-bind (most close)
                   (if (at? after #\,)
                       (digits (1+ after))
                       (values least after))
                 (unless (and (at? close #\}) (or (null most) (<= least most)))
                   (refuse))
                 (values least most (1+ close)))))
           (quantified (atom position)
             (multiple-value-bind (least most after) (counts position)
               (if (null least)
                   (values atom position)
                   ;; A second count here, the + of a possessive one
                   ;; included, is read next as a term, and is none.
                   (values (fitting (%counted-piece atom least most))
                           (if (at? after #\?) (1+ after) after))))))
        (multiple-value-bind (piece after) (alternation 0 0)
          ;; Only a ) that opened no group ends the reading early.
          (and (= after end) (%piece-tree (fitting piece))))))))

(defun compile-pattern (pattern)
  "A matcher for PATTERN, a string holding a regular expression of a
`pattern` or `patternProperties` keyword: a function of one string that
answers true when the expression matches somewhere in it (a search, not a
whole-string match, as JSON Schema says). Answers NIL, and never signals,
when PATTERN is outside the supported subset or does not compile; the
evaluator turns that into SCHEMA-INVALID with reason :BAD-PATTERN.

The expressions are ECMA-262's, compiled by cl-ppcre, whose dialect is
Perl's. Where the two differ the answer is ECMA's, and what cannot be made
so is outside the subset:

  - `$` matches at the end of the string only, never before a final
    newline: ^[a-z]+$ does not match \"abc\" followed by a newline.
  - `^` and `$` are never line anchors, and `.` does not match a newline.
  - `\\d` is [0-9] only: no digit of another script.
  - Supported: literals, `.`, classes and negated classes with ranges,
    groups `( )` and `(?: )`, alternation, the counts `* + ? {n} {n,}
    {n,m}` and their lazy forms, `^`, `$`, and a backslash before `d` or
    before a character that is not a letter or a digit.
  - Outside the subset: any other backslash escape (`\\w`, `\\s`, `\\b`,
    `\\1`, `\\p{..}`, `\\x41`, `\\n` and the like), any `(?` group but `(?:`
    (so no look-around, no inline flags, no named group), and possessive
    counts.

A backslash before a character that is not a letter or a digit stands for
that character everywhere, so \\- outside a class, \\_ and \\@ are accepted,
though ECMA's `u` mode refuses them.

Limits, past which the answer is NIL:

  - A group, a count or a class may come to at most 10,000 nodes once the
    counts are written out. A class is one node and one for each member. A
    round of x{n} costs the size of x, and a round of x{m,n} past the m-th
    two more: a{9999} compiles and a{10000} does not; a{0,3333} compiles and
    a{0,3334} does not. Stars one inside another double each time: 14 of them
    around one letter pass the limit too.
    For a bound on a length, use maxLength and minLength, not a count.
  - Groups stand at most 100 deep.

The matchers backtrack. A count over something that can match in several ways
can take exponential time on a short string: ^((b*){1,3})*$ has been
measured at over 12 seconds on ten b's and a -. A repeated group whose
matches differ in length exhausts the stack on a long one: ^(a|bc)*$ holds on
9,000 a's and fails so on 30,000. These matchers are for the project's own
documents and the strings in them, never for text of a request.

The pinned official schema's seven patterns are all inside the subset."
  (let ((tree (%parse-pattern pattern)))
    (and tree
         (handler-case
             (let ((scanner (cl-ppcre:create-scanner tree)))
               (lambda (text)
                 (and (cl-ppcre:scan scanner text) t)))
           ;; A guard: no known input reaches it, the reading above having
           ;; refused what cl-ppcre would. It stays so that a case missed
           ;; there answers NIL, as promised, and does not signal.
           (cl-ppcre:ppcre-syntax-error () nil)))))
