;;;; What the boundary reads of a request, as pure functions (ADR 0003,
;;;; "Canonical path grammar", "Query parameter names and values" and "Request
;;;; identifier"; Phase 2, WP12): the raw request target, decoded once, the
;;;; declared length and a client's own request identifier. No I/O, no clock,
;;;; no state.

(in-package #:konbini.app)

(defun %visible-ascii? (character)
  "True for the characters a raw request target may hold, U+0021 to U+007E."
  (char<= #\! character #\~))

(defun %hex-value (character)
  "The value of CHARACTER, an ASCII hexadecimal digit, or NIL."
  (cond ((char<= #\0 character #\9) (- (char-code character) (char-code #\0)))
        ((char<= #\a character #\f) (- (char-code character) (char-code #\a) -10))
        ((char<= #\A character #\F) (- (char-code character) (char-code #\A) -10))))

(defun %percent-octets (text start end plus-space? slash?)
  "The octets of TEXT from START to END with each percent escape decoded, a
fresh vector; NIL when a character is not visible ASCII, an escape is not a %
and two hexadecimal digits, or SLASH? is false and an escape spells a slash.
With PLUS-SPACE? a plus is a space."
  (let ((octets (make-array (- end start) :element-type '(unsigned-byte 8) :fill-pointer 0)))
    (nlet next ((index start))
      (if (>= index end)
          octets
          (let ((character (char text index)))
            (cond ((not (%visible-ascii? character)) nil)
                  ((char= character #\%)
                   (let ((high (and (< (+ index 2) end) (%hex-value (char text (+ index 1)))))
                         (low (and (< (+ index 2) end) (%hex-value (char text (+ index 2))))))
                     (and high low
                          (let ((octet (+ (* 16 high) low)))
                            (and (or slash? (/= octet (char-code #\/)))
                                 (progn (vector-push octet octets)
                                        (next (+ index 3))))))))
                  (t (vector-push (if (and plus-space? (char= character #\+))
                                      (char-code #\Space)
                                      (char-code character))
                                  octets)
                     (next (1+ index)))))))))

(defun %utf-8-lead (octet)
  "For the first OCTET of a UTF-8 sequence: the number of octets that follow,
the bits of OCTET that count, and the range of the second octet. NIL when no
sequence starts so (a continuation octet, C0, C1 and F5 upwards). The ranges
of the second octet refuse overlong forms, surrogates and code points past
U+10FFFF (RFC 3629)."
  (cond ((< octet #x80) (values 0 octet #x80 #xBF))
        ((<= #xC2 octet #xDF) (values 1 (logand octet #x1F) #x80 #xBF))
        ((= octet #xE0) (values 2 (logand octet #x0F) #xA0 #xBF))
        ((= octet #xED) (values 2 (logand octet #x0F) #x80 #x9F))
        ((<= #xE1 octet #xEF) (values 2 (logand octet #x0F) #x80 #xBF))
        ((= octet #xF0) (values 3 (logand octet #x07) #x90 #xBF))
        ((= octet #xF4) (values 3 (logand octet #x07) #x80 #x8F))
        ((<= #xF1 octet #xF3) (values 3 (logand octet #x07) #x80 #xBF))))

(defun %control-code? (code)
  "True for the code points of the control characters, NUL included."
  (or (< code #x20) (<= #x7F code #x9F)))

(defun %utf-8-text (octets)
  "The string OCTETS spell in UTF-8, or NIL when they are not strict UTF-8 or
spell a control character."
  (let ((end (length octets))
        (text (make-array (length octets) :element-type 'character :fill-pointer 0)))
    (labels ((tail (index left code low high)
               (cond ((zerop left)
                      (and (not (%control-code? code))
                           (progn (vector-push (code-char code) text)
                                  (head index))))
                     ((and (< index end) (<= low (aref octets index) high))
                      (tail (1+ index) (1- left)
                            (logior (ash code 6) (logand (aref octets index) #x3F))
                            #x80 #xBF))))
             (head (index)
               (if (>= index end)
                   (coerce text 'simple-string)
                   (multiple-value-bind (left code low high) (%utf-8-lead (aref octets index))
                     (and left (tail (1+ index) left code low high))))))
      (head 0))))

(defun %decode (text start end &key plus-space? (slash? t))
  "TEXT from START to END percent-decoded once, or NIL when it is refused."
  (let ((octets (%percent-octets text start end plus-space? slash?)))
    (and octets (%utf-8-text octets))))

(defun %decode-query (text start)
  "The query of TEXT from START as two values: an alist of decoded (name .
value) strings in order of appearance, and true; NIL and NIL when a name or a
value is refused. Pieces are separated by \"&\", an empty piece is skipped, a
piece is split at its first \"=\" and one without has the value \"\". A plus is a
space, as HTML forms write one."
  (let ((end (length text)))
    (nlet next ((from start) (pairs '()))
      (if (>= from end)
          (values (nreverse pairs) t)
          (let ((until (or (position #\& text :start from) end)))
            (if (= until from)
                (next (1+ until) pairs)
                (let* ((equals (position #\= text :start from :end until))
                       (name (%decode text from (or equals until) :plus-space? t))
                       (value (if equals
                                  (%decode text (1+ equals) until :plus-space? t)
                                  "")))
                  (if (and name value)
                      (next (1+ until) (acons name value pairs))
                      (values nil nil)))))))))

(defun %origin-form (target)
  "TARGET without the scheme and authority of the absolute form (RFC 9112,
3.2.2), which a server must accept."
  (let ((scheme (find-if (lambda (prefix)
                           (and (> (length target) (length prefix))
                                (string-equal prefix target :end2 (length prefix))))
                         '("http://" "https://"))))
    (if (null scheme)
        target
        (let ((from (position-if (lambda (character) (find character "/?")) target
                                 :start (length scheme))))
          (cond ((null from) "/")
                ((char= #\/ (char target from)) (subseq target from))
                (t (concatenate 'string "/" (subseq target from))))))))

(defun parse-request-target (target)
  "The path and the query of TARGET, a raw request target as the client wrote
it, each percent-decoded once: two values, the path, a string that starts with
a slash, and the query, an alist of (name . value) strings in order of
appearance (see %DECODE-QUERY). NIL and NIL when the request is malformed:

- a character that is not visible ASCII;
- a target that does not start with a slash, after the scheme and authority of
  an absolute form are taken off (so \"*\" is refused);
- a % that two hexadecimal digits do not follow;
- in the path, an encoded separator, %2F in either case;
- in the path or the query, octets that are not strict UTF-8, or a control
  character, NUL included (U+0000 to U+001F and U+007F to U+009F)."
  (check-type target string)
  (let* ((target (%origin-form target))
         (mark (position #\? target))
         (path (and (plusp (length target))
                    (char= #\/ (char target 0))
                    (%decode target 0 (or mark (length target)) :slash? nil))))
    (multiple-value-bind (query query?)
        (if mark (%decode-query target (1+ mark)) (values '() t))
      (if (and path query?)
          (values path query)
          (values nil nil)))))

(defun request-query-string (target)
  "The query of TARGET, a raw request target, as the client wrote it: what follows
the first question mark, not decoded, a fresh string; or NIL when there is none.
PARSE-REQUEST-TARGET decodes it, and what it gives cannot be turned back."
  (check-type target string)
  (let ((mark (position #\? target)))
    (and mark (subseq target (1+ mark)))))

(defun header-value (headers name)
  "The value of the header NAME, in lowercase, in HEADERS, an alist of
(lowercase-name . value): the lines of that name joined by commas, in order,
or NIL when there is none."
  (let ((values (mappend (lambda (header)
                           (and (string= name (car header)) (list (cdr header))))
                         headers)))
    (and values (format nil "~{~A~^,~}" values))))

(defun %ascii-digit? (character)
  (char<= #\0 character #\9))

(defconstant +length-digits+ 20
  "The most digits of a Content-Length the application parses: 2 to the 64th
has twenty, and parsing takes time that grows with the square of the length.")

(defun declared-length (headers)
  "The declared length of the body of a request with HEADERS: two values, the
integer or NIL when none is declared, and true. NIL and NIL when the
Content-Length is anything but 1 to 20 ASCII digits, which two lines of it
are."
  (check-type headers list)
  (let ((text (header-value headers "content-length")))
    (cond ((null text) (values nil t))
          ((and (<= 1 (length text) +length-digits+) (every #'%ascii-digit? text))
           (values (parse-integer text) t))
          (t (values nil nil)))))

(defun client-request-id? (text)
  "True when TEXT, a client's X-Request-ID, may be recorded: 1 to 64 ASCII
letters, digits, full stops, underscores and hyphens."
  (and (stringp text)
       (<= 1 (length text) 64)
       (every (lambda (character)
                (or (char<= #\a character #\z) (char<= #\A character #\Z)
                    (%ascii-digit? character) (find character "._-")))
              text)))

(defun %digits-from? (text start)
  "True when TEXT holds only ASCII digits from START on, none included."
  (every #'%ascii-digit? (subseq text start)))

(defun %ipv6-literal? (text)
  "True when TEXT has the characters of an IPv6 address and at least the two
colons every one has."
  (and (<= 2 (count #\: text))
       (every (lambda (character) (or (%hex-value character) (find character ":.")))
              text)))

(defun host-form (host)
  "What HOST, the value of a Host header or NIL, is: :BRACKETED for an IPv6
address in brackets with an optional port, :PLAIN for a name or an IPv4
address with an optional port (and for no header), :MALFORMED for anything
with a bracket or a colon that is neither."
  (check-type host (or null string))
  (let ((open (and host (position #\[ host)))
        (close (and host (position #\] host)))
        (colon (and host (position #\: host))))
    (cond ((null host) :plain)
          ((and (null open) (null close))
           (if (or (null colon) (%digits-from? host (1+ colon))) :plain :malformed))
          ((and (eql open 0) close
                (%ipv6-literal? (subseq host 1 close))
                (or (= (1+ close) (length host))
                    (and (char= #\: (char host (1+ close)))
                         (%digits-from? host (+ close 2)))))
           :bracketed)
          (t :malformed))))
