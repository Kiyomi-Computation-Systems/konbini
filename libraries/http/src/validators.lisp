(in-package #:konbini.lib.http)

;;;; Entity tags, conditional retrieval and creation (ADR 0003, "Validators"
;;;; and "Successful statuses"; RFC 9110). Pure. An answer here is a handler's
;;;; answer, (STATUS HEADERS BODY).
;;;;
;;;; IF-MATCH? compares a value with a tag and knows no resource: the operation
;;;; calls it with the stored revision's tag, inside its transaction.

(defun %tag-part? (value)
  (or (%text? value) (integerp value)))

(defun %every-tag-part? (parts)
  (every #'%tag-part? parts))

(defun make-entity-tag (&rest parts)
  "A strong entity tag, a fresh string with its quotes, of PARTS: the strings
and integers that make up the opaque revision of one representation, the
resource's identity among them. Equal parts give one tag; any other parts
another. The tag is the SHA-256 of the parts and does not show them directly;
the hash is unkeyed, so a guessable revision can be confirmed. No part, one
that is neither, or a string with a surrogate is a TYPE-ERROR, whose report
prints it."
  (check-type parts (and cons (satisfies %every-tag-part?)))
  (let ((framed (with-output-to-string (out)
                  (dolist (part parts)
                    (let ((text (if (integerp part) (format nil "~D" part) part)))
                      (format out "~C~D:~A" (if (integerp part) #\i #\s) (length text) text))))))
    (format nil "\"~A\""
            (base64url-text (ironclad:digest-sequence
                             :sha256
                             (sb-ext:string-to-octets framed :external-format :utf-8))))))

(defun %listed-tags (text)
  "The opaque tags, with their quotes, that the If-None-Match value TEXT lists,
a W/ prefix removed. An element that is no entity tag is passed over up to the
next comma. Linear in TEXT."
  (let ((length (length text)))
    (labels ((next (index tags)
            (if (>= index length)
                tags
                (let* ((start (if (and (< (1+ index) length)
                                       (char= #\W (char text index))
                                       (char= #\/ (char text (1+ index))))
                                  (+ index 2)
                                  index))
                       (close (and (< start length)
                                   (char= #\" (char text start))
                                   (position #\" text :start (1+ start)))))
                  (cond ((find (char text index) '(#\Space #\Tab #\,))
                         (next (1+ index) tags))
                        (close (next (1+ close) (cons (subseq text start (1+ close)) tags)))
                        (t (next (or (position #\, text :start index) length) tags)))))))
      (next 0 '()))))

(defun if-none-match? (request-headers tag)
  "True when the If-None-Match of REQUEST-HEADERS, (NAME . VALUE) strings with
lowercase names, matches TAG, the current representation's entity tag: the
value is * or lists TAG. The comparison is the weak one, as RFC 9110 (13.1.2)
requires for this header, so W/TAG matches. Several lines are one list."
  (check-type request-headers list)
  (check-type tag string)
  (let ((values (%query-values request-headers "if-none-match")))
    (and values
         (let ((value (format nil "~{~A~^,~}" values)))
           (or (string= "*" (string-trim '(#\Space #\Tab) value))
               (and (member tag (%listed-tags value) :test #'string=) t))))))

(defun %opaque-tag-end (value start)
  "The index after the closing quote of the opaque tag that begins at START in
VALUE, or NIL when none does: a quote, characters of RFC 9110's etagc (8.8.3:
no space, no control character), and a quote."
  (and (< start (length value))
       (char= #\" (char value start))
       (let ((close (position-if-not (lambda (char)
                                       (let ((code (char-code char)))
                                         (and (< 32 code) (/= code 34) (/= code 127))))
                                     value :start (1+ start))))
         (and close
              (char= #\" (char value close))
              (1+ close)))))

(defun if-match? (request-headers tag)
  "T when the If-Match of REQUEST-HEADERS, (NAME . VALUE) strings with lowercase
names, lists TAG, the entity tag of the resource as it is stored now; else NIL.
An operation calls it inside its transaction and answers NIL with the outcome
:REVISION-PRECONDITION-FAILED (ADR 0003, \"Validators\"). TAG is NIL for a
resource with no stored revision, which nothing matches.

Only a strong tag the service gave for the resource matches, octet for octet:

- * matches nothing, alone or in a list (decision 36 of the Phase 2 plan; RFC
  9110 has it match whatever is there, which protects no update);
- a weak tag, W/ before its quotes, matches nothing, and a weak TAG is never
  matched: the comparison is the strong one (RFC 9110, 13.1.1);
- a value that is no list of entity tags matches nothing, whatever tag stands
  beside the fault. ADR 0003 names no other answer for it.

Several lines are one list, and an empty element is passed over. Linear in the
value. That the header is there at all is stage :VALIDATOR's to check (428)."
  (check-type request-headers list)
  (check-type tag (or null string))
  (let* ((value (format nil "~{~A~^,~}" (%query-values request-headers "if-match")))
         (end (length value)))
    ;; AFTER-TAG?: a comma has to come before the next tag
    (labels ((next (index after-tag? found?)
               (cond ((= index end) found?)
                     ((%white-space? (char value index)) (next (1+ index) after-tag? found?))
                     ((char= #\, (char value index)) (next (1+ index) nil found?))
                     (after-tag? nil)
                     (t (let* ((weak? (and (<= (+ index 2) end)
                                           (string= "W/" value :start2 index
                                                               :end2 (+ index 2))))
                               (start (if weak? (+ index 2) index))
                               (close (%opaque-tag-end value start)))
                          (and close
                               (next close t
                                     (or found?
                                         (and (not weak?)
                                              (equal tag (subseq value start close)))))))))))
      (next 0 nil nil))))

(defun retrieval-response (request-headers tag headers body)
  "The answer of a GET of a representation whose entity tag is TAG: 304 with
no body when REQUEST-HEADERS' If-None-Match matches (IF-NONE-MATCH?), else 200
with BODY. Both carry the ETag and HEADERS, the response headers the 200 would
have (Cache-Control, Vary and the like), so a 304 repeats them. For a
retrieval only."
  (check-type request-headers list)
  (check-type tag string)
  (check-type headers list)
  (let ((headers (list* :etag (copy-seq tag) headers)))
    (if (if-none-match? request-headers tag)
        (list 304 headers nil)
        (list 200 headers body))))

(defun %uri-path? (path)
  "True when PATH, a string, can stand in a URI path as it is: unreserved
characters, sub-delimiters, \":\", \"@\", \"/\" and percent escapes of two
hexadecimal digits (RFC 3986, 3.3)."
  (let ((length (length path)))
    (labels ((hex? (index)
               (and (< index length) (find (char path index) "0123456789ABCDEFabcdef")))
             (next (index)
               (cond ((>= index length) t)
                     ((char= #\% (char path index))
                      (and (hex? (+ index 1)) (hex? (+ index 2)) (next (+ index 3))))
                     ((let ((char (char path index)))
                        (or (char<= #\A char #\Z) (char<= #\a char #\z) (char<= #\0 char #\9)
                            (find char "-_.~!$&'()*+,;=:@/")))
                      (next (1+ index)))
                     (t nil))))
      (next 0))))

(defun created-response (url-builder path body &key entity-tag headers)
  "The answer of a creation: 201, with a Location that URL-BUILDER, the
capability's URL builder, makes of PATH, a path below the mount; the ETag
ENTITY-TAG when given; HEADERS; and BODY, the representation. The Location
takes nothing from the request.

PATH is already safe in a URI: the caller has percent-encoded whatever needs
it. A character outside the unreserved, the sub-delimiters and \":@/\", or a
\"%\" that two hexadecimal digits do not follow, is a TYPE-ERROR that does not
hold PATH."
  (check-type url-builder function)
  (%require-unshown (and (stringp path) (%uri-path? path)) '(satisfies %uri-path?))
  (check-type entity-tag (or null string))
  (check-type headers list)
  (list 201
        (append (list :location (funcall url-builder path))
                (and entity-tag (list :etag entity-tag))
                headers)
        body))

(defun no-content-response (&key entity-tag headers)
  "The answer of a success with no representation: 204, the ETag ENTITY-TAG when
given, as after a change of state whose new revision the client will name next,
and HEADERS; no body. HEADERS name no media type: a 204 has no content, and the
application refuses one that says it has."
  (check-type entity-tag (or null string))
  (check-type headers list)
  (list 204 (append (and entity-tag (list :etag entity-tag)) headers) nil))
