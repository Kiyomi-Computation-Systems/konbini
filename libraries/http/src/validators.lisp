(in-package #:konbini.lib.http)

;;;; Entity tags, conditional retrieval and creation (ADR 0003, "Validators"
;;;; and "Successful statuses"; RFC 9110). Pure. An answer here is a handler's
;;;; answer, (STATUS HEADERS BODY).
;;;;
;;;; If-Match is not compared here: that is done against the stored revision,
;;;; inside the operation's transaction.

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
            (%base64url (ironclad:digest-sequence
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
                     ((or (%base64url-value (char path index))
                          (find (char path index) ".~!$&'()*+,;=:@/"))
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

(defun no-content-response ()
  "The answer of a success with no representation: 204, no header, no body."
  (list 204 '() nil))
