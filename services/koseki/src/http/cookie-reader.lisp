(in-package #:konbini.service.koseki.http)

;;;; Reading the session cookie out of a request's Cookie header. Pure.

(defun %blank? (character)
  (or (char= character #\Space) (char= character #\Tab)))

(defun %session-value-start (header start end)
  "Where the value begins when the characters of HEADER from START to END, one pair with what is
around it, are the session cookie's, and NIL otherwise. Two values: that position and the end of
the pair."
  (let* ((first (or (position-if-not #'%blank? header :start start :end end) end))
         (last (let ((found (position-if-not #'%blank? header :start first :end end :from-end t)))
                 (if found (1+ found) first)))
         (equals (position #\= header :start first :end last)))
    (when (and equals
               (string= "__Host-konbini_session" header :start2 first :end2 equals))
      (values (1+ equals) last))))

(defconstant +session-text-maximum-length+ (+ (length "konbini_session_") 36 1 43)
  "The length of the text of a session credential: its prefix, its identifier, \"_\" and its
secret. No longer value is a credential.")

(defun presented-session-text (header)
  "The value of the one cookie named __Host-konbini_session in HEADER, the value of a Cookie header
or NIL, or NIL when there is none. The value is not judged: PARSE-CREDENTIAL does that. A value
longer than any credential is answered as the empty string, sent and no credential, and is not
copied.

- Pairs are separated by \";\", with spaces and tabs around a pair dropped (RFC 6265, section 4.2.1,
  read leniently); a pair without \"=\" is passed over. A value ends at the next \";\". Quotation
  marks are not removed.
- The name is compared character for character: a cookie's name has a case.
- Two cookies of the name, equal or not, are NIL: no browser sends them for a __Host- cookie, so
  neither is believed.
- Two Cookie lines arrive joined by a comma, which is no separator here: the value then holds a
  comma and is no credential.

It never signals for a string, whatever its length and characters. Anything but a string or NIL is
a TYPE-ERROR that does not hold it."
  (%require-unprinted header '(or null string))
  (when header
    (serapeum:nlet next ((start 0) (found nil))
      (let ((end (or (position #\; header :start start) (length header))))
        (multiple-value-bind (value-start value-end) (%session-value-start header start end)
          (cond ((and value-start found) nil)
                (t (let ((found (cond ((null value-start) found)
                                      ((> (- value-end value-start) +session-text-maximum-length+)
                                       "")
                                      (t (subseq header value-start value-end)))))
                     (if (= end (length header))
                         found
                         (next (1+ end) found))))))))))
