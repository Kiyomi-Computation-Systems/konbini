(in-package #:konbini.service.koseki.http)

;;;; Reading the bearer credential out of a request's Authorization header. Pure.

(defconstant +bearer-text-maximum-length+ (+ (length "konbini_api_") 36 1 43)
  "The length of the text of an API token: its prefix, its identifier, \"_\" and its secret. No
longer value is one.")

(defun presented-bearer-text (header)
  "What follows the scheme in HEADER, the value of an Authorization header, or NIL when it is no
bearer header: the scheme Bearer in any case and one space or more (RFC 9110, 11.4; RFC 6750, 2.1).
The text is not judged: PARSE-CREDENTIAL does that, and it refuses everything but one credential, so
white space after it, a second credential and a second line, which arrives joined by a comma, are
refused there. One longer than any API token is answered as the empty string, sent and no
credential, and is not copied.

It never signals for a string, whatever its length and characters. Anything but a string is a
TYPE-ERROR that does not hold it."
  (%require-unprinted header 'string)
  (let* ((scheme-end (length "Bearer"))
         (start (and (> (length header) scheme-end)
                     (string-equal "Bearer" header :end2 scheme-end)
                     (char= #\Space (char header scheme-end))
                     (position #\Space header :start scheme-end :test-not #'char=))))
    (cond ((null start) nil)
          ((> (- (length header) start) +bearer-text-maximum-length+) "")
          (t (subseq header start)))))
