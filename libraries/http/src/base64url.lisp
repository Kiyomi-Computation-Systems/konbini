;;;; base64url without padding (RFC 4648, section 5), for the cursor, the
;;;; entity tag and Koseki's credentials. Reading is strict: one octet
;;;; sequence has one text. The package is in this file: the system
;;;; konbini.lib.http/base64url holds nothing else, so that a service's
;;;; primary system needs no router.

(defpackage #:konbini.lib.http.base64url
  (:documentation "base64url without padding (RFC 4648, section 5). No
condition of this package holds or prints what it was given, which may be a
secret.")
  (:use #:common-lisp)
  (:export #:base64url-text #:base64url-octets
           #:base64url-invalid #:base64url-invalid-reason))

(in-package #:konbini.lib.http.base64url)

(define-condition base64url-invalid (error)
  ((reason :initarg :reason :reader base64url-invalid-reason
           :type (member :not-octets :not-text :length :character :trailing-bits)))
  (:report (lambda (condition stream)
             (format stream "not ~A" (if (eq :not-octets (base64url-invalid-reason condition))
                                         "a vector of octets"
                                         (format nil "base64url without padding: ~(~A~)"
                                                 (base64url-invalid-reason condition))))))
  (:documentation "What was to be written is no vector of octets, or what was
to be read is not what BASE64URL-TEXT writes. It holds the reason alone."))

(alexandria:define-constant +alphabet+
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  :test #'string=)

(defun base64url-text (octets)
  "The base64url text of OCTETS, a vector of octets, without padding. Signal
BASE64URL-INVALID for anything else."
  (unless (and (vectorp octets)
               (every (lambda (octet) (typep octet '(unsigned-byte 8))) octets))
    (error 'base64url-invalid :reason :not-octets))
  (let ((length (length octets)))
    (with-output-to-string (out)
      (labels ((next (start)
                 (when (< start length)
                   (let* ((count (min 3 (- length start)))
                          (group (logior (ash (aref octets start) 16)
                                         (if (> count 1) (ash (aref octets (+ start 1)) 8) 0)
                                         (if (> count 2) (aref octets (+ start 2)) 0))))
                     (dotimes (index (1+ count))
                       (write-char (char +alphabet+ (ldb (byte 6 (- 18 (* 6 index))) group))
                                   out))
                     (next (+ start count))))))
        (next 0)))))

(defun %value (char)
  "The six bits of CHAR, or NIL when CHAR is not of the alphabet."
  (cond ((char<= #\A char #\Z) (- (char-code char) (char-code #\A)))
        ((char<= #\a char #\z) (+ 26 (- (char-code char) (char-code #\a))))
        ((char<= #\0 char #\9) (+ 52 (- (char-code char) (char-code #\0))))
        ((char= char #\-) 62)
        ((char= char #\_) 63)
        (t nil)))

(defun base64url-octets (text)
  "The octets of TEXT, a string. Signal BASE64URL-INVALID when TEXT is not
what BASE64URL-TEXT writes: no string, a character outside the alphabet
(padding included), a length no octets give, or unused bits of the last
character that are not zero. The cost is linear in the length of TEXT."
  (unless (stringp text)
    (error 'base64url-invalid :reason :not-text))
  (let ((length (length text)))
    (when (= 1 (mod length 4))
      (error 'base64url-invalid :reason :length))
    (let ((octets (make-array (floor (* length 3) 4) :element-type '(unsigned-byte 8))))
      (labels ((next (index bits count filled)
                 (if (= index length)
                     (if (zerop bits)
                         octets
                         (error 'base64url-invalid :reason :trailing-bits))
                     (let* ((value (or (%value (char text index))
                                       (error 'base64url-invalid :reason :character)))
                            (bits (logior (ash bits 6) value))
                            (count (+ count 6)))
                       (if (< count 8)
                           (next (1+ index) bits count filled)
                           (let ((rest (- count 8)))
                             (setf (aref octets filled) (ash bits (- rest)))
                             (next (1+ index) (ldb (byte rest 0) bits) rest (1+ filled))))))))
        (next 0 0 0 0)))))
