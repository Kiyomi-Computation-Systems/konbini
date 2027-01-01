(in-package #:konbini.lib.test-support.canary)

;;;; The encodings and digests in which the canary search looks for a secret. Every function
;;;; takes octets and returns fresh octets, an encoding the octets of its ASCII text.
;;;;
;;;; SHA-1 and MD5 are here because the verification plan names them for this search. They are
;;;; for finding a leak and for nothing else.

(deftype octets () '(simple-array (unsigned-byte 8) (*)))

(defun utf-8 (text)
  "TEXT in UTF-8."
  (coerce (sb-ext:string-to-octets text :external-format :utf-8) 'octets))

(defun hex-text (octets upper?)
  "OCTETS in hexadecimal digits, uppercase when UPPER?."
  (let ((text (with-output-to-string (out)
                (map nil (lambda (octet) (format out "~(~2,'0x~)" octet)) octets))))
    (utf-8 (if upper? (string-upcase text) text))))

(defun %base64 (octets last-two &optional whole-digits-only?)
  "OCTETS in base 64 (RFC 4648) without padding, LAST-TWO the digits for 62 and 63. With
WHOLE-DIGITS-ONLY? a last digit that OCTETS fill in part is left out."
  (let ((digits (concatenate 'string "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789"
                             last-two)))
    (flet ((octet (index) (if (< index (length octets)) (aref octets index) 0)))
      (utf-8 (with-output-to-string (out)
               (dotimes (index (if whole-digits-only?
                                  (floor (* 8 (length octets)) 6)
                                  (ceiling (* 8 (length octets)) 6)))
                 (multiple-value-bind (start shift) (floor (* 6 index) 8)
                   (let ((pair (logior (ash (octet start) 8) (octet (1+ start)))))
                     (write-char (char digits (ldb (byte 6 (- 10 shift)) pair)) out)))))))))

(defun base64-text (octets)
  "OCTETS in Base64 without padding."
  (%base64 octets "+/"))

(defun base64url-text (octets)
  "OCTETS in Base64url without padding."
  (%base64 octets "-_"))

(defun percent-text (octets upper?)
  "OCTETS with each one percent-encoded, its digits uppercase when UPPER?."
  (utf-8 (with-output-to-string (out)
           (map nil (lambda (octet)
                      (format out "%~A" (map 'string #'code-char (hex-text (vector octet) upper?))))
                octets))))

(defparameter *encodings*
  (list (cons :raw #'identity)
        (cons :hex-lower (lambda (octets) (hex-text octets nil)))
        (cons :hex-upper (lambda (octets) (hex-text octets t)))
        ;; the digits that the value fills alone: with text after the value the next one
        ;; holds bits of both, and without any it may be followed by padding
        (cons :base64 (lambda (octets) (%base64 octets "+/" t)))
        (cons :base64url (lambda (octets) (%base64 octets "-_" t)))
        (cons :percent-lower (lambda (octets) (percent-text octets nil)))
        (cons :percent-upper (lambda (octets) (percent-text octets t))))
  "The encodings the verification plan names (\"Secret-canary evidence (Koseki)\") and
percent-encoding, each with a function of octets that returns the octets to look for.")

;;; The digests

(defun word-32 (octets start)
  "The 32-bit number that the four of OCTETS from START are, the first the highest."
  (reduce (lambda (number octet) (logior (ash number 8) octet)) octets
          :start start :end (+ start 4)))

(defun digest-of (algorithm octets)
  "The digest of OCTETS by ALGORITHM, Ironclad's name for it."
  (coerce (ironclad:digest-sequence algorithm octets) 'octets))

(defun sha-256 (octets) (digest-of :sha256 octets))

(defun sha-1 (octets) (digest-of :sha1 octets))

(defun md5 (octets) (digest-of :md5 octets))

(defparameter *digests*
  (list (cons :sha-256 #'sha-256) (cons :sha-1 #'sha-1) (cons :md5 #'md5))
  "The unkeyed digests the verification plan names, each with its function.")
