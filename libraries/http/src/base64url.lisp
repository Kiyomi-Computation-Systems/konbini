(in-package #:konbini.lib.http)

;;;; base64url without padding (RFC 4648, section 5), for the cursor and the
;;;; entity tag. Reading is strict: one octet sequence has one text.

(alexandria:define-constant +base64url-alphabet+
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  :test #'string=)

(defun %base64url (octets)
  "The base64url text of OCTETS, a vector of octets, without padding."
  (let ((length (length octets)))
    (with-output-to-string (out)
      (labels ((next (start)
            (when (< start length)
              (let* ((count (min 3 (- length start)))
                     (group (logior (ash (aref octets start) 16)
                                    (if (> count 1) (ash (aref octets (+ start 1)) 8) 0)
                                    (if (> count 2) (aref octets (+ start 2)) 0))))
                (dotimes (index (1+ count))
                  (write-char (char +base64url-alphabet+
                                    (ldb (byte 6 (- 18 (* 6 index))) group))
                              out))
                (next (+ start count))))))
        (next 0)))))

(defun %base64url-value (char)
  "The six bits of CHAR, or NIL when CHAR is not of the alphabet."
  (cond ((char<= #\A char #\Z) (- (char-code char) (char-code #\A)))
        ((char<= #\a char #\z) (+ 26 (- (char-code char) (char-code #\a))))
        ((char<= #\0 char #\9) (+ 52 (- (char-code char) (char-code #\0))))
        ((char= char #\-) 62)
        ((char= char #\_) 63)
        (t nil)))

(defun %base64url-octets (text)
  "The octets of TEXT, a string, or NIL when TEXT is not what %BASE64URL
writes: a character outside the alphabet (padding included), a length no
octets give, or unused bits of the last character that are not zero. The cost
is linear in the length of TEXT."
  (let* ((length (length text))
         (size (floor (* length 3) 4)))
    (and (/= 1 (mod length 4))
         (let ((octets (make-array size :element-type '(unsigned-byte 8))))
           (labels ((next (index bits count filled)
                      (if (= index length)
                          (and (zerop bits) octets)
                          (let ((value (%base64url-value (char text index))))
                            (and value
                                 (let ((bits (logior (ash bits 6) value))
                                       (count (+ count 6)))
                                   (if (< count 8)
                                       (next (1+ index) bits count filled)
                                       (let ((rest (- count 8)))
                                         (setf (aref octets filled) (ash bits (- rest)))
                                         (next (1+ index) (ldb (byte rest 0) bits)
                                               rest (1+ filled))))))))))
             (next 0 0 0 0))))))
