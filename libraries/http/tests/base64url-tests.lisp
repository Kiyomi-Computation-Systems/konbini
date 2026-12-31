;;;; konbini.lib.http/base64url: base64url without padding, read strictly.

(in-package #:konbini.lib.http.tests)

(defun %base64url-ascii (text)
  "The octets of the characters of TEXT, which are ASCII."
  (map '(vector (unsigned-byte 8)) #'char-code text))

(defun %base64url-refusal (text)
  "The reason BASE64URL-OCTETS gives for refusing TEXT, and the report of
that condition; or NIL when it reads TEXT."
  (handler-case (progn (base64url-octets text) nil)
    (base64url-invalid (condition)
      (values (base64url-invalid-reason condition)
              (format nil "~A" condition)))))

(define-test base64url-reads-and-writes-the-vectors-of-rfc-4648
  (dolist (vector
           '(("" "") ("Zg" "f") ("Zm8" "fo") ("Zm9v" "foo") ("Zm9vYg" "foob")
             ("Zm9vYmE" "fooba") ("Zm9vYmFy" "foobar")))
    (destructuring-bind (text plain) vector
      (is equalp (%base64url-ascii plain) (base64url-octets text))
      (is string= text (base64url-text (%base64url-ascii plain)))))
  (is equalp #(251 255) (base64url-octets "-_8"))
  (is string= "-_8" (base64url-text (coerce '(251 255) '(vector (unsigned-byte 8))))))

(define-test base64url-round-trips-every-length-to-40
  (dotimes (length 41)
    (let ((octets (make-array length :element-type '(unsigned-byte 8))))
      (dotimes (index length)
        (setf (aref octets index) (mod (+ 251 (* 97 index)) 256)))
      (let ((text (base64url-text octets)))
        (is = (ceiling (* 4 length) 3) (length text))
        (is equalp octets (base64url-octets text))))))

(define-test base64url-refuses-what-it-does-not-write
  (dolist (case '(("Zg==" :character) ("Zm9=" :character) ("ab+d" :character)
                  ("ab/d" :character) ("Zm 8" :character) ("A" :length) ("AAAAA" :length)
                  ("Zh" :trailing-bits) ("Zm9" :trailing-bits)))
    (destructuring-bind (text reason) case
      (is eq reason (%base64url-refusal text) "~S" text)))
  (is eq :not-text (%base64url-refusal 17)))

(define-test base64url-a-refusal-does-not-print-the-text
  (dolist (text '("canary!" "canaryAAAh" "canar"))
    (multiple-value-bind (reason report) (%base64url-refusal text)
      (true reason)
      (false (search "canar" report)))))

(define-test base64url-refuses-to-write-what-is-not-octets
  (dolist (value (list "canary" (list 1 2) (vector 256) (vector "canary")))
    (let ((report (handler-case (progn (base64url-text value) nil)
                    (base64url-invalid (condition) (format nil "~A" condition)))))
      (true report)
      (false (search "canary" report)))))
