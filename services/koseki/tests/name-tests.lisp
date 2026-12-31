(in-package #:konbini.service.koseki.tests)

;;;; The names of an account (decision 20).

(defun name-string (&rest codes)
  "The string of the code points CODES."
  (map 'string #'code-char codes))

(defun name-repeated (count &rest codes)
  "The string of the code points CODES, COUNT times over."
  (with-output-to-string (stream)
    (dotimes (index count)
      (declare (ignorable index))
      (write-string (apply #'name-string codes) stream))))

(defun name-login (text)
  (multiple-value-list (normalized-login-name text)))

(defun name-display (text)
  (multiple-value-list (normalized-display-name text)))

(define-test two-spellings-of-a-login-name-are-one-name
  ;; WATCHED: leave out the case folding, or either NFC
  (flet ((composed (character) (string (code-char character))))
    (is equal "hana" (normalized-login-name "HaNa"))
    (is equal "strasse" (normalized-login-name (format nil "stra~Ae" (composed #xDF))))
    (is equal (composed #xE9)
        (normalized-login-name (coerce (list #\E (code-char #x301)) 'string)))
    (is equal '(nil :character) (multiple-value-list (normalized-login-name "ha na")))
    (is equal '(nil :empty) (multiple-value-list (normalized-login-name "")))
    (is equal 64 (length (normalized-login-name (make-string 64 :initial-element #\a))))
    (is equal '(nil :too-long)
        (multiple-value-list (normalized-login-name (make-string 65 :initial-element #\a))))))

(define-test a-login-name-is-composed-again-after-case-folding
  ;; WATCHED: leave out the second NFC: U+0390 folds into three code points that compose to two
  (let ((folded (normalized-login-name (name-string #x390))))
    (is equal folded (sb-unicode:normalize-string folded :nfc))
    (is equal folded (normalized-login-name folded))))

(define-test the-two-cases-of-cherokee-are-one-login-name
  ;; WATCHED: fold with SB-UNICODE:CASEFOLD alone, which swaps the two cases
  (is equal (name-string #x13A0) (normalized-login-name (name-string #x13A0)))
  (is equal (name-string #x13A0) (normalized-login-name (name-string #xAB70)))
  (is equal (name-string #x13EF) (normalized-login-name (name-string #xABBF)))
  (is equal (name-string #x13F5) (normalized-login-name (name-string #x13FD)))
  (is equal (name-string #x13F5) (normalized-login-name (name-string #x13F5))))

(define-test every-code-point-gives-a-login-name-that-is-its-own-login-name
  ;; WATCHED: fold with SB-UNICODE:CASEFOLD alone
  (let ((bad '()))
    (dotimes (code char-code-limit)
      (let ((name (normalized-login-name (name-string code))))
        (when (and name (not (equal name (normalized-login-name name))))
          (push code bad))))
    (is equal '() bad)))

(define-test every-spelling-of-a-login-name-is-one-name
  (true (check-property
         "a name's decomposed, composed and folded spellings"
         (lambda (source)
           (let ((alphabet (vector #x41 #x61 #x5A #x7A #x30 #x2D #x2E #x5F #xDF #xC9 #x65 #x301
                                   #x308 #x345 #x3A3 #x3C2 #x390 #x1E9E #x130 #x212B #x13A0
                                   #xAB70 #x1F82 #x4E00 #xAC00 #x1100 #x1161)))
             (let ((codes (make-array (1+ (draw-below source 20)))))
               (dotimes (index (length codes))
                 (setf (svref codes index) (draw-choice source alphabet)))
               (map 'string #'code-char codes))))
         (lambda (text)
           (let ((name (normalized-login-name text)))
             (or (null name)
                 (every (lambda (spelling)
                          (equal name (normalized-login-name spelling)))
                        (list name
                              (sb-unicode:normalize-string text :nfd)
                              (sb-unicode:normalize-string text :nfc)
                              (sb-unicode:casefold
                               (sb-unicode:normalize-string text :nfc))))))))))

(define-test a-login-name-holds-no-white-space-control-or-invisible-character
  ;; WATCHED: take each category out of %LOGIN-NAME-CHARACTER?, one at a time
  (dolist (code (list #x0 #x9 #xA #x1C #x7F #x85 ; Cc
                      #xAD #x200B #x200D #x2060 #xFEFF #x180E ; Cf
                      #xD800 #xDFFF ; Cs
                      #xE000 #x10FFFD ; Co
                      #x378 #xFFFF ; Cn
                      #x2028 ; Zl
                      #x2029 ; Zp
                      #x20 #xA0 #x2003 #x3000)) ; Zs
    (is equal '(nil :character) (name-login (name-string #x68 code #x61)) "U+~4,'0X" code)
    (is equal '(nil :character) (name-login (name-string code)) "U+~4,'0X alone" code)))

(define-test a-login-name-holds-any-other-character
  ;; WATCHED: allow letters and digits alone
  (dolist (codes (list '(#x68 #x61 #x6E #x61) '(#x30 #x39) '(#x2D #x2E #x5F #x40 #x2B)
                       '(#x430) '(#x4E00) '(#x928 #x93F) '(#x1F600) '(#x301) '(#x2603)))
    (is equal (apply #'name-string codes)
        (normalized-login-name (apply #'name-string codes)))))

(define-test a-login-name-has-at-most-64-code-points-after-normalization
  ;; WATCHED: count before NFC, or before case folding; let 65 pass or refuse 64
  (is equal 64 (length (normalized-login-name (name-repeated 64 #x65 #x301))))
  (is equal '(nil :too-long) (name-login (name-repeated 65 #x65 #x301)))
  (is equal 64 (length (normalized-login-name (name-repeated 32 #xDF))))
  (is equal '(nil :too-long) (name-login (name-repeated 33 #xDF)))
  ;; too long is said before the characters
  (is equal '(nil :too-long) (name-login (name-repeated 65 #x20))))

(defun names-normalized-lengths (function)
  "The lengths of the strings given to SB-UNICODE:NORMALIZE-STRING while FUNCTION runs."
  (let ((lengths '()))
    (sb-ext:without-package-locks
      (sb-int:encapsulate 'sb-unicode:normalize-string 'names-lengths
                          (lambda (normalize string &rest rest)
                            (push (length string) lengths)
                            (apply normalize string rest))))
    (unwind-protect (funcall function)
      (sb-ext:without-package-locks
        (sb-int:unencapsulate 'sb-unicode:normalize-string 'names-lengths)))
    lengths))

(define-test an-over-long-text-is-refused-without-being-normalized
  ;; WATCHED: take away the bound of 4 times the maximum, or move it by one
  (flet ((normalizes? (function text)
           (not (null (member (length text)
                              (names-normalized-lengths (lambda () (funcall function text))))))))
    (let ((a (lambda (count) (make-string count :initial-element #\a))))
      (true (normalizes? #'normalized-login-name (funcall a 256)))
      (false (normalizes? #'normalized-login-name (funcall a 257)))
      (true (normalizes? #'normalized-display-name (funcall a 256)))
      (false (normalizes? #'normalized-display-name (funcall a 257)))
      (is equal '(nil :too-long) (name-login (funcall a 257)))
      (is equal '(nil :too-long) (name-display (funcall a 257))))))

(define-test a-login-name-that-is-no-string-is-a-type-error-that-does-not-hold-it
  ;; WATCHED: CHECK-TYPE in place of %REQUIRE-UNPRINTED
  (dolist (function (list #'normalized-login-name #'normalized-display-name))
    (dolist (value (list (vector "canary") (list "canary") 'canary nil 7))
      (credential-refusal-is-silent "a name" (lambda () (funcall function value))))))

;;; The display name.

(define-test a-display-name-keeps-its-case-and-spaces-and-is-composed
  ;; WATCHED: case fold it, trim it, or leave out NFC
  (is equal " Hana  Sato " (normalized-display-name " Hana  Sato "))
  (is equal (name-string #xC9) (normalized-display-name (name-string #x45 #x301)))
  (let ((name (copy-seq "Hana")))
    (false (eq name (normalized-display-name name)))))

;;; The limit of 64 is the owner's answer of 2026-12-31, the same as a login name's.
(define-test a-display-name-has-1-to-64-code-points-after-normalization
  ;; WATCHED: move either limit by one, or make the upper one 128; count before NFC
  (is equal 64 (length (normalized-display-name (name-repeated 64 #x61))))
  (is equal '(nil :too-long) (name-display (name-repeated 65 #x61)))
  (is equal 64 (length (normalized-display-name (name-repeated 64 #x65 #x301))))
  (is equal '(nil :too-long) (name-display (name-repeated 65 #x65 #x301)))
  ;; four code points make one, the most that NFC does: 256 characters can still be a name
  (is equal 64 (length (normalized-display-name (name-repeated 64 #x3B1 #x313 #x300 #x345))))
  (is equal 1 (length (normalized-display-name "a")))
  (is equal '(nil :empty) (name-display "")))

(define-test a-display-name-is-not-white-space-alone
  ;; WATCHED: leave out the white space rule
  (dolist (text (list " " "   " (name-string #xA0) (name-string #x3000) (name-string #xA)
                      (name-string #x9 #x20) (name-string #x2028)))
    (is equal '(nil :empty) (name-display text))))

(define-test a-display-name-holds-no-control-or-unusable-character-but-may-join
  ;; WATCHED: take each category out of %DISPLAY-NAME-CHARACTER?, one at a time
  (dolist (code (list #x0 #x9 #xA #x7F #x85 ; Cc
                      #xD800 #xE000 #x378 ; Cs Co Cn
                      #x2028 #x2029)) ; Zl Zp
    (is equal '(nil :character) (name-display (name-string #x48 code)) "U+~4,'0X" code))
  ;; a family emoji, a zero-width joiner and a non-breaking space
  (dolist (codes (list '(#x1F468 #x200D #x1F469 #x200D #x1F467) '(#x915 #x94D #x200D #x937)
                       '(#x48 #xA0 #x53) '(#x48 #x200B)))
    (is equal (apply #'name-string codes)
        (normalized-display-name (apply #'name-string codes)))))

(define-test every-login-name-is-a-display-name
  (dotimes (code char-code-limit)
    (let ((name (normalized-login-name (name-string code))))
      (when (and name (not (equal name (normalized-display-name name))))
        (fail (format nil "U+~4,'0X" code))))))
