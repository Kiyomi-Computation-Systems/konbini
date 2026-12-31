(in-package #:konbini.service.koseki.tests)

;;;; The password policy.

(defun password-problem-of (text &optional (blocked ""))
  (password-problem (make-password text) (make-blocklist blocked)))

(defun password-string (&rest codes)
  (map 'string #'code-char codes))

(defun password-repeated (count piece)
  (with-output-to-string (stream)
    (dotimes (index count)
      (write-string piece stream))))

(defun password-a (count)
  (make-string count :initial-element #\a))

(defun password-blocked-count (text)
  (blocklist-count (make-blocklist text)))

(defun password-octets-of (text)
  (konbini.service.koseki::password-%octets (make-password text)))

(defun password-type-error (thunk)
  "The datum and the report of the TYPE-ERROR that THUNK signals, or :NONE."
  (handler-case (progn (funcall thunk) :none)
    (type-error (condition)
      (list (type-error-datum condition) (princ-to-string condition)))))

(define-test the-length-is-counted-in-code-points-after-nfc
  ;; an e and a combining acute accent are one code point after NFC
  (let ((pair (password-string (char-code #\e) #x301)))
    (flet ((pairs (count) (password-repeated count pair)))
      (is eq :too-short (password-problem-of (pairs 14)))
      (is eq nil (password-problem-of (pairs 15)))
      (is eq nil (password-problem-of (pairs 256)))
      (is eq :too-long (password-problem-of (pairs 257))))))

(define-test each-length-boundary-holds-both-ways
  (is = 15 +password-minimum-length+)
  (is = 256 +password-maximum-length+)
  (is eq :too-short (password-problem-of (password-a 14)))
  (is eq nil (password-problem-of (password-a 15)))
  (is eq nil (password-problem-of (password-a 256)))
  (is eq :too-long (password-problem-of (password-a 257)))
  (is eq :too-short (password-problem-of ""))
  ;; a code point, not a UTF-16 unit or an octet
  (is eq nil (password-problem-of (password-repeated 15 (password-string #x1F600))))
  (is eq :too-short (password-problem-of (password-repeated 14 (password-string #x1F600)))))

(define-test a-text-of-four-characters-a-code-point-is-still-normalized
  ;; U+1F82 is an alpha and three marks: 256 of them are 1024 characters and 256 code points
  (let ((longest (password-repeated 256 (password-string #x3B1 #x313 #x300 #x345))))
    (is = 1024 (length longest))
    (is eq nil (password-problem-of longest))
    (is eq :too-long (password-problem-of (concatenate 'string longest "a")))))

(define-test a-text-far-over-the-maximum-is-cut-and-never-blocked
  (let ((text (password-a 100000)))
    (is eq :too-long (password-problem-of text text))
    (is = 1024 (length (password-octets-of text))))
  ;; exactly the first 1024 characters, whatever stands after them
  (is = 1024 (length (password-octets-of (password-a 1025))))
  (is = 1024 (length (password-octets-of (password-a 1024)))))

(define-test the-octets-are-the-utf-8-of-the-nfc-form-and-nothing-is-trimmed
  (is equalp #(#xC3 #xA9) (password-octets-of (password-string (char-code #\e) #x301)))
  (is equalp #(32 65 32 13 10) (password-octets-of (password-string 32 65 32 13 10))))

(define-test there-is-no-composition-rule
  (is eq nil (password-problem-of "aaaaaaaaaaaaaaa"))
  (is eq nil (password-problem-of "               "))
  (is eq nil (password-problem-of "111111111111111")))

;;; The blocklist (the owner, 2026-12-31: %BLOCKED-FORM)

(define-test a-blocked-password-is-compared-whole-after-nfc-and-case-folding
  (let ((list "Correct Horse Battery"))
    (is eq :blocked (password-problem-of "correct horse battery" list))
    (is eq :blocked (password-problem-of "CORRECT HORSE BATTERY" list))
    (is eq nil (password-problem-of "correct horse battery 1" list))
    (is eq nil (password-problem-of "correcthorsebattery" list))
    (is eq nil (password-problem-of " correct horse battery" list))
    (is eq nil (password-problem-of "correct horse battery " list)))
  ;; a sharp s folds to two letters, on both sides
  (let ((street (concatenate 'string "stra" (password-string #xDF) "enbahnfahrer")))
    (is eq :blocked (password-problem-of "STRASSENBAHNFAHRER" street))
    (is eq :blocked (password-problem-of street "strassenbahnfahrer")))
  ;; composed on one side, decomposed on the other
  (let ((composed (password-repeated 15 (password-string #xE9)))
        (decomposed (password-repeated 15 (password-string (char-code #\E) #x301))))
    (is eq :blocked (password-problem-of composed decomposed))
    (is eq :blocked (password-problem-of decomposed composed))))

(define-test the-two-cases-of-cherokee-are-one-blocked-password
  ;; SB-UNICODE:CASEFOLD of SBCL 2.6.11 swaps the two cases of Cherokee and folds neither
  ;; WATCHED: fold with SB-UNICODE:CASEFOLD alone
  (dolist (pair '((#x13A0 #xAB70) (#x13EF #xABBF) (#x13F0 #x13F8) (#x13F5 #x13FD)))
    (destructuring-bind (capital small)
        (mapcar (lambda (code) (password-repeated 15 (password-string code))) pair)
      (is eq :blocked (password-problem-of small capital))
      (is eq :blocked (password-problem-of capital small))
      (is eq :blocked (password-problem-of capital capital))
      (is eq :blocked (password-problem-of small small))
      (is = 1 (password-blocked-count (format nil "~A~%~A" capital small)))
      (is eq nil (password-problem-of small (password-repeated 15 (password-string #x13A1)))))))

(define-test what-folding-leaves-unnormalized-is-normalized-again
  ;; U+01F0 folds to j and a caron, which then stand before the dot below that belongs first
  (let ((line (concatenate 'string "abcdefghijklmno" (password-string #x1F0 #x323)))
        (typed (concatenate 'string "ABCDEFGHIJKLMNO" (password-string (char-code #\J) #x323 #x30C))))
    (is eq :blocked (password-problem-of typed line))))

(define-test the-length-is-judged-before-the-blocklist
  (is eq :too-short (password-problem-of (password-a 14) (password-a 14)))
  (is eq :too-long (password-problem-of (password-a 257) (password-a 257))))

(define-test a-blocklist-line-is-taken-whole
  (let ((plain (password-a 15))
        (newline (string #\Newline))
        (return (string #\Return)))
    (flet ((lines (&rest parts) (apply #'concatenate 'string parts)))
      (is eq :blocked (password-problem-of plain (lines plain return newline)))
      (is eq :blocked (password-problem-of plain (lines "x" newline plain)))
      (is eq :blocked (password-problem-of plain (lines (password-string #xFEFF) plain newline)))
      ;; one carriage return only, and one mark at the start of the text only
      (is eq nil (password-problem-of plain (lines plain return return newline)))
      (is eq nil (password-problem-of plain (lines "x" newline (password-string #xFEFF) plain)))
      (is eq nil (password-problem-of plain (lines plain " " newline)))
      (is eq nil (password-problem-of plain (lines " " plain newline)))
      (is eq nil (password-problem-of plain (lines "#" plain newline)))
      (is eq :blocked (password-problem-of (lines "#" plain) (lines "#" plain))))))

(define-test a-line-that-the-length-already-refuses-is-dropped
  (is = 0 (password-blocked-count ""))
  (is = 0 (password-blocked-count (format nil "~%~%~%")))
  (is = 0 (password-blocked-count (password-a 14)))
  (is = 1 (password-blocked-count (password-a 15)))
  ;; the form's length counts: thirteen letters and a sharp s are fifteen once folded
  (is = 1 (password-blocked-count (concatenate 'string (password-a 13) (password-string #xDF))))
  (is = 0 (password-blocked-count (password-repeated 14 (password-string (char-code #\e) #x301))))
  ;; two spellings of one form are one entry
  (is = 1 (password-blocked-count (format nil "~A~%~:@(~A~)" (password-a 15) (password-a 15)))))

(define-test a-password-and-a-blocklist-print-nothing-of-themselves
  (let ((password (make-password "canary-canary-canary"))
        (blocklist (make-blocklist "canary-canary-canary")))
    (dolist (text (list (prin1-to-string password) (princ-to-string password)
                        (with-output-to-string (stream) (describe password stream))
                        (prin1-to-string blocklist)
                        (with-output-to-string (stream) (describe blocklist stream))))
      (false (search "canary" text)))))

(define-test no-type-error-of-the-policy-holds-a-secret
  (let ((surrogate (concatenate 'string "canary" (password-string #xD800)))
        (long-surrogate (concatenate 'string "canary" (password-a 2000) (password-string #xDFFF)))
        (blocklist (make-blocklist "")))
    (dolist (thunk (list (lambda () (make-password '("canary")))
                         (lambda () (make-password surrogate))
                         (lambda () (make-password long-surrogate))
                         (lambda () (make-blocklist '("canary")))
                         (lambda () (password-problem "canary" blocklist))
                         (lambda () (password-problem (make-password "x") "canary"))
                         (lambda () (blocklist-count "canary"))))
      (let ((result (password-type-error thunk)))
        (true (consp result))
        (when (consp result)
          (is eq :redacted (first result))
          (false (search "canary" (second result))))))))
