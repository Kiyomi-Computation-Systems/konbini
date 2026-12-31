(in-package #:konbini.service.koseki.tests)

;;;; Which stored profiles are current, obsolete and refused.

(defun phc-base64 (octets)
  "Unpadded base64 of OCTETS zero octets."
  (make-string (ceiling (* octets 8) 6) :initial-element #\A))

(defun phc-text (&key (algorithm "argon2id") (version "v=19") (parameters "m=65536,t=3,p=4")
                      (salt (phc-base64 16)) (tag (phc-base64 32)))
  (format nil "$~A$~A$~A$~A$~A" algorithm version parameters salt tag))

(defun phc-of (&rest options)
  (phc-standing (apply #'phc-text options)))

(define-test the-profile-of-a-stored-hash-is-judged
  (flet ((standing (parameters)
           (phc-standing (format nil "$argon2id$v=19$~A$MDEyMzQ1Njc4OWFiY2RlZg$~
                                      77UfmnZYT23WpPeUKhovauWm5OxRQv9nTf1dJ+tF5EY" parameters))))
    (is eq :current (standing "m=65536,t=3,p=4"))
    (is eq :obsolete (standing "m=65536,t=2,p=1"))
    (is eq :unacceptable (standing "m=4294967295,t=3,p=4"))))

;;; The older profiles that are accepted (the plan's question 5.6: %ACCEPTED-OBSOLETE-PROFILE?)

(define-test phc-accepts-older-profiles-that-cost-no-more
  (dolist (parameters '("m=65536,t=2,p=4" "m=65536,t=3,p=3" "m=65535,t=3,p=4" "m=32,t=1,p=4"
                        "m=8,t=1,p=1"))
    (is eq :obsolete (phc-of :parameters parameters) "~A" parameters))
  (is eq :obsolete (phc-of :salt (phc-base64 8)))
  (is eq :obsolete (phc-of :salt (phc-base64 15)))
  (is eq :obsolete (phc-of :tag (phc-base64 16)))
  (is eq :obsolete (phc-of :tag (phc-base64 31)))
  (is eq :obsolete (phc-of :tag (phc-base64 33)))
  ;; the published vector of libargon2's test.c
  (is eq :obsolete
      (phc-standing "$argon2id$v=19$m=256,t=2,p=2$c29tZXNhbHQ$bQk8UB/VmZZF4Oo79iDXuL5/0ttZwg2f/5U52iv1cDc")))

(define-test phc-refuses-a-cost-above-the-current-one-and-under-argon2s-floors
  (dolist (parameters '("m=65537,t=3,p=4" "m=65536,t=4,p=4" "m=65536,t=3,p=5" "m=65536,t=4,p=1"
                        "m=100000000000000000000,t=3,p=4" "m=7,t=1,p=1" "m=31,t=1,p=4"
                        "m=65536,t=0,p=4" "m=65536,t=3,p=0" "m=0,t=3,p=4"))
    (is eq :unacceptable (phc-of :parameters parameters) "~A" parameters))
  (is eq :unacceptable (phc-of :salt (phc-base64 7)))
  (is eq :unacceptable (phc-of :tag (phc-base64 15))))

(define-test phc-takes-a-long-salt-as-current
  (is eq :current (phc-of :salt (phc-base64 17)))
  (is eq :current (phc-of :salt (phc-base64 64))))

(define-test phc-reads-one-form-only
  (is eq :current (phc-of))
  (dolist (options (list '(:algorithm "argon2i") '(:algorithm "argon2d") '(:algorithm "ARGON2ID")
                         '(:algorithm "") '(:version "v=16") '(:version "v=18") '(:version "v=190")
                         '(:version "v=019") '(:version "V=19") '(:version "")
                         '(:parameters "t=3,m=65536,p=4") '(:parameters "m=65536,p=4,t=3")
                         '(:parameters "m=65536,t=3") '(:parameters "m=65536,t=3,p=4,p=4")
                         '(:parameters "m=65536,m=65536,t=3,p=4") '(:parameters "m=65536,t=3,p=4,")
                         '(:parameters "m=065536,t=3,p=4") '(:parameters "m=65536,t=03,p=4")
                         '(:parameters "m=65536,t=3,p=04") '(:parameters "m=+65536,t=3,p=4")
                         '(:parameters "m=65536,t= 3,p=4") '(:parameters "m=65536,t=3,p=")
                         '(:parameters "m=65536,t=-3,p=4") '(:parameters "M=65536,t=3,p=4")
                         '(:parameters "") (list :salt "") (list :tag "")
                         ;; padded, not the standard alphabet, a length no octets give, and bits
                         ;; left over that are not zero
                         (list :salt (concatenate 'string (phc-base64 16) "=="))
                         (list :tag (concatenate 'string (phc-base64 32) "="))
                         (list :tag (concatenate 'string (subseq (phc-base64 32) 1) "-"))
                         (list :tag (concatenate 'string (subseq (phc-base64 32) 1) "_"))
                         (list :salt (make-string 21 :initial-element #\A))
                         (list :salt (concatenate 'string (subseq (phc-base64 16) 1) "B"))
                         (list :salt (concatenate 'string (subseq (phc-base64 16) 1) "I"))
                         (list :tag (concatenate 'string (subseq (phc-base64 32) 1) "B"))
                         (list :tag (concatenate 'string (subseq (phc-base64 32) 1) "C"))))
    (is eq :unacceptable (apply #'phc-of options) "~S" options))
  ;; the bits that do belong may be set
  (is eq :current (phc-of :salt (concatenate 'string (subseq (phc-base64 16) 1) "Q")))
  (is eq :current (phc-of :tag (concatenate 'string (subseq (phc-base64 32) 1) "E"))))

(define-test phc-refuses-a-field-missing-or-added-and-never-signals
  (let ((whole (phc-text)))
    (dolist (text (list "" "$" "x" "argon2id" "$argon2id$" "a password"
                        (subseq whole 1)
                        (concatenate 'string "x" whole)
                        (concatenate 'string whole "$")
                        (concatenate 'string whole "$AAAA")
                        (concatenate 'string whole " ")
                        (concatenate 'string whole (string #\Newline))
                        (concatenate 'string whole (string (code-char 0)))
                        (format nil "$argon2id$~A$~A$~A" "m=65536,t=3,p=4" (phc-base64 16)
                                (phc-base64 32))
                        (format nil "$argon2id$v=19$~A$~A" (phc-base64 16) (phc-base64 32))
                        (format nil "$argon2id$v=19$m=65536,t=3,p=4$~A" (phc-base64 32))
                        (make-string 100000 :initial-element #\$)))
      (is eq :unacceptable (phc-standing text)))))

(define-test phc-type-errors-hold-no-argument
  (dolist (value (list nil 1 '("canary")))
    (let ((result (password-type-error (lambda () (phc-standing value)))))
      (true (consp result))
      (when (consp result)
        (is eq :redacted (first result))
        (false (search "canary" (second result)))))))

(define-test phc-bounds-the-salt-and-the-tag-at-64-octets
  ;; libargon2 computes what a row asks for, with interrupts off
  (is eq :current (phc-of :salt (phc-base64 64)))
  (is eq :unacceptable (phc-of :salt (phc-base64 65)))
  (is eq :obsolete (phc-of :tag (phc-base64 64)))
  (is eq :unacceptable (phc-of :tag (phc-base64 65)))
  (is eq :obsolete (phc-of :parameters "m=65536,t=2,p=4" :salt (phc-base64 64)))
  (is eq :unacceptable (phc-of :parameters "m=65536,t=2,p=4" :salt (phc-base64 65))))
