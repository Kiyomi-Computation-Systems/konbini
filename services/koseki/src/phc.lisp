(in-package #:konbini.service.koseki)

;;;; The PHC string of a password hash, and which profiles are accepted (ADR 0004; ADR 0012,
;;;; "Password credential"). Pure. libargon2 writes and reads the string itself; this file reads
;;;; it only to judge its profile.

(defconstant +argon2-memory-kib+ 65536 "ADR 0004: m=65536 KiB.")
(defconstant +argon2-time-cost+ 3 "ADR 0004: t=3.")
(defconstant +argon2-parallelism+ 4 "ADR 0004: p=4.")
(defconstant +argon2-tag-octets+ 32 "ADR 0004: a 32-byte tag.")
(defconstant +argon2-salt-octets+ 16 "ADR 0004: a unique 16-byte-or-more salt.")

(defconstant +phc-maximum-octets+ 64
  "The most octets of a stored string's salt, and of its tag. libargon2 computes as long a tag
as the row asks for, with interrupts off.")

(defun %accepted-obsolete-profile? (memory time parallelism salt-octets tag-octets)
  "True when a profile that is not the current one is accepted all the same (the plan's
question 5.6, option A): it costs no more, and libargon2 reads it. Another answer changes
this function alone."
  (and (<= 1 parallelism +argon2-parallelism+)
       (<= (* 8 parallelism) memory +argon2-memory-kib+)
       (<= 1 time +argon2-time-cost+)
       (>= salt-octets 8)
       (>= tag-octets 16)))

(defun %phc-number (text name)
  "The number of TEXT, NAME followed by a decimal without leading zeros, or NIL. A number of
more digits than any accepted one is NIL, so that no big integer is made."
  (let ((start (length name)))
    (when (and (< start (length text) (+ start 7))
               (string= name text :end2 start)
               (every (lambda (character) (find character "0123456789")) (subseq text start))
               (or (= (length text) (1+ start)) (char/= (char text start) #\0)))
      (parse-integer text :start start))))

(defun %base64-value (character)
  (position character "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/"))

(defun %phc-octet-count (text)
  "How many octets TEXT, unpadded base64, stands for, or NIL when it is not the one form that
stands for them: another character, a length no octets give, or left-over bits that are set."
  (let ((length (length text)))
    (when (and (plusp length)
               (/= 1 (mod length 4))
               (every #'%base64-value text)
               (zerop (ldb (byte (mod (* 6 length) 8) 0)
                           (%base64-value (char text (1- length))))))
      (floor (* 6 length) 8))))

(defun %parse-phc (phc)
  "Five values, the memory, time and parallelism of PHC and the octets of its salt and tag, or
NIL when PHC is no Argon2id v=19 string."
  (let* ((fields (uiop:split-string phc :separator "$"))
         (parameters (and (= 6 (length fields))
                          (string= "" (first fields))
                          (string= "argon2id" (second fields))
                          (string= "v=19" (third fields))
                          (uiop:split-string (fourth fields) :separator ","))))
    (when (= 3 (length parameters))
      (let ((memory (%phc-number (first parameters) "m="))
            (time (%phc-number (second parameters) "t="))
            (parallelism (%phc-number (third parameters) "p="))
            (salt (%phc-octet-count (fifth fields)))
            (tag (%phc-octet-count (sixth fields))))
        (when (and memory time parallelism salt tag)
          (values memory time parallelism salt tag))))))

(defun phc-standing (phc)
  "How PHC, the text of a stored password hash, stands to the current profile:

  :CURRENT       Argon2id, v=19, m=65536, t=3, p=4, a salt of 16 to 64 octets, a tag of 32
  :OBSOLETE      another Argon2id v=19 string that libargon2 reads and that costs no more than
                 the current profile: m from 8 times p to 65536, t from 1 to 3, p from 1 to 4,
                 a salt of 8 to 64 octets, a tag of 16 to 64. A sign-in that verifies it
                 hashes the password again (PWD-03)
  :UNACCEPTABLE  anything else: no PHC string, another algorithm or version, a greater cost, a
                 parameter out of order or with a leading zero, padded or non-canonical base64

The greatest cost is bounded so that a stored row cannot ask libargon2 for memory beyond the
64 MiB for each slot that ADR 0015's memory rule counts. The base64 of a PHC string is the
standard alphabet without padding. PHC that is no string, NIL included, is a TYPE-ERROR
that does not hold it. It never signals for a text."
  (%require-unprinted phc 'string)
  (multiple-value-bind (memory time parallelism salt tag) (%parse-phc phc)
    (cond ((or (null memory) (> salt +phc-maximum-octets+) (> tag +phc-maximum-octets+))
           :unacceptable)
          ((and (= memory +argon2-memory-kib+) (= time +argon2-time-cost+)
                (= parallelism +argon2-parallelism+) (>= salt +argon2-salt-octets+)
                (= tag +argon2-tag-octets+))
           :current)
          ((%accepted-obsolete-profile? memory time parallelism salt tag) :obsolete)
          (t :unacceptable))))
