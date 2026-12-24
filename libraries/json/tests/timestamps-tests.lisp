(in-package #:konbini.lib.json.tests)

(defparameter *timestamps-minimum* -62167219200000
  "0000-01-01T00:00:00.000Z.")

(defparameter *timestamps-maximum* 253402300799999
  "9999-12-31T23:59:59.999Z.")

(defun timestamps-outcome (text)
  "The instant TEXT parses to, or :MALFORMED when it is refused."
  (handler-case (parse-wire-timestamp text)
    (wire-timestamp-malformed () :malformed)))

(defun timestamps-replace (text position character)
  "A copy of TEXT with the character at POSITION replaced by CHARACTER."
  (let ((copy (copy-seq text)))
    (setf (char copy position) character)
    copy))

(defparameter *timestamps-example* "2026-09-13T14:25:31.482+02:00"
  "A valid timestamp with an offset, 29 characters: positions 0-3 year, 5-6
month, 8-9 day, 11-12 hour, 14-15 minute, 17-18 second, 20-22 fraction,
24-25 offset hour, 27-28 offset minute.")

;;; FORMAT-WIRE-TIMESTAMP

(define-test format-gives-the-epoch-and-the-instant-before-it
  (is string= "1970-01-01T00:00:00.000Z" (format-wire-timestamp 0))
  (is string= "1969-12-31T23:59:59.999Z" (format-wire-timestamp -1))
  (is string= "1970-01-01T00:00:00.001Z" (format-wire-timestamp 1))
  (is string= "1970-01-02T00:00:00.000Z" (format-wire-timestamp 86400000)))

(define-test format-gives-the-example-of-the-record
  ;; 2026-09-13: 56 years from 1970 to 2026 hold 14 leap years (1972 to
  ;; 2024), so 56*365+14 = 20454 days to 2026-01-01; January to August hold
  ;; 31+28+31+30+31+30+31+31 = 243 days and the 13th is 12 more, so 20709
  ;; days = 1789257600 s. 14:25:31 is 51931 s. 1789309531 s and 482 ms.
  (is = 1789309531482 (+ (* 1000 (+ (* 20709 86400) (* 14 3600) (* 25 60) 31)) 482))
  (is string= "2026-09-13T14:25:31.482Z" (format-wire-timestamp 1789309531482)))

(define-test format-gives-known-leap-days-and-century-boundaries
  ;; 1970 to 2000 is 30 years with leap years 1972 to 1996 (7): 10957 days
  ;; to 2000-01-01 (946684800 s); 2000-02-29 is 31+28 = 59 days later.
  (is string= "2000-01-01T00:00:00.000Z" (format-wire-timestamp 946684800000))
  (is string= "2000-02-29T00:00:00.000Z" (format-wire-timestamp (* 86400000 (+ 10957 59))))
  (is string= "2000-03-01T00:00:00.000Z" (format-wire-timestamp (* 86400000 (+ 10957 60))))
  ;; 2000-03-01 is day 11017; 400 years are 146097 days.
  (is string= "2400-02-29T00:00:00.000Z" (format-wire-timestamp (* 86400000 (+ 11017 146097 -1))))
  (is string= "2400-03-01T00:00:00.000Z" (format-wire-timestamp (* 86400000 (+ 11017 146097))))
  ;; 2024-02-29 12:00 UTC is 1709208000 s.
  (is string= "2024-02-29T12:00:00.000Z" (format-wire-timestamp 1709208000000))
  ;; 1900-01-01 is 25567 days before the epoch; 1900-03-01 is 31+28 = 59
  ;; days later, and 1900 has no 29 February.
  (is string= "1900-03-01T00:00:00.000Z" (format-wire-timestamp (* 86400000 -25508)))
  (is string= "1900-02-28T00:00:00.000Z" (format-wire-timestamp (* 86400000 -25509)))
  ;; 2100-03-01 is 36 524 days after 2000-03-01 and 2100-02-28 the day before.
  (is string= "2100-03-01T00:00:00.000Z" (format-wire-timestamp (* 86400000 (+ 11017 36524))))
  (is string= "2100-02-28T00:00:00.000Z" (format-wire-timestamp (* 86400000 (+ 11017 36524 -1)))))

(define-test format-gives-the-two-ends-of-the-accepted-range
  (is string= "0000-01-01T00:00:00.000Z" (format-wire-timestamp *timestamps-minimum*))
  (is string= "0000-01-01T00:00:00.001Z" (format-wire-timestamp (1+ *timestamps-minimum*)))
  (is string= "9999-12-31T23:59:59.999Z" (format-wire-timestamp *timestamps-maximum*))
  (is string= "9999-12-31T23:59:59.998Z" (format-wire-timestamp (1- *timestamps-maximum*))))

(define-test format-refuses-what-is-not-an-instant-in-range
  (dolist (value (list (1- *timestamps-minimum*) (1+ *timestamps-maximum*)
                       (expt 10 20) (- (expt 10 20)) 1.5d0 1.0d0 1/2 nil "0" 'zero '(0) #(0)))
    (fail (format-wire-timestamp value) 'type-error)))

(define-test format-answers-a-fresh-string-of-24-characters
  (let ((first (format-wire-timestamp 0))
        (second (format-wire-timestamp 0)))
    (is = 24 (length first))
    (false (eq first second))
    (true (typep first 'simple-string))))

(define-test format-keeps-every-instant-in-the-exact-shape
  (true (check-property
         "format-wire-timestamp shape"
         (gen-integer *timestamps-minimum* *timestamps-maximum*)
         (lambda (instant)
           (let ((text (format-wire-timestamp instant)))
             (and (= 24 (length text))
                  (every (lambda (position)
                           (char<= #\0 (char text position) #\9))
                         '(0 1 2 3 5 6 8 9 11 12 14 15 17 18 20 21 22))
                  (char= #\- (char text 4)) (char= #\- (char text 7))
                  (char= #\T (char text 10)) (char= #\: (char text 13))
                  (char= #\: (char text 16)) (char= #\. (char text 19))
                  (char= #\Z (char text 23))))))))

(define-test format-and-parse-are-inverse-over-the-whole-range
  (true (check-property
         "parse-wire-timestamp of format-wire-timestamp"
         (gen-integer *timestamps-minimum* *timestamps-maximum*)
         (lambda (instant)
           (eql instant (parse-wire-timestamp (format-wire-timestamp instant))))
         :cases 1000))
  (true (check-property
         "parse-wire-timestamp of format-wire-timestamp near the epoch"
         (gen-integer -100000000000 100000000000)
         (lambda (instant)
           (eql instant (parse-wire-timestamp (format-wire-timestamp instant))))
         :cases 1000))
  (dolist (instant (list *timestamps-minimum* (1+ *timestamps-minimum*) -1 0 1
                         (1- *timestamps-maximum*) *timestamps-maximum*))
    (is = instant (parse-wire-timestamp (format-wire-timestamp instant)))))

(define-test formatting-is-strictly-increasing-and-sorts-like-the-integers
  (true (check-property
         "format-wire-timestamp order"
         (gen-tuple (gen-integer *timestamps-minimum* (1- *timestamps-maximum*))
                    (gen-integer 1 1000000000000))
         (lambda (items)
           (destructuring-bind (low step) items
             (let ((high (min *timestamps-maximum* (+ low step))))
               (and (string< (format-wire-timestamp low) (format-wire-timestamp high))
                    (not (string< (format-wire-timestamp high) (format-wire-timestamp low)))))))
         :cases 500)))

(define-test every-midnight-from-1899-to-2401-formats-in-order-and-round-trips
  ;; The day count of the loop is the independent witness: the failing
  ;; days are listed, and there are none.
  (let ((previous nil) (days 0) (failing '()))
    (do ((instant (* 86400000 -25568) (+ instant 86400000)))
        ((> instant (* 86400000 157500)))
      (let ((text (format-wire-timestamp instant)))
        (unless (and (eql instant (parse-wire-timestamp text))
                     (or (null previous) (string< previous text)))
          (push instant failing))
        (setf previous text)
        (incf days)))
    (is equal '() failing)
    (is = 183069 days)))

;;; PARSE-WIRE-TIMESTAMP

(define-test parse-reads-the-forms-of-the-record
  (is = 1789309531482 (parse-wire-timestamp "2026-09-13T14:25:31.482Z"))
  (is = 1789309531482 (parse-wire-timestamp "2026-09-13T16:25:31.482+02:00"))
  (is = 0 (parse-wire-timestamp "1970-01-01T00:00:00Z"))
  (is = 0 (parse-wire-timestamp "1970-01-01T00:00:00.000Z"))
  (is = -1 (parse-wire-timestamp "1969-12-31T23:59:59.999Z"))
  (is = 1789309531000 (parse-wire-timestamp "2026-09-13T14:25:31Z"))
  (is = 1789309531482 (parse-wire-timestamp "2026-09-13t14:25:31.482z")))

(define-test parse-moves-the-offset-into-utc
  (is = 1789309531482 (parse-wire-timestamp "2026-09-13T16:25:31.482+02:00"))
  ;; 14:25:31Z is 08:55:31 at -05:30.
  (is = 1789309531482 (parse-wire-timestamp "2026-09-13T08:55:31.482-05:30"))
  (is = 1789309531482 (parse-wire-timestamp "2026-09-13T14:25:31.482-00:00"))
  (is = 1789309531482 (parse-wire-timestamp "2026-09-13T14:25:31.482+00:00"))
  ;; A day later at +23:59 is 24 hours less 1 minute earlier in UTC.
  (is = (+ 1789309531482 86400000 -86340000)
      (parse-wire-timestamp "2026-09-14T14:25:31.482+23:59")))

(define-test parse-moves-the-date-across-month-and-year-ends-with-an-offset
  (is = 0 (parse-wire-timestamp "1970-01-01T01:00:00+01:00"))
  (is = 0 (parse-wire-timestamp "1969-12-31T19:00:00-05:00"))
  (is = (parse-wire-timestamp "2024-03-01T00:00:00Z")
      (parse-wire-timestamp "2024-02-29T23:30:00-00:30"))
  (is = (parse-wire-timestamp "2023-03-01T00:00:00Z")
      (parse-wire-timestamp "2023-02-28T23:30:00-00:30")))

(define-test parse-accepts-the-leap-days-that-exist
  (is = 951782400000 (parse-wire-timestamp "2000-02-29T00:00:00Z"))
  (is = 1709208000000 (parse-wire-timestamp "2024-02-29T12:00:00Z"))
  (is = (* 86400000 (+ 11017 146097 -1)) (parse-wire-timestamp "2400-02-29T00:00:00Z")))

(define-test parse-refuses-the-dates-that-do-not-exist
  (dolist (text '("1900-02-29T00:00:00Z" "2100-02-29T00:00:00Z" "2023-02-29T00:00:00Z"
                  "2026-02-30T00:00:00Z" "2026-04-31T00:00:00Z" "2026-06-31T00:00:00Z"
                  "2026-09-31T00:00:00Z" "2026-11-31T00:00:00Z"
                  "2026-00-10T00:00:00Z" "2026-13-10T00:00:00Z" "2026-09-00T00:00:00Z"
                  "2026-01-32T00:00:00Z" "2026-09-99T00:00:00Z"))
    (is eq :malformed (timestamps-outcome text))))

(define-test parse-accepts-the-last-day-of-each-month-and-refuses-the-next
  (mapc (lambda (entry)
          (destructuring-bind (month common leap) entry
            (let ((common-text (format nil "2023-~2,'0D-~2,'0DT00:00:00Z" month common))
                  (leap-text (format nil "2024-~2,'0D-~2,'0DT00:00:00Z" month leap))
                  (past-common (format nil "2023-~2,'0D-~2,'0DT00:00:00Z" month (1+ common)))
                  (past-leap (format nil "2024-~2,'0D-~2,'0DT00:00:00Z" month (1+ leap))))
              (is eq t (integerp (timestamps-outcome common-text)))
              (is eq t (integerp (timestamps-outcome leap-text)))
              (is eq :malformed (timestamps-outcome past-common))
              (is eq :malformed (timestamps-outcome past-leap)))))
        '((1 31 31) (2 28 29) (3 31 31) (4 30 30) (5 31 31) (6 30 30)
          (7 31 31) (8 31 31) (9 30 30) (10 31 31) (11 30 30) (12 31 31))))

(define-test parse-refuses-times-and-offsets-out-of-range
  (dolist (text '("2026-09-13T24:00:00Z" "2026-09-13T00:60:00Z" "2026-09-13T00:00:60Z"
                  "2026-09-13T00:00:61Z" "2026-09-13T23:59:60Z"
                  "2026-09-13T00:00:00+24:00" "2026-09-13T00:00:00-24:00"
                  "2026-09-13T00:00:00+00:60" "2026-09-13T00:00:00-23:60"
                  "2026-09-13T99:00:00Z"))
    (is eq :malformed (timestamps-outcome text)))
  (dolist (text '("2026-09-13T23:59:59Z" "2026-09-13T00:00:00+23:59" "2026-09-13T00:00:00-23:59"))
    (true (integerp (timestamps-outcome text)))))

(define-test parse-refuses-an-offset-that-is-missing-or-in-another-form
  (dolist (text '("2026-09-13T14:25:31" "2026-09-13T14:25:31.482"
                  "2026-09-13T14:25:31+0200" "2026-09-13T14:25:31+02"
                  "2026-09-13T14:25:31-0530" "2026-09-13T14:25:31Z+00:00"
                  "2026-09-13T14:25:31+00:00Z" "2026-09-13T14:25:31ZZ"
                  "2026-09-13T14:25:31+" "2026-09-13T14:25:31+2:00"
                  "2026-09-13T14:25:31+02:0" "2026-09-13T14:25:31+02:000"
                  "2026-09-13T14:25:31+02-00" "2026-09-13T14:25:31 02:00"
                  "2026-09-13T14:25:31*02:00" "2026-09-13T14:25:31 Z"
                  "2026-09-13T14:25:31.482 Z" "2026-09-13T14:25:31.482UTC"
                  "2026-09-13T14:25:31.482z "))
    (is eq :malformed (timestamps-outcome text))))

(define-test parse-reads-fractions-by-truncating
  (flet ((fraction (digits)
           (parse-wire-timestamp (format nil "2026-09-13T14:25:31.~AZ" digits))))
    (is = 1789309531400 (fraction "4"))
    (is = 1789309531480 (fraction "48"))
    (is = 1789309531482 (fraction "482"))
    (is = 1789309531482 (fraction "4829"))
    (is = 1789309531482 (fraction "482999999"))
    (is = 1789309531482 (fraction "482999999999999999999999999999"))
    (is = 1789309531009 (fraction "009"))
    (is = 1789309531000 (fraction "0004"))
    (is = 1789309531000 (fraction "0000000000000000000000000000000")))
  (is = (parse-wire-timestamp "2026-09-13T14:25:59.999Z")
      (parse-wire-timestamp "2026-09-13T14:25:59.9999Z"))
  (is = 1789309559999 (parse-wire-timestamp "2026-09-13T14:25:59.99999999999999999999999999999Z"))
  (is = 999 (parse-wire-timestamp "1970-01-01T00:00:00.9999999Z"))
  (is = -1 (parse-wire-timestamp "1969-12-31T23:59:59.9999Z")))

(define-test parse-refuses-a-fraction-without-digits-or-with-other-marks
  (dolist (text '("2026-09-13T14:25:31.Z" "2026-09-13T14:25:31.+02:00"
                  "2026-09-13T14:25:31,482Z" "2026-09-13T14:25:31..482Z"
                  "2026-09-13T14:25:31.4.82Z" "2026-09-13T14:25:31.48 2Z"
                  "2026-09-13T14:25:31.48e2Z" "2026-09-13T14:25:31.-482Z"
                  "2026-09-13T14:25:31.482.Z"))
    (is eq :malformed (timestamps-outcome text))))

(define-test parse-refuses-other-separators-case-and-white-space
  (dolist (text '("2026-09-13 14:25:31Z" "2026-09-13_14:25:31Z" "2026-09-13T14:25:31z "
                  " 2026-09-13T14:25:31Z" "2026-09-13T14:25:31Z "
                  "2026-09-13T14:25:31Z\\n"
                  "2026/09/13T14:25:31Z" "2026-09/13T14:25:31Z" "2026-0913T14:25:31Z"
                  "20260913T142531Z" "2026-09-13T14.25.31Z" "2026-09-13T14:25-31Z"
                  "2026-09-13T1425:31Z" "2026-09-13T14:2531Z"
                  "2026-09-13T14:25:31" "2026-09-13" "2026-09-13T" "2026-09-13T14:25Z"
                  "2026-09-13T14Z" "T14:25:31Z" "Z" "2026" "x2026-09-13T14:25:31Z"
                  "2026-09-13T14:25:31Zx" "2026-09-13T14:25:31ZT"))
    (is eq :malformed (timestamps-outcome text)))
  (is eq :malformed (timestamps-outcome (format nil "~C2026-09-13T14:25:31Z" #\Newline)))
  (is eq :malformed (timestamps-outcome (format nil "2026-09-13T14:25:31Z~C" #\Newline)))
  (is eq :malformed (timestamps-outcome (format nil "2026-09-13T14:25:31Z~C" #\Tab))))

(define-test parse-refuses-the-empty-string-and-short-prefixes
  (is eq :malformed (timestamps-outcome ""))
  (let ((valid "2026-09-13T14:25:31.482+02:00"))
    (dotimes (length 29)
      (is eq :malformed (timestamps-outcome (subseq valid 0 length))))
    (is = 1789302331482 (parse-wire-timestamp valid))))

(define-test parse-refuses-a-signed-or-longer-or-shorter-year
  (dolist (text '("+2026-09-13T14:25:31Z" "-2026-09-13T14:25:31Z"
                  "+026-09-13T14:25:31Z" "-001-09-13T14:25:31Z"
                  "02026-09-13T14:25:31Z" "12026-09-13T14:25:31Z"
                  "226-09-13T14:25:31Z" "26-09-13T14:25:31Z"
                  "2026-9-13T14:25:31Z" "2026-09-3T14:25:31Z"
                  "2026-009-13T14:25:31Z" "2026-09-013T14:25:31Z"
                  "2026-09-13T4:25:31Z" "2026-09-13T014:25:31Z"
                  "2026-09-13T14:5:31Z" "2026-09-13T14:25:1Z"
                  "2026-09-13T14:25:031Z"))
    (is eq :malformed (timestamps-outcome text))))

(define-test parse-accepts-the-years-0000-and-9999
  (is = *timestamps-minimum* (parse-wire-timestamp "0000-01-01T00:00:00Z"))
  (is = *timestamps-maximum* (parse-wire-timestamp "9999-12-31T23:59:59.999Z"))
  (is string= "0000-02-29T00:00:00.000Z"
      (format-wire-timestamp (parse-wire-timestamp "0000-02-29T00:00:00Z"))
      "Year 0 is a leap year."))

(define-test parse-refuses-an-offset-that-moves-the-instant-out-of-range
  (is eq :malformed (timestamps-outcome "0000-01-01T00:00:00+01:00"))
  (is eq :malformed (timestamps-outcome "0000-01-01T00:00:00.999+00:01"))
  (is eq :malformed (timestamps-outcome "0000-01-01T00:00:00+23:59"))
  (is eq :malformed (timestamps-outcome "0000-01-01T23:58:59+23:59"))
  (is eq :malformed (timestamps-outcome "9999-12-31T23:59:59.999-00:01"))
  (is eq :malformed (timestamps-outcome "9999-12-31T23:59:59.999-23:59"))
  (is eq :malformed (timestamps-outcome "9999-12-31T23:59:59.999-00:00x")))

(define-test parse-accepts-the-nearest-instants-inside-the-range
  (is = *timestamps-minimum* (parse-wire-timestamp "0000-01-01T01:00:00+01:00"))
  (is = (+ *timestamps-minimum* 60000) (parse-wire-timestamp "0000-01-01T00:00:00-00:01"))
  (is = *timestamps-minimum* (parse-wire-timestamp "0000-01-01T00:00:00+00:00"))
  (is = *timestamps-minimum* (parse-wire-timestamp "0000-01-01T00:00:00-00:00"))
  (is = (+ *timestamps-minimum* 1) (parse-wire-timestamp "0000-01-01T00:00:00.001Z"))
  (is = (- *timestamps-maximum* 60000) (parse-wire-timestamp "9999-12-31T23:59:59.999+00:01"))
  (is = (- *timestamps-maximum* 1) (parse-wire-timestamp "9999-12-31T23:59:59.998Z"))
  (is = *timestamps-maximum* (parse-wire-timestamp "9999-12-31T23:59:59.999+00:00"))
  (is eq :malformed (timestamps-outcome "10000-01-01T00:00:00.000+00:00")))

(define-test parse-refuses-a-digit-of-another-script-in-every-field
  (dolist (replacement (list (code-char #x660) (code-char #x6f0) (code-char #xff11)
                             (code-char #x966)))
    (dolist (position '(0 1 2 3 5 6 8 9 11 12 14 15 17 18 20 21 22 24 25 27 28))
      (is eq :malformed
          (timestamps-outcome (timestamps-replace *timestamps-example* position replacement)))))
  (is eq :malformed (timestamps-outcome (timestamps-replace "2026-09-13T14:25:31Z" 0 (code-char #x660))))
  (is = 1789302331482 (parse-wire-timestamp *timestamps-example*)
      "Only the replacement made the text refused."))

(define-test parse-refuses-a-character-next-to-each-digit-range
  (dolist (character (list #\/ #\: #\a #\Space #\+ #\- (code-char 0) (code-char 128)))
    (dolist (position '(0 3 5 6 8 9 11 12 14 15 17 18 20 22 24 25 27 28))
      (is eq :malformed
          (timestamps-outcome (timestamps-replace *timestamps-example* position character))))))

(define-test parse-takes-any-kind-of-string-and-changes-none
  (let* ((text "2026-09-13T14:25:31.482Z")
         (base (coerce text 'simple-base-string))
         (padded (make-array 40 :element-type 'character :fill-pointer 24
                                :initial-element #\x))
         (short (make-array 40 :element-type 'character :fill-pointer 23
                               :initial-element #\x))
         (adjustable (make-array 24 :element-type 'character :adjustable t
                                    :initial-contents text))
         (underlying (make-array 30 :element-type 'character :initial-element #\!))
         (displaced (make-array 24 :element-type 'character :displaced-to underlying
                                   :displaced-index-offset 3)))
    (replace padded text)
    (replace short text)
    (replace underlying text :start1 3)
    (let ((padded-before (copy-seq padded))
          (underlying-before (copy-seq underlying)))
      (is = 1789309531482 (parse-wire-timestamp base))
      (is = 1789309531482 (parse-wire-timestamp padded))
      (is eq :malformed (timestamps-outcome short))
      (is = 1789309531482 (parse-wire-timestamp adjustable))
      (is = 1789309531482 (parse-wire-timestamp displaced))
      (is = 24 (fill-pointer padded))
      (is string= padded-before padded)
      (is string= underlying-before underlying)
      (is string= text base)
      (is string= text adjustable))))

(define-test parse-refuses-what-is-not-a-string-with-a-type-error
  (dolist (value (list nil t 'abc :abc 1 1.5d0 #\a '() '("2026-09-13T14:25:31Z")
                       (vector #\2 #\0) (make-array 3 :element-type 'bit :initial-element 0)
                       (make-array 20 :element-type '(unsigned-byte 8) :initial-element 48)
                       (make-hash-table)))
    (fail (parse-wire-timestamp value) 'type-error)))

(define-test the-refusal-carries-nothing-of-the-text
  (let ((condition (handler-case (parse-wire-timestamp "secret-ish nonsense")
                     (wire-timestamp-malformed (condition) condition))))
    (true (typep condition 'wire-timestamp-malformed))
    (true (typep condition 'error))
    (is string= "The string is not an RFC 3339 timestamp with an offset."
        (princ-to-string condition))))

(define-test an-offset-gives-the-same-instant-as-the-utc-text
  (let ((signed 0) (unsigned 0))
    (true (check-property
           "offset text equals Z text"
           (gen-tuple (gen-integer (+ *timestamps-minimum* 86400000)
                                   (- *timestamps-maximum* 86400000))
                      (gen-choice '(#\+ #\-))
                      (gen-integer 0 23) (gen-integer 0 59)
                      (gen-choice '(#\T #\t)))
           (lambda (items)
             (destructuring-bind (instant sign hours minutes t-char) items
               (let* ((offset-milliseconds (* (if (char= sign #\+) 1 -1)
                                              (+ (* hours 3600000) (* minutes 60000))))
                      (local (format-wire-timestamp (+ instant offset-milliseconds)))
                      (text (format nil "~A~C~A~C~2,'0D:~2,'0D"
                                    (subseq local 0 10) t-char (subseq local 11 23)
                                    sign hours minutes)))
                 (if (char= sign #\+) (incf signed) (incf unsigned))
                 (eql instant (parse-wire-timestamp text)))))
           :cases 1000))
    (true (> signed 100))
    (true (> unsigned 100))))

(define-test parse-answers-an-integer-in-range-or-a-malformed-condition-and-nothing-else
  (let ((accepted 0) (refused 0))
    (flet ((check (text)
             (let ((outcome (timestamps-outcome text)))
               (if (eq outcome :malformed)
                   (progn (incf refused) t)
                   (progn (incf accepted)
                          (and (integerp outcome)
                               (<= *timestamps-minimum* outcome *timestamps-maximum*)))))))
      (true (check-property
             "random strings"
             (gen-list (gen-choice (coerce "0123456789-T:.Zz+ t" 'list)) 32)
             (lambda (characters) (check (coerce characters 'string)))
             :cases 1000))
      (true (check-property
             "one-character mutations of a valid timestamp"
             (gen-tuple (gen-integer *timestamps-minimum* *timestamps-maximum*)
                        (gen-integer 0 27)
                        (gen-choice (coerce "0123456789-T:.Zz+ tX" 'list))
                        (gen-choice '(:z :offset)))
             (lambda (items)
               (destructuring-bind (instant position character form) items
                 (let ((valid (if (eq form :z)
                                  (format-wire-timestamp instant)
                                  (format nil "~A+02:00" (subseq (format-wire-timestamp instant) 0 23)))))
                   (check (timestamps-replace valid (min position (1- (length valid))) character)))))
             :cases 2000)))
    (true (> accepted 100))
    (true (> refused 100))))

(define-test an-offset-is-refused-one-millisecond-outside-each-end-and-accepted-at-it
  (is eq :malformed (timestamps-outcome "9999-12-31T23:59:00.000-00:01"))
  (is eq :malformed (timestamps-outcome "0000-01-01T00:00:59.999+00:01"))
  (is = *timestamps-maximum* (parse-wire-timestamp "9999-12-31T23:58:59.999-00:01"))
  (is = *timestamps-minimum* (parse-wire-timestamp "0000-01-01T00:01:00.000+00:01")))
