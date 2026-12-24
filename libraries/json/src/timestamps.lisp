(in-package #:konbini.lib.json)

;;;; RFC 3339 timestamps for the wire (ADR 0003, "Timestamps and dates").
;;;; An instant is an integer: milliseconds since 1970-01-01T00:00:00Z, not
;;;; counting leap seconds. The log encoder and the backup manifest keep
;;;; their own formatters.

(define-condition wire-timestamp-malformed (error)
  ()
  (:documentation "A string given to PARSE-WIRE-TIMESTAMP is not a
timestamp it accepts. It carries nothing of the string.")
  (:report (lambda (condition stream)
             (declare (ignore condition))
             (format stream "The string is not an RFC 3339 timestamp with an offset."))))

;;; The calendar: days since 1970-01-01 and civil dates, after Howard
;;; Hinnant's days_from_civil and civil_from_days, on integers only.

(defconstant +%minimum-instant+ -62167219200000
  "0000-01-01T00:00:00.000Z in milliseconds since the Unix epoch.")

(defconstant +%maximum-instant+ 253402300799999
  "9999-12-31T23:59:59.999Z in milliseconds since the Unix epoch.")

(defun %leap-year? (year)
  "True when YEAR is a leap year of the proleptic Gregorian calendar."
  (and (zerop (mod year 4))
       (or (plusp (mod year 100)) (zerop (mod year 400)))))

(defun %days-in-month (year month)
  "The number of days of MONTH, 1 to 12, in YEAR."
  (case month
    (2 (if (%leap-year? year) 29 28))
    ((4 6 9 11) 30)
    (t 31)))

(defun %days-from-civil (year month day)
  "The days from 1970-01-01 to the existing date YEAR-MONTH-DAY."
  (let* ((shifted-year (if (<= month 2) (1- year) year))
         (era (floor shifted-year 400))
         (year-of-era (- shifted-year (* era 400)))
         (day-of-year (+ (floor (+ (* 153 (+ month (if (> month 2) -3 9))) 2) 5)
                         (1- day)))
         (day-of-era (+ (* year-of-era 365) (floor year-of-era 4)
                        (- (floor year-of-era 100)) day-of-year)))
    (+ (* era 146097) day-of-era -719468)))

(defun %civil-from-days (days)
  "The year, month and day, as three values, that DAYS days from
1970-01-01 fall on."
  (let* ((shifted (+ days 719468))
         (era (floor shifted 146097))
         (day-of-era (- shifted (* era 146097)))
         (year-of-era (floor (- (+ day-of-era (floor day-of-era 36524))
                                (floor day-of-era 1460) (floor day-of-era 146096))
                             365))
         (day-of-year (- day-of-era (+ (* 365 year-of-era) (floor year-of-era 4)
                                       (- (floor year-of-era 100)))))
         (month-index (floor (+ (* 5 day-of-year) 2) 153))
         (day (1+ (- day-of-year (floor (+ (* 153 month-index) 2) 5))))
         (month (if (< month-index 10) (+ month-index 3) (- month-index 9))))
    (values (+ year-of-era (* era 400) (if (<= month 2) 1 0)) month day)))

(defun %put-digits! (string start count value)
  "Write VALUE as COUNT ASCII decimal digits, zero padded, into STRING from
START. STRING is one the caller allocated; VALUE fits in COUNT digits."
  (dotimes (index count string)
    (multiple-value-bind (rest digit) (floor value 10)
      (setf (char string (+ start (- count index 1))) (code-char (+ 48 digit))
            value rest))))

(defun %digit-value (character)
  "The value of CHARACTER as an ASCII decimal digit, or NIL. A digit of
another script is no digit here: DIGIT-CHAR-P would accept it."
  (and (char<= #\0 character #\9) (- (char-code character) 48)))

(defun %read-digits (text start count)
  "The number that the COUNT characters of TEXT from START spell, or NIL
when TEXT ends before them or one of them is not an ASCII digit."
  (and (<= (+ start count) (length text))
       (labels ((next (position number)
                  (if (= position (+ start count))
                      number
                      (let ((value (%digit-value (char text position))))
                        (and value (next (1+ position) (+ (* number 10) value)))))))
         (next start 0))))

(defun %character-at? (text position &rest characters)
  "True when TEXT has a character at POSITION and it is one of CHARACTERS."
  (and (< position (length text))
       (member (char text position) characters)
       t))

(defun %fraction (text start)
  "Read the fraction digits of TEXT from START, at least one. Answer the
position after the last digit and the milliseconds, the first three digits
padded with zeros and the others dropped, as two values; NIL when no digit
is there."
  (labels ((next (position milliseconds)
             (let ((value (and (< position (length text))
                               (%digit-value (char text position)))))
               (cond (value
                      (next (1+ position)
                            (if (< (- position start) 3)
                                (+ milliseconds (* value (expt 10 (- 2 (- position start)))))
                                milliseconds)))
                     ((= position start) nil)
                     (t (values position milliseconds))))))
    (next start 0)))

(defun %offset-seconds (text start)
  "The offset that is all of TEXT from START, in seconds east of UTC, or
NIL when what is there is not Z, z, or a sign and hh:mm in range."
  (cond ((and (= (length text) (1+ start)) (%character-at? text start #\Z #\z)) 0)
        ((and (= (length text) (+ start 6))
              (%character-at? text start #\+ #\-)
              (%character-at? text (+ start 3) #\:))
         (let ((hours (%read-digits text (+ start 1) 2))
               (minutes (%read-digits text (+ start 4) 2)))
           (and hours minutes (<= hours 23) (<= minutes 59)
                (* (if (char= #\- (char text start)) -1 1)
                   (+ (* hours 3600) (* minutes 60))))))))

(defun format-wire-timestamp (unix-milliseconds)
  "A fresh string for the instant UNIX-MILLISECONDS in the one form
responses use: UTC, uppercase T and Z, and exactly three fraction digits,
\"2026-09-13T14:25:31.482Z\". 0 is \"1970-01-01T00:00:00.000Z\".

UNIX-MILLISECONDS is an integer from -62167219200000
\(0000-01-01T00:00:00.000Z) to 253402300799999 (9999-12-31T23:59:59.999Z);
anything else is a TYPE-ERROR (by CHECK-TYPE). The calendar is the
proleptic Gregorian one: 2000 and 2400 are leap years, 1900 and 2100 are
not."
  (check-type unix-milliseconds (integer #.+%minimum-instant+ #.+%maximum-instant+))
  (multiple-value-bind (days milliseconds-of-day) (floor unix-milliseconds 86400000)
    (multiple-value-bind (year month day) (%civil-from-days days)
      (multiple-value-bind (seconds-of-day milliseconds) (floor milliseconds-of-day 1000)
        (multiple-value-bind (hour rest) (floor seconds-of-day 3600)
          (multiple-value-bind (minute second) (floor rest 60)
            (let ((result (make-string 24 :initial-element #\-)))
              (%put-digits! result 0 4 year)
              (%put-digits! result 5 2 month)
              (%put-digits! result 8 2 day)
              (setf (char result 10) #\T)
              (%put-digits! result 11 2 hour)
              (setf (char result 13) #\:)
              (%put-digits! result 14 2 minute)
              (setf (char result 16) #\:)
              (%put-digits! result 17 2 second)
              (setf (char result 19) #\.)
              (%put-digits! result 20 3 milliseconds)
              (setf (char result 23) #\Z)
              result)))))))

(defun parse-wire-timestamp (text)
  "The instant, in milliseconds since the Unix epoch, of the RFC 3339
timestamp TEXT. TEXT that is not a string is a TYPE-ERROR (by CHECK-TYPE);
a string that is not accepted signals WIRE-TIMESTAMP-MALFORMED.

Accepted, and nothing else:

  YYYY-MM-DD T hh:mm:ss [. digits] offset

  - four, two and two ASCII digits for the date, which must exist: month
    01 to 12, and a day the month has in that year (02-29 only in a leap
    year).
  - T or t between date and time. A space is not accepted.
  - hh 00 to 23, mm 00 to 59, ss 00 to 59. A leap second, ss 60, is
    refused.
  - an optional fraction: a full stop and one or more ASCII digits.
    Digits after the third are dropped, not rounded: .4829 is 482
    milliseconds, .4 is 400.
  - an offset, which is required: Z or z, or a sign and hh:mm with hh 00
    to 23 and mm 00 to 59. The instant is normalized to UTC, so
    2026-09-13T16:25:31+02:00 and 2026-09-13T14:25:31Z are the same
    integer. -00:00 is read as UTC.

Only ASCII digits count as digits; a digit of another script is refused.
Leading or trailing white space is refused. An instant that the offset
moves before 0000-01-01T00:00:00.000Z or after 9999-12-31T23:59:59.999Z is
refused too (0000-01-01T00:00:00+01:00 is one), so FORMAT-WIRE-TIMESTAMP
accepts every value this function returns."
  (check-type text string)
  (flet ((refuse () (error 'wire-timestamp-malformed)))
    (let ((year (%read-digits text 0 4))
          (month (%read-digits text 5 2))
          (day (%read-digits text 8 2))
          (hour (%read-digits text 11 2))
          (minute (%read-digits text 14 2))
          (second (%read-digits text 17 2)))
      (unless (and year month day hour minute second
                   (%character-at? text 4 #\-)
                   (%character-at? text 7 #\-)
                   (%character-at? text 10 #\T #\t)
                   (%character-at? text 13 #\:)
                   (%character-at? text 16 #\:)
                   (<= 1 month 12)
                   (<= 1 day (%days-in-month year month))
                   (<= hour 23) (<= minute 59) (<= second 59))
        (refuse))
      (multiple-value-bind (offset-start milliseconds)
          (if (%character-at? text 19 #\.)
              (%fraction text 20)
              (values 19 0))
        (unless offset-start (refuse))
        (let* ((offset (or (%offset-seconds text offset-start) (refuse)))
               (instant (+ (* 1000 (- (+ (* 86400 (%days-from-civil year month day))
                                         (* 3600 hour) (* 60 minute) second)
                                      offset))
                           milliseconds)))
          (if (<= +%minimum-instant+ instant +%maximum-instant+)
              instant
              (refuse)))))))
