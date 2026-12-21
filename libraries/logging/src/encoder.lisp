(in-package #:konbini.lib.logging)

;;;; The encoder: an event in, one line of JSON out. Pure.

;;; The calendar. The date is computed from the day number alone (the
;;; days-from-civil algorithm of Howard Hinnant), so it cannot depend on a
;;; time zone or on the implementation's calendar functions.

(defun %civil-from-days (days)
  "Three values: the year, month (1 to 12) and day (1 to 31) of the proleptic
Gregorian date DAYS days after 1970-01-01. DAYS is a non-negative integer."
  (let* ((shifted (+ days 719468))
         (era (floor shifted 146097))
         (day-of-era (- shifted (* era 146097)))
         (year-of-era (floor (- (+ day-of-era (floor day-of-era 36524))
                                (+ (floor day-of-era 1460) (floor day-of-era 146096)))
                             365))
         (day-of-year (- day-of-era (- (+ (* 365 year-of-era) (floor year-of-era 4))
                                       (floor year-of-era 100))))
         (month-index (floor (+ (* 5 day-of-year) 2) 153))
         (day (1+ (- day-of-year (floor (+ (* 153 month-index) 2) 5))))
         (month (if (< month-index 10) (+ month-index 3) (- month-index 9)))
         (year (+ year-of-era (* era 400))))
    (values (if (<= month 2) (1+ year) year) month day)))

(defun format-rfc-3339 (time-ms)
  "TIME-MS, milliseconds since 1970-01-01T00:00:00Z, as an RFC 3339 time in
UTC with milliseconds: 0 gives \"1970-01-01T00:00:00.000Z\". Always 24
characters. TIME-MS is an integer from 0 to 253402300799999."
  (check-type time-ms (integer 0 253402300799999))
  (multiple-value-bind (days milliseconds-of-day) (floor time-ms 86400000)
    (multiple-value-bind (year month day) (%civil-from-days days)
      (multiple-value-bind (hour rest) (floor milliseconds-of-day 3600000)
        (multiple-value-bind (minute rest) (floor rest 60000)
          (multiple-value-bind (second millisecond) (floor rest 1000)
            (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.~3,'0DZ"
                    year month day hour minute second millisecond)))))))

;;; Strings. Jzon's writer escapes the characters below U+0020 and nothing
;;; else; it leaves U+007F to U+009F, U+2028, U+2029 and lone surrogates as they are,
;;; and it has no way to write a raw fragment. The escaping is written here,
;;; in the spelling jzon uses (short escapes, then \uXXXX in upper case).

(defun %escape-for (character)
  "The escape text for CHARACTER when a JSON string must not hold it as
itself, else NIL."
  (let ((code (char-code character)))
    (cond ((char= character #\") "\\\"")
          ((char= character #\\) "\\\\")
          ((char= character #\Backspace) "\\b")
          ((char= character #\Page) "\\f")
          ((char= character #\Newline) "\\n")
          ((char= character #\Return) "\\r")
          ((char= character #\Tab) "\\t")
          ((or (< code #x20) (<= #x7F code #x9F) (= code #x2028) (= code #x2029))
           (format nil "\\u~4,'0X" code))
          (t nil))))

(defun write-json-string! (string stream)
  "Write STRING to STREAM as a JSON string, with its quotes, escaped as
ENCODE-EVENT's documentation says."
  (write-char #\" stream)
  (map nil (lambda (character)
             (let ((escape (%escape-for character)))
               (cond (escape (write-string escape stream))
                     ((<= #xD800 (char-code character) #xDFFF)
                      (write-char (code-char #xFFFD) stream))
                     (t (write-char character stream)))))
       string)
  (write-char #\" stream))

(defun write-json-value! (value stream)
  "Write VALUE, an event field value, to STREAM as JSON."
  (etypecase value
    (string (write-json-string! value stream))
    (integer (format stream "~D" value))
    (keyword (ecase value
               (:true (write-string "true" stream))
               (:false (write-string "false" stream))
               (:null (write-string "null" stream))))))

(defun encode-event (event)
  "EVENT as one JSON object in a fresh string, with no newline anywhere in
it and none at its end.

The keys are, in order, \"time\" (FORMAT-RFC-3339 of the event's time),
\"level\" (its LEVEL-NAME), \"event\" (its code), then each field in the
event's order. A string value is a JSON string, an integer a JSON number
written in decimal with no exponent and no fraction, :TRUE, :FALSE and
:NULL are true, false and null. No space follows a colon or a comma.

In a string, every character below U+0020, U+007F to U+009F, U+2028 and U+2029 is
written as an escape, so a line break inside a value can never end the
line. A lone surrogate (U+D800 to U+DFFF) is written as U+FFFD, so the
line is always valid UTF-8 once encoded. Every other character is written
as itself, not as a \\u escape."
  (check-type event event)
  (with-output-to-string (out)
    (write-string "{\"time\":\"" out)
    (write-string (format-rfc-3339 (event-time-ms event)) out)
    (write-string "\",\"level\":\"" out)
    (write-string (level-name (event-level event)) out)
    (write-string "\",\"event\":\"" out)
    (write-string (event-code event) out)
    (write-char #\" out)
    (dolist (field (event-fields event))
      (write-char #\, out)
      (write-json-string! (car field) out)
      (write-char #\: out)
      (write-json-value! (cdr field) out))
    (write-char #\} out)))
