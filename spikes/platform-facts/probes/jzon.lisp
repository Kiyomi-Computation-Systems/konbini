;;;; Jzon: can a JSON number's text be read exactly, and a decimal written
;;;; exactly, as ADR 0013's coordinates need?

(asdf:load-system "com.inuoe.jzon")
(in-package #:platform-facts)

(section (format nil "Jzon decimals (~A)" (machine)))

(defun parsed-type (text)
  (let ((value (com.inuoe.jzon:parse text)))
    (list value (type-of value))))

(section "What PARSE returns for a coordinate")
(defparameter *plain*
  (mapcar (lambda (text) (observe text (parsed-type text)))
          '("40.712776" "-74.005974" "0.1" "40.7127760" "1e2" "40" "179.999999"
            "0.30000000000000004" "40.7127761234567890123")))

(section "Does the parsed double keep six fractional digits?")
;;; A double has about 15.9 significant digits; a coordinate needs at most 9.
;;; Every microdegree value from text, to double, to rounded integer.
(defun survives-double? (microdegrees)
  (let* ((text (format nil "~:[~;-~]~D.~6,'0D" (minusp microdegrees)
                       (floor (abs microdegrees) 1000000)
                       (mod (abs microdegrees) 1000000)))
         (double (com.inuoe.jzon:parse text)))
    (= microdegrees (round (* (rational double) 1000000)))))

(defparameter *sample*
  (let ((state (sb-ext:seed-random-state 20261220)))
    (cons -180000000
          (cons 180000000
                (map 'list (lambda (ignored) (declare (ignore ignored))
                             (- (random 360000001 state) 180000000))
                     (make-list 200000))))))
(observe "microdegree values tried" (length *sample*))
(defparameter *lost* (remove-if #'survives-double? *sample*))
(observe "values that did not survive text -> double -> round" (length *lost*))

(section "What the double cannot tell us")
;;; ADR 0013 rejects trailing zeros beyond six digits, exponent forms and a
;;; seventh digit. A double has forgotten all three.
(observe "40.7127760 and 40.712776 parse equal"
         (= (com.inuoe.jzon:parse "40.7127760") (com.inuoe.jzon:parse "40.712776")))
(observe "4.0712776e1 and 40.712776 parse equal"
         (= (com.inuoe.jzon:parse "4.0712776e1") (com.inuoe.jzon:parse "40.712776")))
(observe "40.7127764 (seven digits) parses without complaint"
         (com.inuoe.jzon:parse "40.7127764"))

(section "Can the parser hand over the number's text?")
(observe "exported symbols that mention number, float, decimal or raw"
         (let ((names '()))
           (do-external-symbols (symbol '#:com.inuoe.jzon)
             (when (some (lambda (word) (search word (symbol-name symbol)))
                         '("NUMBER" "FLOAT" "DECIMAL" "RAW" "PARSE"))
               (push symbol names)))
           (sort names #'string<)))
(observe "PARSE lambda list" (sb-introspect:function-lambda-list #'com.inuoe.jzon:parse))
;;; The streaming parser reports each token. Does it give the text of a number?
(defparameter *events*
  (com.inuoe.jzon:with-parser (parser "{\"latitude\": 40.7127760}")
    (serapeum:nlet next ((events '()))
      (multiple-value-bind (event value) (com.inuoe.jzon:parse-next parser)
        (if (null event)
            (nreverse events)
            (next (cons (list event value) events)))))))
(observe "PARSE-NEXT events for {\"latitude\": 40.7127760}" *events*)

(section "Writing a decimal exactly")
(observe "STRINGIFY of the double 40.712776d0" (com.inuoe.jzon:stringify 40.712776d0))
(observe "STRINGIFY of the double 40.5d0" (com.inuoe.jzon:stringify 40.5d0))
(observe "STRINGIFY of the double 1d-7" (com.inuoe.jzon:stringify 1d-7))
(observe "STRINGIFY of the rational 40712776/1000000"
         (handler-case (com.inuoe.jzon:stringify 40712776/1000000)
           (error (condition) (list :error (type-of condition) (princ-to-string condition)))))
(observe "STRINGIFY of the integer 40712776" (com.inuoe.jzon:stringify 40712776))
;;; Writing a number from text we formatted ourselves: is there a raw write?
(observe "exported writer symbols"
         (let ((names '()))
           (do-external-symbols (symbol '#:com.inuoe.jzon)
             (when (search "WRITE" (symbol-name symbol)) (push symbol names)))
           (sort names #'string<)))
(defun microdegrees-text (microdegrees)
  (format nil "~:[~;-~]~D.~6,'0D" (minusp microdegrees)
          (floor (abs microdegrees) 1000000) (mod (abs microdegrees) 1000000)))
(observe "our own text for 40500000 microdegrees" (microdegrees-text 40500000))
(observe "our own text for -5 microdegrees" (microdegrees-text -5))

(observe "STRINGIFY of the rational 81/2 (40.500000 degrees)"
         (com.inuoe.jzon:stringify 81/2))

(section "Verdicts")
(verdict "jzon: a parsed coordinate keeps its value to six fractional digits"
         (if (null *lost*) :confirmed :refuted)
         "every sampled microdegree value survives text -> double -> round")
(verdict "jzon: Tenki can read the digits of the number's text (ADR 0013)"
         (if (and (= (com.inuoe.jzon:parse "40.7127760") (com.inuoe.jzon:parse "40.712776"))
                  (every (lambda (event) (not (stringp (second event))))
                         (remove :object-key *events* :key #'first)))
             :refuted :confirmed)
         "PARSE and PARSE-NEXT return a double; trailing zeros, an exponent form and a seventh digit are not visible afterwards")
(verdict "jzon: a coordinate can be written with exactly six fractional digits (ADR 0013)"
         (if (string= "40.500000" (com.inuoe.jzon:stringify 81/2)) :confirmed :refuted)
         "numbers are written in shortest form; the writer has no exported way to emit number text")

(finish)
