(in-package #:konbini.service.fake-tenki.http)

;;;; The operation of the capability weather. The answer is fixed; the place is
;;;; only checked.

(defconstant +coordinate-length-maximum+ 32
  "The longest text of a coordinate that is read, in characters.")

(defun %digits? (text)
  (and (plusp (length text))
       (every (lambda (char) (char<= #\0 char #\9)) text)))

(defun %decimal (text)
  "The rational that TEXT writes as an optional minus sign, ASCII digits with no
leading zero and an optional point with digits after it; NIL for any other text. The reader is not
used on the request's text."
  (and (<= 1 (length text) +coordinate-length-maximum+)
       (let* ((negative? (char= #\- (char text 0)))
              (start (if negative? 1 0))
              (point (position #\. text))
              (whole (subseq text start (or point (length text))))
              (fraction (and point (subseq text (1+ point)))))
         (and (%digits? whole)
              ;; a JSON number has no leading zero
              (or (= 1 (length whole)) (char/= #\0 (char whole 0)))
              (or (null fraction) (%digits? fraction))
              (let ((magnitude (+ (parse-integer whole)
                                  (if fraction
                                      (/ (parse-integer fraction) (expt 10 (length fraction)))
                                      0))))
                (if negative? (- magnitude) magnitude))))))

(defun %coordinate-code (values maximum)
  "The issue code of VALUES, the values given for one coordinate, whose size may
not pass MAXIMUM, or NIL."
  (cond ((endp values) "missing_parameter")
        ((rest values) "repeated_parameter")
        (t (let ((number (%decimal (first values))))
             (cond ((null number) "invalid_number")
                   ((> (abs number) maximum) "out_of_range"))))))

(defun %issue (parameter code)
  (make-validation-issue
   :query code
   (cond ((string= code "missing_parameter") "The parameter is required.")
         ((string= code "repeated_parameter") "The parameter may be given once.")
         ((string= code "invalid_number") "Must be a number written in decimal digits.")
         (t "The number is outside the range allowed."))
   :parameter parameter))

(defun %place-issues (query)
  "The issues of the coordinates of QUERY, (NAME . VALUE) strings."
  (flet ((check (name maximum)
           (let ((code (%coordinate-code
                        (mapcar #'cdr (remove name query :key #'car :test-not #'string=))
                        maximum)))
             (if code (list (%issue name code)) '()))))
    (append (check "latitude" 90) (check "longitude" 180))))

(defun %current-stages (service context)
  (declare (ignore service context))
  (make-operation-stages
   :validate (lambda (context request body)
               (declare (ignore context body))
               (let ((issues (%place-issues (getf request :query))))
                 (if issues
                     (values :refuse (make-refusal "validation_error" :issues issues))
                     (values :pass nil))))
   :handler (lambda (context request input)
              (declare (ignore context request input))
              (list 200 '()
                    (json-object-from-alist
                     (list (cons "temperature_c" 12.5d0)
                           (cons "conditions" "clear")
                           (cons "observed_at" "2026-09-13T14:25:31.482Z")))))))

(defun fake-tenki-manifest ()
  "The route manifest of the capability weather, as plain data for the
application to read (a fresh list on each call): one public JSON operation,
GET /current (\"weather.getCurrent\"), with the query parameters latitude and
longitude, both required."
  (list :operations
        (list (list :method :get
                    :template "/current"
                    :operation-id "weather.getCurrent"
                    :kind :normal
                    :policy :fake-open
                    :contract "weather/getCurrent"
                    :request (list :authentication :none :query (list "latitude" "longitude"))
                    :handler-factory #'%current-stages))))
