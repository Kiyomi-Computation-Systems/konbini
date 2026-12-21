(in-package #:konbini.lib.logging.tests)

;;; The package's first test (the Phase 1 plan, WP5, "Starts with").

(define-test a-newline-in-a-value-stays-on-one-line
  (let ((line (encode-event
               (make-event 0 :info "first_event"
                           (list (cons "note" (format nil "one~%two")))))))
    (false (find #\Newline line))
    (is string=
        "{\"time\":\"1970-01-01T00:00:00.000Z\",\"level\":\"info\",\"event\":\"first_event\",\"note\":\"one\\ntwo\"}"
        line)))

;;; format-rfc-3339

(define-test format-rfc-3339-examples
  (is string= "1970-01-01T00:00:00.000Z" (format-rfc-3339 0))
  (is string= "1970-01-01T00:00:00.999Z" (format-rfc-3339 999))
  (is string= "1970-01-01T00:00:01.000Z" (format-rfc-3339 1000))
  (is string= "1970-01-01T23:59:59.999Z" (format-rfc-3339 86399999))
  (is string= "1970-01-02T00:00:00.000Z" (format-rfc-3339 86400000))
  (is string= "2000-02-29T00:00:00.000Z" (format-rfc-3339 951782400000))
  (is string= "2000-03-01T00:00:00.000Z" (format-rfc-3339 (+ 951782400000 86400000)))
  (is string= "2024-02-29T12:34:56.789Z"
      (format-rfc-3339 (+ (* 1000 (- (encode-universal-time 56 34 12 29 2 2024 0) 2208988800))
                          789)))
  (is string= "2024-03-01T00:00:00.000Z"
      (format-rfc-3339 (* 1000 (- (encode-universal-time 0 0 0 1 3 2024 0) 2208988800))))
  (is string= "9999-12-31T23:59:59.999Z" (format-rfc-3339 253402300799999))
  (is string= "9999-12-31T00:00:00.000Z" (format-rfc-3339 (- 253402300800000 86400000)))
  (is string= "2100-03-01T00:00:00.000Z"
      (format-rfc-3339 (* 1000 (- (encode-universal-time 0 0 0 1 3 2100 0) 2208988800))))
  (is string= "2026-12-21T09:05:07.042Z"
      (format-rfc-3339 (+ (* 1000 (- (encode-universal-time 7 5 9 21 12 2026 0) 2208988800)) 42))))

(define-test format-rfc-3339-is-24-characters-and-fresh
  (is = 24 (length (format-rfc-3339 0)))
  (is = 24 (length (format-rfc-3339 253402300799999)))
  (false (eq (format-rfc-3339 0) (format-rfc-3339 0))))

(define-test format-rfc-3339-ignores-the-printer-and-the-time-zone
  (let ((*print-base* 16) (*print-radix* t) (*print-readably* nil))
    (is string= "1970-01-01T00:00:01.000Z" (format-rfc-3339 1000))))

(define-test format-rfc-3339-refuses-what-is-not-a-time
  (dolist (bad (list -1 253402300800000 1.5 "0" nil))
    (fail (format-rfc-3339 bad) type-error)))

(define-test format-rfc-3339-agrees-with-the-standard-library
  (true (check-property
         "format-rfc-3339 is the UTC reading of the time"
         (gen-tuple (gen-integer 0 253402300799) (gen-integer 0 999))
         (lambda (case)
           (destructuring-bind (seconds milliseconds) case
             (multiple-value-bind (second minute hour day month year)
                 (decode-universal-time (+ seconds 2208988800) 0)
               (string= (format-rfc-3339 (+ (* 1000 seconds) milliseconds))
                        (format nil "~4,'0D-~2,'0D-~2,'0DT~2,'0D:~2,'0D:~2,'0D.~3,'0DZ"
                                year month day hour minute second milliseconds))))))))

;;; encode-event

(defun fields-line (&rest fields)
  "The line of an event at time 0, level :INFO and code x with FIELDS."
  (encode-event (make-event 0 :info "x" fields)))

(defparameter +head+ "{\"time\":\"1970-01-01T00:00:00.000Z\",\"level\":\"info\",\"event\":\"x\"")

(define-test encode-event-without-fields
  (is string= (concatenate 'string +head+ "}") (fields-line)))

(define-test encode-event-levels-and-code
  (dolist (level +levels+)
    (is string=
        (format nil "{\"time\":\"1970-01-01T00:00:00.000Z\",\"level\":\"~A\",\"event\":\"no_active_admin\"}"
                (level-name level))
        (encode-event (make-event 0 level "no_active_admin")))))

(define-test encode-event-writes-the-key-order-time-level-event-then-fields
  (let ((line (encode-event (make-event 86400000 :error "boom_x"
                                        (list (cons "zeta" 1) (cons "alpha" "a") (cons "mid" :null))))))
    (is string=
        "{\"time\":\"1970-01-02T00:00:00.000Z\",\"level\":\"error\",\"event\":\"boom_x\",\"zeta\":1,\"alpha\":\"a\",\"mid\":null}"
        line)))

(define-test encode-event-value-types
  (is string= (concatenate 'string +head+ ",\"a\":\"s\",\"b\":0,\"c\":-12,\"d\":true,\"e\":false,\"f\":null}")
      (fields-line (cons "a" "s") (cons "b" 0) (cons "c" -12)
                   (cons "d" :true) (cons "e" :false) (cons "f" :null))))

(define-test encode-event-integers-are-plain-decimal
  (let ((*print-base* 16) (*print-radix* t))
    (is string= (concatenate 'string +head+ ",\"a\":255,\"b\":1000000000000000000000000000000,\"c\":-1000000000000000000000}")
        (fields-line (cons "a" 255) (cons "b" (expt 10 30)) (cons "c" (- (expt 10 21)))))))

(define-test encode-event-has-no-space-after-a-colon-or-comma
  (let ((line (fields-line (cons "a" 1) (cons "b" 2))))
    (false (contains? ": " line))
    (false (contains? ", " line))
    (false (find #\Space line))))

(define-test encode-event-returns-a-fresh-string
  (let ((event (make-event 0 :info "x")))
    (false (eq (encode-event event) (encode-event event)))))

(define-test encode-event-strings
  (flet ((encoded (text)
           (let ((line (fields-line (cons "k" text))))
             (subseq line (+ (length +head+) 6) (1- (1- (length line)))))))
    (is string= "plain" (encoded "plain"))
    (is string= "" (encoded ""))
    (is string= "a\\\"b" (encoded "a\"b"))
    (is string= "a\\\\b" (encoded "a\\b"))
    (is string= "a\\nb" (encoded (format nil "a~%b")))
    (is string= "a\\rb" (encoded (format nil "a~Cb" #\Return)))
    (is string= "a\\tb" (encoded (format nil "a~Cb" #\Tab)))
    (is string= "a\\bb" (encoded (format nil "a~Cb" #\Backspace)))
    (is string= "a\\fb" (encoded (format nil "a~Cb" #\Page)))
    (is string= "\\u0000" (encoded (string (code-char 0))))
    (is string= "\\u0001" (encoded (string (code-char 1))))
    (is string= "\\u001F" (encoded (string (code-char #x1F))))
    (is string= " " (encoded (string (code-char #x20))))
    (is string= "\\u007F" (encoded (string (code-char #x7F))))
    (is string= "\\u0080" (encoded (string (code-char #x80))))
    (is string= "\\u0085" (encoded (string (code-char #x85))))
    (is string= "\\u009F" (encoded (string (code-char #x9F))))
    (is string= (string (code-char #xA0)) (encoded (string (code-char #xA0))))
    (is string= "\\u2028" (encoded (string (code-char #x2028))))
    (is string= "\\u2029" (encoded (string (code-char #x2029))))
    (is string= "/" (encoded "/"))))

(define-test encode-event-writes-other-characters-as-themselves
  (dolist (text (list "é" (string (code-char #x65E5)) (string (code-char #x1F4D3))
                      (string (code-char #xA0))
                      (string (code-char #x2027)) (string (code-char #x202A))
                      (string (code-char #xFFFD)) (string (code-char #xFEFF))
                      (string (code-char #xE000)) (string (code-char #x10FFFF))))
    (let ((line (fields-line (cons "k" text))))
      (true (contains? (concatenate 'string "\"k\":\"" text "\"") line)
            "U+~4,'0X" (char-code (char text 0)))
      (false (contains? "\\u" line)))))

(define-test encode-event-writes-a-lone-surrogate-as-u+fffd
  (dolist (code '(#xD800 #xD83D #xDBFF #xDC00 #xDCD3 #xDFFF))
    (let ((line (fields-line (cons "k" (format nil "a~Cb" (code-char code))))))
      (true (contains? (format nil "\"k\":\"a~Cb\"" (code-char #xFFFD)) line) "~X" code)
      (false (find-if (lambda (c) (<= #xD800 (char-code c) #xDFFF)) line))
      (false (contains? "\\u" line))))
  ;; a pair of surrogate characters in a Lisp string is two lone code points
  (let ((line (fields-line (cons "k" (coerce (list (code-char #xD83D) (code-char #xDCD3)) 'string)))))
    (true (contains? (format nil "\"k\":\"~C~C\"" (code-char #xFFFD) (code-char #xFFFD)) line))))

(define-test encode-event-takes-a-string-with-a-fill-pointer-and-a-base-string
  (let ((value (make-array 5 :element-type 'character :fill-pointer 3
                             :adjustable t :initial-contents "abcde")))
    (is string= (concatenate 'string +head+ ",\"k\":\"abc\"}") (fields-line (cons "k" value)))
    (is string= (concatenate 'string +head+ ",\"k\":\"abc\"}")
        (fields-line (cons "k" (coerce "abc" 'base-string))))))

(define-test encode-event-is-not-changed-by-the-printer-variables
  (let ((*print-pretty* t) (*print-escape* nil) (*print-case* :downcase)
        (*print-readably* nil) (*print-lines* 1) (*print-right-margin* 5))
    (is string= (concatenate 'string +head+ ",\"k\":\"a b c d\",\"n\":12345678901234567890}")
        (fields-line (cons "k" "a b c d") (cons "n" 12345678901234567890)))))

(define-test the-line-never-holds-a-secret
  (let* ((secret "s3cr3t-value")
         (line (fields-line (cons "k" (make-test-handle secret)))))
    (false (contains? secret line))
    (true (contains? "\"k\":\"<unprintable>\"" line))
    (is string= (concatenate 'string +head+ ",\"k\":\"<unprintable>\"}") line)))

(define-test the-line-never-holds-a-handle-even-through-the-printer
  (let ((*print-readably* nil) (*print-pretty* t))
    (is string= (concatenate 'string +head+ ",\"k\":\"<unprintable>\"}")
        (fields-line (cons "k" (make-test-handle "another-secret"))))))

(defun char-gen ()
  "A generator of characters that stress the encoder."
  (gen-choice (list #\a #\Z #\5 #\Space #\" #\\ #\/ #\Newline #\Return #\Tab #\Backspace #\Page
                    (code-char 0) (code-char 1) (code-char #x1F) (code-char #x7F)
                    (code-char #x80) (code-char #x85) (code-char #x2028) (code-char #x2029)
                    (code-char #xD800) (code-char #xDBFF) (code-char #xDC00) (code-char #xDFFF)
                    (code-char #xE9) (code-char #x65E5) (code-char #x1F4D3) (code-char #xFFFD))))

(defun surrogate? (character)
  "True when CHARACTER is a surrogate code point."
  (<= #xD800 (char-code character) #xDFFF))

(defun expected-text (characters)
  "The string of CHARACTERS with each surrogate replaced by U+FFFD."
  (map 'string (lambda (c) (if (surrogate? c) (code-char #xFFFD) c)) characters))

(define-test any-field-values-give-one-line-that-parses-back
  (let ((cases 0) (with-newline 0) (with-surrogate 0) (with-line-separator 0) (with-nel 0))
    (true (check-property
           "a line holds no control character and parses back to the fields"
           (gen-list (gen-list (char-gen) 12) 4)
           (lambda (values)
             (incf cases)
             (let* ((strings (mapcar (lambda (characters) (coerce characters 'string)) values))
                    (fields (let ((index -1))
                              (mapcar (lambda (string)
                                        (cons (format nil "f~D" (incf index)) string))
                                      strings)))
                    (line (encode-event (make-event 7 :warn "prop_case" fields)))
                    (parsed (com.inuoe.jzon:parse line)))
               (when (some (lambda (s) (find #\Newline s)) strings) (incf with-newline))
               (when (some (lambda (s) (find-if #'surrogate? s)) strings) (incf with-surrogate))
               (when (some (lambda (s) (find (code-char #x2028) s)) strings)
                 (incf with-line-separator))
               (when (some (lambda (s) (find (code-char #x85) s)) strings) (incf with-nel))
               (and (notany (lambda (c) (< (char-code c) #x20)) line)
                    (notany (lambda (c) (<= #x7F (char-code c) #x9F)) line)
                    (notany (lambda (c) (member (char-code c) '(#x7F #x80 #x85 #x9F #x2028 #x2029))) line)
                    (notany #'surrogate? line)
                    (= (+ 3 (length fields)) (hash-table-count parsed))
                    (string= "warn" (gethash "level" parsed))
                    (string= "prop_case" (gethash "event" parsed))
                    (string= "1970-01-01T00:00:00.007Z" (gethash "time" parsed))
                    (every (lambda (field)
                             (string= (expected-text (cdr field))
                                      (gethash (car field) parsed)))
                           fields))))))
    (true (plusp cases))
    (true (plusp with-newline) "no case held a newline")
    (true (plusp with-surrogate) "no case held a lone surrogate")
    (true (plusp with-line-separator) "no case held U+2028")
    (true (plusp with-nel) "no case held U+0085")))

(define-test any-key-order-survives-the-line
  (true (check-property
         "the keys come in the documented order"
         (gen-list (gen-integer 0 99999) 6)
         (lambda (numbers)
           (let* ((fields (let ((index -1))
                            (mapcar (lambda (n) (cons (format nil "k~D" (incf index)) n)) numbers)))
                  (line (encode-event (make-event 0 :debug "order_case" fields)))
                  (expected (format nil "{\"time\":\"1970-01-01T00:00:00.000Z\",\"level\":\"debug\",\"event\":\"order_case\"~{,\"~A\":~D~}}"
                                    (mapcan (lambda (field) (list (car field) (cdr field))) fields))))
             (string= expected line))))))
