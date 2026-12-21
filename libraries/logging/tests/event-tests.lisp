(in-package #:konbini.lib.logging.tests)

;;; Helpers shared by the test files of this package.

(defmacro reason-of (form)
  "The reason of the INVALID-EVENT that FORM signals, or :NO-ERROR."
  `(handler-case (progn ,form :no-error)
     (invalid-event (condition) (invalid-event-reason condition))))

(defvar *print-calls* 0
  "How many times a NOISY object was printed or described.")

(defstruct (noisy (:copier nil))
  "An object whose print method records that it ran."
  (payload "visible-payload"))

(defmethod print-object ((object noisy) stream)
  (incf *print-calls*)
  (write-string "#<NOISY visible-payload>" stream)
  object)

(defmethod describe-object ((object noisy) stream)
  (incf *print-calls*)
  (write-string "NOISY" stream))

(defstruct (test-handle (:copier nil)
                        (:constructor make-test-handle
                            (secret &aux (revealer (lambda () secret)))))
  "A stand-in for a secret handle: it holds its secret in a closure."
  (revealer nil :read-only t :type function))

(defmethod print-object ((handle test-handle) stream)
  (write-string "#<TEST-HANDLE>" stream)
  handle)

(defun reveal-test-handle (handle)
  "The secret HANDLE holds."
  (funcall (test-handle-revealer handle)))

(defun fresh-string (text)
  "A fresh, modifiable copy of TEXT."
  (copy-seq text))

(defun contains? (needle text)
  "True when NEEDLE occurs in TEXT."
  (and (search needle text) t))

;;; levels

(define-test level?
  (dolist (level '(:debug :info :warn :error))
    (true (level? level)))
  (dolist (other (list :fatal :trace :INFO2 "info" nil t 5 'info (list :info)))
    (false (level? other))))

(define-test levels-are-ordered-least-severe-first
  (is equal '(:debug :info :warn :error) +levels+))

(define-test level-name
  (is string= "debug" (level-name :debug))
  (is string= "info" (level-name :info))
  (is string= "warn" (level-name :warn))
  (is string= "error" (level-name :error))
  (fail (level-name :fatal) type-error)
  (fail (level-name "info") type-error))

(define-test parse-level
  (is eq :debug (parse-level "debug"))
  (is eq :info (parse-level "info"))
  (is eq :warn (parse-level "warn"))
  (is eq :error (parse-level "error"))
  (dolist (text '("INFO" "Info" " info" "info " "" "warning" "fatal" "info
" "inf"))
    (is eq nil (parse-level text) text)))

(define-test parse-level-undoes-level-name
  (dolist (level +levels+)
    (is eq level (parse-level (level-name level)))))

(define-test level-enabled?
  (let ((table '((:debug :debug t) (:debug :info nil) (:debug :warn nil) (:debug :error nil)
                 (:info :debug t) (:info :info t) (:info :warn nil) (:info :error nil)
                 (:warn :debug t) (:warn :info t) (:warn :warn t) (:warn :error nil)
                 (:error :debug t) (:error :info t) (:error :warn t) (:error :error t))))
    (dolist (row table)
      (destructuring-bind (level minimum expected) row
        (is eq expected (not (not (level-enabled? level minimum)))
            "~S at ~S" level minimum)))))

;;; event codes and field names

(define-test event-code?-accepts
  (dolist (text '("no_active_admin" "a" "gc_pause" "a1" "a_" "x_1_y" "first_event"))
    (true (event-code? text) text))
  (true (event-code? (make-string 64 :initial-element #\a)))
  (true (event-code? (concatenate 'string "a" (make-string 63 :initial-element #\9)))))

(define-test event-code?-refuses
  (dolist (text '("NoAdmin" "1st" "" "_a" "a-b" "a b" "a.b" "A" "aB" "é" "a/" "a:" "a`" "a{" "a@" "a["
                  "ａ"))
    (false (event-code? text) text))
  (false (event-code? (make-string 65 :initial-element #\a)))
  (false (event-code? (make-string 100 :initial-element #\a)))
  (dolist (other (list nil :a 'a 5 #\a (list "a")))
    (false (event-code? other))))

(define-test event-code?-takes-non-simple-strings
  (true (event-code? (make-array 2 :element-type 'character :fill-pointer 2
                                   :adjustable t :initial-contents "ab")))
  (false (event-code? (make-array 3 :element-type 'character :fill-pointer 2
                                    :adjustable t :initial-contents "a-b")))
  (true (event-code? (coerce "ab" 'base-string))))

(define-test field-name?-has-the-grammar-of-event-code?
  (dolist (text '("no_active_admin" "a" "time" "level" "event" "x9"))
    (true (field-name? text) text))
  (dolist (text '("NoAdmin" "1st" "" "_a" "a-b" "é"))
    (false (field-name? text) text))
  (false (field-name? (make-string 65 :initial-element #\a)))
  (true (field-name? (make-string 64 :initial-element #\a)))
  (false (field-name? :a))
  (false (field-name? nil)))

;;; make-event

(define-test make-event-keeps-what-it-was-given
  (let ((event (make-event 1234 :warn "no_active_admin"
                           (list (cons "a" "text") (cons "b" 7) (cons "c" :true)))))
    (true (typep event 'event))
    (is = 1234 (event-time-ms event))
    (is eq :warn (event-level event))
    (is string= "no_active_admin" (event-code event))
    (is equal '(("a" . "text") ("b" . 7) ("c" . :true)) (event-fields event))))

(define-test make-event-without-fields
  (is equal '() (event-fields (make-event 0 :info "x")))
  (is equal '() (event-fields (make-event 0 :info "x" '()))))

(define-test make-event-keeps-the-order-of-the-fields
  (is equal '("z" "a" "m")
      (mapcar #'car (event-fields
                     (make-event 0 :info "x" (list (cons "z" 1) (cons "a" 2) (cons "m" 3)))))))

(define-test make-event-keeps-the-loggable-types
  (let ((event (make-event 0 :info "x"
                           (list (cons "s" "") (cons "i" -5) (cons "big" (expt 10 30))
                                 (cons "t" :true) (cons "f" :false) (cons "n" :null)))))
    (is equal (list (cons "s" "") (cons "i" -5) (cons "big" (expt 10 30))
                    (cons "t" :true) (cons "f" :false) (cons "n" :null))
        (event-fields event))))

(define-test make-event-replaces-other-values-by-the-unprintable-marker
  (dolist (value (list 1.5 1.5d0 'a :other nil t (list 1 2) (vector 1) #\a 1/3 #p"/tmp/x"
                       (make-test-handle "s3cr3t-value")
                       (make-condition 'simple-error)
                       (make-hash-table) #'car))
    (let ((event (make-event 0 :info "x" (list (cons "k" value)))))
      (is equal (list (cons "k" +unprintable+)) (event-fields event)
          "~A" (type-of value)))))

(define-test the-unprintable-marker
  (is string= "<unprintable>" +unprintable+))

(define-test make-event-never-runs-a-print-method
  (let ((*print-calls* 0)
        (object (make-noisy)))
    (let ((event (make-event 0 :info "x" (list (cons "k" object) (cons "j" (list object))))))
      (is = 0 *print-calls*)
      (let ((line (encode-event event)))
        (is = 0 *print-calls*)
        (false (contains? "visible-payload" line))
        (true (contains? "\"k\":\"<unprintable>\"" line))))
    (is = 0 *print-calls*)))

(define-test the-report-of-invalid-event-never-names-a-value
  (let ((*print-calls* 0))
    (dolist (fields (list (list (cons (make-noisy) 1))
                          (list (cons "time" (make-noisy)))
                          (list (cons "a" (make-noisy)) (cons "a" 1))
                          (list (make-noisy))))
      (let ((text (handler-case (progn (make-event 0 :info "x" fields) "")
                    (invalid-event (condition) (princ-to-string condition)))))
        (false (contains? "visible-payload" text))
        (false (contains? "NOISY" text))
        (true (contains? "not valid" text))))
    (is = 0 *print-calls*)))

(define-test the-report-names-the-reason-only
  (let ((text (handler-case (make-event 0 :info "x" (list (cons "secret_name_zz" 1)
                                                         (cons "secret_name_zz" 2)))
                (invalid-event (condition) (princ-to-string condition)))))
    (false (contains? "secret_name_zz" text))
    (true (contains? "duplicate-field-name" text))))

(define-test make-event-copies-strings
  (let* ((code (fresh-string "abc_def"))
         (name (fresh-string "name"))
         (value (fresh-string "value"))
         (event (make-event 5 :info code (list (cons name value)))))
    (setf (char code 0) #\X (char name 0) #\X (char value 0) #\X)
    (is string= "abc_def" (event-code event))
    (is equal '(("name" . "value")) (event-fields event))
    (false (eq (event-code event) code))
    (false (eq (car (first (event-fields event))) name))
    (false (eq (cdr (first (event-fields event))) value))))

(define-test make-event-copies-a-string-with-a-fill-pointer
  (let* ((value (make-array 5 :element-type 'character :fill-pointer 3
                              :adjustable t :initial-contents "abcde"))
         (event (make-event 5 :info "x" (list (cons "k" value)))))
    (setf (char value 0) #\Z)
    (is string= "abc" (cdr (first (event-fields event))))))

(define-test make-event-changes-neither-fields-nor-strings
  (let* ((value (fresh-string "value"))
         (fields (list (cons "a" value) (cons "b" 2)))
         (copy (list (cons "a" (fresh-string "value")) (cons "b" 2))))
    (make-event 0 :info "x" fields)
    (is equal copy fields)
    (true (eq value (cdr (first fields))))
    (is = 2 (length fields))))

(define-test make-event-level
  (dolist (level +levels+)
    (is eq level (event-level (make-event 0 level "x"))))
  (dolist (bad (list :fatal "info" nil 5))
    (is eq :level (reason-of (make-event 0 bad "x")))))

(define-test make-event-time
  (is = 0 (event-time-ms (make-event 0 :info "x")))
  (is = 253402300799999 (event-time-ms (make-event 253402300799999 :info "x")))
  (dolist (bad (list -1 253402300800000 1.5 1/2 "0" nil :now (expt 10 30) 0.0d0))
    (is eq :time (reason-of (make-event bad :info "x")))))

(define-test make-event-code
  (dolist (bad (list "" "NoAdmin" "1st" nil :code 5 (make-string 65 :initial-element #\a)))
    (is eq :code (reason-of (make-event 0 :info bad)))))

(define-test make-event-fields-shape
  (dolist (bad (list 5 "ab" :x '(1) '(("a" . 1) 2) '(nil) (cons (cons "a" 1) 5)))
    (is eq :fields (reason-of (make-event 0 :info "x" bad)))))

(define-test make-event-refuses-a-circular-field-list
  (let ((fields (list (cons "a" 1))))
    (setf (cdr fields) fields)
    (is eq :fields (reason-of (make-event 0 :info "x" fields)))))

(define-test make-event-field-names
  (dolist (bad (list "" "Bad" "1a" "a-b" :a nil 5 "é"))
    (is eq :field-name (reason-of (make-event 0 :info "x" (list (cons bad 1)))))))

(define-test make-event-refuses-the-reserved-names
  (dolist (name '("time" "level" "event"))
    (is eq :reserved-field-name (reason-of (make-event 0 :info "x" (list (cons name 1)))))))

(define-test make-event-accepts-names-that-only-contain-a-reserved-name
  (dolist (name '("times" "time_" "my_level" "events" "t"))
    (is eq :no-error (reason-of (make-event 0 :info "x" (list (cons name 1)))))))

(define-test make-event-refuses-a-duplicate-name
  (is eq :duplicate-field-name
      (reason-of (make-event 0 :info "x" (list (cons "a" 1) (cons "b" 2) (cons "a" 3)))))
  (is eq :duplicate-field-name
      (reason-of (make-event 0 :info "x" (list (cons "a" 1) (cons (fresh-string "a") 1)))))
  (is eq :no-error
      (reason-of (make-event 0 :info "x" (list (cons "a" 1) (cons "b" 1))))))

(define-test make-event-reports-the-first-reason-in-the-documented-order
  (let ((bad-fields (list (cons "time" 1))))
    ;; level before time, code, fields
    (is eq :level (reason-of (make-event -1 :nope "BAD" 5)))
    (is eq :time (reason-of (make-event -1 :info "BAD" 5)))
    (is eq :code (reason-of (make-event 0 :info "BAD" 5)))
    (is eq :fields (reason-of (make-event 0 :info "x" '(1 2))))
    ;; fields before names
    (is eq :fields (reason-of (make-event 0 :info "x" (list (cons "Bad" 1) 2))))
    ;; a bad name anywhere beats a reserved name earlier, which beats a duplicate
    (is eq :field-name (reason-of (make-event 0 :info "x" (list (cons "time" 1) (cons "Bad" 1)))))
    (is eq :reserved-field-name
        (reason-of (make-event 0 :info "x" (list (cons "a" 1) (cons "a" 2) (cons "level" 3)))))
    (is eq :reserved-field-name (reason-of (make-event 0 :info "x" bad-fields)))))

(define-test the-condition-is-an-error
  (true (subtypep 'invalid-event 'error)))

;;; the garbage collection event

(define-test the-pause-threshold
  (is = 100 +gc-pause-threshold-ms+))

(define-test gc-event-below-and-at-the-threshold-is-nil
  (dolist (pause '(0 1 99 100))
    (is eq nil (gc-event 5 pause 1000) "~D" pause)))

(define-test gc-event-above-the-threshold
  (dolist (pause '(101 140 100000))
    (let ((event (gc-event 5 pause 123456)))
      (true (typep event 'event))
      (is = 5 (event-time-ms event))
      (is eq :info (event-level event))
      (is string= "gc_pause" (event-code event))
      (is equal (list (cons "pause_ms" pause) (cons "heap_bytes" 123456))
          (event-fields event)))))

(define-test gc-event-heap-bytes-may-be-zero
  (is equal '(("pause_ms" . 101) ("heap_bytes" . 0)) (event-fields (gc-event 0 101 0))))

(define-test gc-event-encodes-to-the-documented-line
  (is string=
      "{\"time\":\"1970-01-01T00:00:01.000Z\",\"level\":\"info\",\"event\":\"gc_pause\",\"pause_ms\":140,\"heap_bytes\":987654321}"
      (encode-event (gc-event 1000 140 987654321))))

(define-test gc-event-refuses-negative-numbers
  (fail (gc-event 0 -1 5) type-error)
  (fail (gc-event 0 101 -5) type-error)
  (fail (gc-event 0 1.5 5) type-error))
