(in-package #:konbini.lib.openapi.tests)

;;;; The canonical form of RFC 8785 (Phase 2 plan, decision 21) and its
;;;; digest.

(defun double-of-bits (bits)
  "The double-float whose IEEE 754 bits are BITS."
  (let ((high (ldb (byte 32 32) bits))
        (low (ldb (byte 32 0) bits)))
    (sb-kernel:make-double-float (if (>= high #x80000000) (- high #x100000000) high) low)))

(defun canonical-refusal (value)
  (handler-case (progn (canonical-json value) :accepted)
    (canonical-unwritable (condition) (canonical-unwritable-reason condition))))

(define-test numbers-are-written-as-rfc-8785-appendix-b-writes-them
  (check-written-pairs
   '((#x0000000000000000 "0")
     (#x8000000000000000 "0")
     (#x0000000000000001 "5e-324")
     (#x8000000000000001 "-5e-324")
     (#x7fefffffffffffff "1.7976931348623157e+308")
     (#xffefffffffffffff "-1.7976931348623157e+308")
     (#x4340000000000000 "9007199254740992")
     (#xc340000000000000 "-9007199254740992")
     (#x4430000000000000 "295147905179352830000")
     (#x44b52d02c7e14af5 "9.999999999999997e+22")
     (#x44b52d02c7e14af6 "1e+23")
     (#x44b52d02c7e14af7 "1.0000000000000001e+23")
     (#x444b1ae4d6e2ef4e "999999999999999700000")
     (#x444b1ae4d6e2ef4f "999999999999999900000")
     (#x444b1ae4d6e2ef50 "1e+21")
     (#x3eb0c6f7a0b5ed8c "9.999999999999997e-7")
     (#x3eb0c6f7a0b5ed8d "0.000001")
     (#x41b3de4355555553 "333333333.3333332")
     (#x41b3de4355555554 "333333333.33333325")
     (#x41b3de4355555555 "333333333.3333333")
     (#x41b3de4355555556 "333333333.3333334")
     (#x41b3de4355555557 "333333333.33333343")
     (#xbecbf647612f3696 "-0.0000033333333333333333")
     (#x43143ff3c1cb0959 "1424953923781206.2"))))

(defun check-written-pairs (pairs)
  (dolist (pair pairs)
    (is equal (second pair) (canonical-json (double-of-bits (first pair))) "~X" (first pair))))

(define-test numbers-in-the-ranges-of-each-form
  (is equal "1" (canonical-json 1d0))
  (is equal "100" (canonical-json 100d0))
  (is equal "4.5" (canonical-json 4.50d0))
  (is equal "0.002" (canonical-json 2d-3))
  (is equal "1e-27" (canonical-json 1d-27))
  (is equal "1e-7" (canonical-json 1d-7))
  (is equal "1.5e-7" (canonical-json 1.5d-7))
  (is equal "100000000000000000000" (canonical-json 1d20))
  (is equal "1e+21" (canonical-json 1d21))
  (is equal "-1.5e+30" (canonical-json -1.5d30))
  (is equal "0" (canonical-json 0))
  (is equal "-42" (canonical-json -42))
  (is equal "9007199254740992" (canonical-json (expt 2 53)))
  (is equal "-9007199254740992" (canonical-json (- (expt 2 53)))))

(define-test an-integer-a-double-cannot-hold-is-refused
  (is eq :number-out-of-range (canonical-refusal (1+ (expt 2 53))))
  (is eq :number-out-of-range (canonical-refusal (- -1 (expt 2 53))))
  (is eq :number-out-of-range (canonical-refusal (expt 10 30)))
  (is eq :number-out-of-range (canonical-refusal (json-object "a" (json-array (expt 2 63))))))

(define-test what-is-no-transport-value-is-refused
  (dolist (value (list nil t '(1) 1.5 1/2 (string (code-char 0))))
    (is eq :not-a-transport-value (canonical-refusal value) "~S" value))
  (let ((cycle (vector nil)))
    (setf (svref cycle 0) cycle)
    (is eq :not-a-transport-value (canonical-refusal cycle))))

(define-test strings-are-escaped-as-rfc-8785-escapes-them
  (flet ((s (&rest codes) (map 'string #'code-char codes)))
    (is equal "\"\\b\\t\\n\\f\\r\\\"\\\\\"" (canonical-json (s 8 9 10 12 13 34 92)))
    (is equal "\"\\u0001\\u000b\\u001f/\"" (canonical-json (s 1 11 31 47)))
    (is equal (format nil "\"~A\"" (s #x7F #x80 #x2028 #x2029 #x20AC #x1F600))
        (canonical-json (s #x7F #x80 #x2028 #x2029 #x20AC #x1F600)))))

(define-test the-literals-and-containers
  (is equal "true" (canonical-json :true))
  (is equal "false" (canonical-json :false))
  (is equal "null" (canonical-json :null))
  (is equal "[]" (canonical-json (json-array)))
  (is equal "{}" (canonical-json (json-object)))
  (is equal "[1,[],{\"a\":null}]" (canonical-json (json-array 1 (json-array) (json-object "a" :null)))))

(define-test the-example-of-rfc-8785-section-3-2-2
  (is equal "{\"literals\":[null,true,false],\"numbers\":[333333333.3333333,1e+30,4.5,0.002,1e-27],\"string\":\"€$\\u000f\\nA'B\\\"\\\\\\\\\\\"/\"}"
      (canonical-json
       (parse-json
        (source-octets
         "{\"numbers\":[333333333.33333329,1E30,4.50,2e-3,0.000000000000000000000000001],"
         "\"string\":\"\\u20ac$\\u000F\\u000aA'\\u0042\\u0022\\u005c\\\\\\\"\\/\","
         "\"literals\":[null,true,false]}")))))

(define-test members-are-ordered-by-their-utf-16-code-units
  ;; RFC 8785, section 3.2.3
  (flet ((s (&rest codes) (map 'string #'code-char codes)))
    (is equal (format nil "{~{~A~^,~}}"
                      (mapcar (lambda (pair) (format nil "\"~A\":~D" (first pair) (second pair)))
                              (list (list "\\r" 2) (list "1" 4) (list (s #x80) 6) (list (s #xF6) 7)
                                    (list (s #x20AC) 1) (list (s #x1F600) 5) (list (s #xFB33) 3))))
        (canonical-json
         (json-object (s #x20AC) 1 (s 13) 2 (s #xFB33) 3 "1" 4 (s #x1F600) 5 (s #x80) 6 (s #xF6) 7))))
  (is equal "{\"a\":1,\"aa\":2,\"b\":3}" (canonical-json (json-object "b" 3 "aa" 2 "a" 1))))

(define-test the-canonical-form-is-deterministic-and-leaves-its-argument-alone
  (let ((value (json-object "b" 1 "a" (json-array 2))))
    (is equal "{\"a\":[2],\"b\":1}" (canonical-json value))
    (is equal '("b" "a") (mapcar #'car (json-object-members value)))))

(define-test the-digest-is-sha256-of-the-canonical-utf-8-octets
  (is equal "sha256:44136fa355b3678a1146ad16f7e8649e94fb4fc21fe77e8310c060f61caaff8a"
      (canonical-digest (json-object)))
  ;; the SHA-256 of the octets of {"a":"é"}, computed with sha256sum
  (is equal "sha256:b3a092a6af48807fa9482b2ee140105575daa26d5b24b3c0e60a7e2dee6683b1" (canonical-digest (json-object "a" (string (code-char #xE9)))))
  (is equal (canonical-digest (json-object "a" 1 "b" 2))
      (canonical-digest (json-object "b" 2 "a" 1))))

(define-test a-canonical-number-reads-back-as-the-same-double
  (true (check-property
         "canonical numbers round trip"
         (lambda (source)
           (let ((double (double-of-bits
                          (logior (ash (draw-below source 4294967296) 32)
                                  (draw-below source 4294967296)))))
             (if (or (sb-ext:float-nan-p double) (sb-ext:float-infinity-p double))
                 1.5d0
                 double)))
         (lambda (double)
           (let ((text (canonical-json double)))
             (= double (coerce (parse-json (source-octets text)) 'double-float))))
         :cases 2000)))

(define-test numbers-near-the-ends-of-the-range-are-written-with-the-fewest-digits
  ;; denormals, and the doubles around a power of two, where the gap below is
  ;; half the gap above
  (check-written-pairs
   '((#x0000000000000002 "1e-323")
     (#x000fffffffffffff "2.225073858507201e-308")
     (#x0010000000000000 "2.2250738585072014e-308")
     (#x0010000000000001 "2.225073858507202e-308")
     (#x3ff0000000000000 "1")
     (#x3fefffffffffffff "0.9999999999999999")
     (#x3ff0000000000001 "1.0000000000000002")
     (#x4000000000000000 "2"))))

(defun canonical-noncharacters ()
  "The 66 Unicode noncharacters."
  (let ((codes '()))
    (dotimes (index 32)
      (push (+ #xFDD0 index) codes))
    (dotimes (plane 17)
      (push (+ (* plane #x10000) #xFFFE) codes)
      (push (+ (* plane #x10000) #xFFFF) codes))
    (mapcar #'code-char (sort codes #'<))))

(define-test a-noncharacter-is-a-member-name-like-any-other
  (is = 66 (length (canonical-noncharacters)))
  (dolist (character (canonical-noncharacters))
    (let ((name (string character)))
      (is equal (format nil "{\"~A\":~S}" name name)
          (handler-case (canonical-json (json-object-from-alist (list (cons name name))))
            (error (condition) (type-of condition)))
          "U+~X" (char-code character))
      (true (handler-case (canonical-digest (json-object-from-alist (list (cons name 1))))
              (error () nil))))))

(define-test noncharacters-and-astral-characters-are-ordered-by-utf-16-code-units
  ;; The code units: D7FF; D800 DC00; D83D DE00; D83F DFFE; DBFF DFFF; E000;
  ;; FDD0; FFFE; FFFF. An astral character sorts by its high surrogate, below
  ;; the characters from U+E000 up.
  (let* ((names (mapcar (lambda (code) (string (code-char code)))
                        '(#xD7FF #x10000 #x1F600 #x1FFFE #x10FFFF #xE000 #xFDD0 #xFFFE #xFFFF)))
         (object (json-object-from-alist (mapcar (lambda (name) (cons name 1)) (reverse names)))))
    (is equal (format nil "{~{\"~A\":1~^,~}}" names)
        (handler-case (canonical-json object)
          (error (condition) (type-of condition))))
    ;; a name and the same name with more after it
    (let ((prefix (string (code-char #x1F600))))
      (is equal (format nil "{\"~A\":1,\"~Aa\":2}" prefix prefix)
          (canonical-json (json-object-from-alist
                           (list (cons (concatenate 'string prefix "a") 2) (cons prefix 1))))))))
