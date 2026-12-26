(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed CURSOR-.
;;;;
;;;; The cursor codec (ADR 0003, "Cursor properties"; EV 28 and 29).

(defun cursor-key (&optional (fill 7))
  (make-cursor-key (make-array 32 :element-type '(unsigned-byte 8) :initial-element fill)))

(defun cursor-scope (&key (subject "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c7")
                          (capability "archives") (operation "archives.listBookmarks")
                          (filters '(("tag" . "a/b") ("state" . "unread")))
                          (sort "-created_at"))
  (make-cursor-scope :subject subject :capability capability :operation operation
                     :filters filters :sort sort))

(defconstant +cursor-now+ 1800000000000)
(defconstant +cursor-day+ 86400000)

(defun cursor-token (&key (key (cursor-key)) (scope (cursor-scope))
                          (position '(1700000000000 "01993d50-0000-7000-8000-000000000001"))
                          (now +cursor-now+))
  (encode-cursor key scope position :now now))

(defun cursor-open (token &key (key (cursor-key)) (scope (cursor-scope))
                               (now +cursor-now+) (max-age +cursor-day+))
  (decode-cursor key scope token :now now :max-age max-age))

(define-test cursor-of-another-subject-is-unusable
  ;; The starting test of WP15, at the library.
  (false (cursor-open (cursor-token)
                      :scope (cursor-scope :subject "01993d50-c5e7-7fd0-8eb1-5cf5ce52e6c8"))))

(define-test cursor-round-trip
  (is equal '(1700000000000 "01993d50-0000-7000-8000-000000000001")
      (cursor-open (cursor-token)))
  (is equal '(-5 "" "héllo 😀" 9223372036854775807)
      (cursor-open (cursor-token :position '(-5 "" "héllo 😀" 9223372036854775807)))))

(define-test cursor-the-filters-are-a-set-of-pairs-and-their-order-does-not-matter
  (true (cursor-open (cursor-token)
                     :scope (cursor-scope :filters '(("state" . "unread") ("tag" . "a/b"))))))

(define-test cursor-another-scope-is-unusable
  (let ((token (cursor-token)))
    (dolist (scope (list (cursor-scope :capability "reader")
                         (cursor-scope :operation "archives.listTags")
                         (cursor-scope :filters '(("tag" . "a/c") ("state" . "unread")))
                         (cursor-scope :filters '(("tag" . "a/b")))
                         (cursor-scope :filters '())
                         (cursor-scope :filters '(("tag" . "a/b") ("state" . "unread") ("tag" . "x")))
                         (cursor-scope :sort "created_at")))
      (false (cursor-open token :scope scope)))
    ;; fields cannot run into one another
    (false (cursor-open (cursor-token :scope (cursor-scope :subject "ab" :capability "c"))
                        :scope (cursor-scope :subject "a" :capability "bc")))
    (false (cursor-open (cursor-token :scope (cursor-scope :filters '(("ab" . "c"))))
                        :scope (cursor-scope :filters '(("a" . "bc")))))))

(define-test cursor-another-key-is-unusable
  (false (cursor-open (cursor-token) :key (cursor-key 8))))

(define-test cursor-expires-at-the-greatest-age
  "ADR 0003 words its windows: younger than 24 hours is inside, 24 hours old or
older is expired."
  (let ((token (cursor-token)))
    (true (cursor-open token :now (+ +cursor-now+ +cursor-day+ -1)))
    (false (cursor-open token :now (+ +cursor-now+ +cursor-day+)))
    (false (cursor-open token :now (+ +cursor-now+ +cursor-day+ 1)))
    (true (cursor-open token :now (+ +cursor-now+ 99) :max-age 100))
    (false (cursor-open token :now (+ +cursor-now+ 100) :max-age 100))
    (is = 86400000 +cursor-lifetime-ms+)))

(define-test cursor-issued-a-little-after-now-is-taken-as-new
  "A clock that stepped back must not refuse a cursor just issued."
  (is = 60000 +cursor-clock-skew-ms+)
  (true (cursor-open (cursor-token) :now (1- +cursor-now+)))
  (true (cursor-open (cursor-token) :now (- +cursor-now+ 60000)))
  (true (cursor-open (cursor-token) :now (- +cursor-now+ 60000) :max-age 1))
  (false (cursor-open (cursor-token) :now (- +cursor-now+ 60001))))

(alexandria:define-constant +cursor-alphabet+
    "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789-_"
  :test #'string=)

(define-test cursor-any-flipped-bit-truncation-or-extension-is-unusable
  "Every bit of every character: the character's six-bit value is flipped one
bit at a time, so an unused bit of the last character counts too."
  (let* ((token (cursor-token))
         (failures '()))
    (dotimes (index (length token))
      (dotimes (bit 6)
        (let ((changed (copy-seq token)))
          (setf (char changed index)
                (char +cursor-alphabet+
                      (logxor (position (char changed index) +cursor-alphabet+) (ash 1 bit))))
          (when (cursor-open changed) (push (list index bit) failures)))))
    (is equal '() failures)
    (dotimes (length (length token))
      (false (cursor-open (subseq token 0 length))))
    (dolist (suffix '("A" "AA" "AAA" "AAAA" "=" " "))
      (false (cursor-open (concatenate 'string token suffix))))
    (false (cursor-open (concatenate 'string "A" token)))))

(define-test cursor-every-length-of-position-round-trips-and-is-canonical
  "The three residues of base64 are all met."
  (dotimes (length 6)
    (let ((position (list (make-string length :initial-element #\a))))
      (is equal position (cursor-open (cursor-token :position position))))))

(define-test cursor-text-that-is-no-token-is-unusable
  (dolist (text (list "" "a" "ab" "!!!!" "a b" "abc=" "ab/+" (string (code-char 955))
                      (make-string 200 :initial-element #\A)
                      (make-string 4097 :initial-element #\A)
                      (make-string 1000000 :initial-element #\A)))
    (false (cursor-open text))))

(defun cursor-octets (token)
  "The octets of TOKEN, by the test's own reading of base64url."
  (let ((bits 0) (count 0) (octets '()))
    (map nil (lambda (char)
               (setf bits (logior (ash bits 6) (position char +cursor-alphabet+))
                     count (+ count 6))
               (when (>= count 8)
                 (decf count 8)
                 (push (ldb (byte 8 count) bits) octets)))
         token)
    (coerce (nreverse octets) '(vector (unsigned-byte 8)))))

(define-test cursor-the-layout-is-a-version-an-issue-time-the-position-and-a-mac
  (let ((octets (cursor-octets (cursor-token :position '(5 "x")))))
    (is = 1 (aref octets 0))
    (is = +cursor-now+ (reduce (lambda (sum octet) (+ (* 256 sum) octet)) (subseq octets 1 9)))
    (is equal "[5,\"x\"]"
        (sb-ext:octets-to-string (subseq octets 9 (- (length octets) 32))
                                 :external-format :utf-8))
    ;; nothing of the scope is carried
    (false (search "01993d50-c5e7" (map 'string #'code-char octets)))
    (false (search "archives" (map 'string #'code-char octets)))))

(define-test cursor-an-unknown-version-is-unusable-even-with-a-good-mac
  (let* ((octets (cursor-octets (cursor-token)))
         (payload (subseq octets 0 (- (length octets) 32))))
    (setf (aref payload 0) 2)
    ;; signed as the codec signs, with the version changed
    (let ((forged (konbini.lib.http::%sign (cursor-key) (cursor-scope)
                                          (coerce payload '(simple-array (unsigned-byte 8) (*))))))
      (false (cursor-open forged))
      (setf (aref payload 0) 1)
      (true (cursor-open (konbini.lib.http::%sign
                          (cursor-key) (cursor-scope)
                          (coerce payload '(simple-array (unsigned-byte 8) (*)))))))))

(define-test cursor-a-token-over-the-maximum-is-refused-even-with-a-good-mac
  "The length is bounded before anything is decoded."
  (let* ((payload (concatenate '(simple-array (unsigned-byte 8) (*))
                               (subseq (cursor-octets (cursor-token)) 0 9)
                               (sb-ext:string-to-octets
                                (format nil "[\"~A\"]" (make-string 4000 :initial-element #\a)))))
         (long (konbini.lib.http::%sign (cursor-key) (cursor-scope) payload)))
    (true (> (length long) +cursor-maximum-length+))
    (false (cursor-open long))
    (is = 4096 +cursor-maximum-length+)))

(define-test cursor-encoding-refuses-what-it-could-not-take-back
  (fail (cursor-token :position '()) type-error)
  (fail (cursor-token :position '(1.5d0)) type-error)
  (fail (cursor-token :position (list (expt 2 63))) type-error)
  (fail (cursor-token :position (list (string (code-char 0)))) type-error)
  (fail (cursor-token :position (list (make-string 4000 :initial-element #\a)))
        cursor-unencodable)
  (fail (make-cursor-key (make-array 31 :element-type '(unsigned-byte 8))) type-error)
  ;; the report of a refused key does not print it
  (let ((report (handler-case
                    (make-cursor-key (make-array 31 :element-type '(unsigned-byte 8)
                                                    :initial-element 65))
                  (type-error (condition) (princ-to-string condition)))))
    (false (search "65 65" report)))
  (fail (make-cursor-scope :subject "" :capability "c" :operation "o" :filters '() :sort "s")
        type-error))

(define-test cursor-a-key-and-a-scope-print-nothing-of-themselves
  (let ((key (cursor-key 65)))
    (dolist (text (list (prin1-to-string key) (princ-to-string key)
                        (with-output-to-string (out) (describe key out))))
      (false (search "65" text))
      (false (search "AAAA" text))))
  (false (search "01993d50" (prin1-to-string (cursor-scope)))))

(define-test cursor-any-position-round-trips-for-its-scope-and-no-other
  (true (check-property
         'cursor-round-trip
         (gen-tuple (gen-list (gen-integer -1000000000000 1000000000000) 4)
                    (gen-text 20) (gen-text 12) (gen-text 12))
         (lambda (input)
           (destructuring-bind (integers string subject other) input
             (let* ((position (append integers (list string)))
                    (mine (cursor-scope :subject (concatenate 'string "s" subject)))
                    (token (cursor-token :scope mine :position position)))
               (and (equal position (cursor-open token :scope mine))
                    (or (string= subject other)
                        (null (cursor-open token :scope (cursor-scope
                                                         :subject (concatenate 'string "s" other))))))))))))

(define-test cursor-any-text-is-refused-without-a-condition
  (true (check-property 'cursor-arbitrary-text (gen-text 200)
                        (lambda (text) (null (cursor-open text))))))

(define-test cursor-a-filter-of-another-name-is-another-scope
  (false (cursor-open (cursor-token :scope (cursor-scope :filters '(("state" . "x"))))
                      :scope (cursor-scope :filters '(("tag" . "x"))))))

(define-test cursor-repeated-names-sort-by-value-too
  (true (cursor-open (cursor-token :scope (cursor-scope :filters '(("tag" . "a") ("tag" . "b"))))
                     :scope (cursor-scope :filters '(("tag" . "b") ("tag" . "a"))))))

(define-test cursor-a-repeated-filter-pair-counts
  (false (cursor-open (cursor-token :scope (cursor-scope :filters '(("tag" . "a") ("tag" . "a"))))
                      :scope (cursor-scope :filters '(("tag" . "a"))))))

(define-test cursor-the-case-of-a-filter-value-counts
  (false (cursor-open (cursor-token :scope (cursor-scope :filters '(("tag" . "News"))))
                      :scope (cursor-scope :filters '(("tag" . "news"))))))

(define-test cursor-capability-and-operation-cannot-run-into-one-another
  (false (cursor-open (cursor-token :scope (cursor-scope :capability "ab" :operation "c"))
                      :scope (cursor-scope :capability "a" :operation "bc"))))

(define-test cursor-a-length-over-255-octets-is-framed-whole
  "With a length of one octet these two scopes would sign the same octets."
  (let* ((filler (make-string 255 :initial-element #\f))
         (tail "zzzzz")
         (long-operation (concatenate 'string filler (string (code-char 5)) tail))
         (long-capability (concatenate 'string "c" (string (code-char 5)) filler)))
    (false (cursor-open (cursor-token :scope (cursor-scope :capability "c"
                                                          :operation long-operation))
                        :scope (cursor-scope :capability long-capability :operation tail)))))

(define-test cursor-a-scope-takes-only-what-it-says
  (flet ((scope (&rest keys)
           (apply #'cursor-scope keys)))
    (fail (scope :subject "") type-error)
    (fail (scope :capability "") type-error)
    (fail (scope :operation "") type-error)
    (fail (scope :sort "") type-error)
    (fail (scope :filters "tag") type-error)
    (fail (scope :filters '("tag")) type-error)
    (fail (scope :filters (list (cons "tag" (vector 1 2)))) type-error)
    (fail (scope :filters (list (cons 'tag "a"))) type-error)
    (let ((lone (string (code-char #xD800))))
      (fail (scope :subject lone) type-error)
      (fail (scope :capability lone) type-error)
      (fail (scope :operation lone) type-error)
      (fail (scope :sort lone) type-error)
      (fail (scope :filters (list (cons lone "a"))) type-error)
      (fail (scope :filters (list (cons "a" lone))) type-error))))

(define-test cursor-the-decoder-reads-the-vectors-of-rfc-4648
  (dolist (vector
           '(("" "") ("Zg" "f") ("Zm8" "fo") ("Zm9v" "foo") ("Zm9vYg" "foob")
     ("Zm9vYmE" "fooba") ("Zm9vYmFy" "foobar")))
    (destructuring-bind (text plain) vector
      (is equalp (map 'vector #'char-code plain)
          (konbini.lib.http::%base64url-octets text))
      (is string= text
          (konbini.lib.http::%base64url (map 'vector #'char-code plain))))))

(define-test cursor-the-decoder-refuses-what-base64url-is-not
  (dolist (text '("A" "AAAAA" "Zh" "Zm9=" "Zg==" "ab+d" "ab/d" "Zm 8"))
    (false (konbini.lib.http::%base64url-octets text)))
  (is equalp #(251 255) (konbini.lib.http::%base64url-octets "-_8")))

(define-test cursor-a-token-rewritten-in-the-other-alphabet-is-unusable
  "Some token holds - or _; with + and / in their place it is no token."
  (let ((token (find-if (lambda (token) (or (find #\- token) (find #\_ token)))
                        (mapcar (lambda (number) (cursor-token :position (list number)))
                                '(1 2 3 4 5 6 7 8)))))
    (true token)
    (false (cursor-open (substitute #\+ #\- (substitute #\/ #\_ token))))))

(define-test cursor-the-low-bits-of-the-issue-time-are-kept
  (let* ((issued (+ +cursor-now+ 1023))
         (token (cursor-token :now issued)))
    (true (cursor-open token :now (+ issued +cursor-day+ -1)))
    (false (cursor-open token :now (+ issued +cursor-day+)))))

(define-test cursor-the-greatest-length-is-4096-characters
  "A position of 3027 letters gives 4096 characters. The next length base64url
can have is 4098: 4097 characters are no octets at all."
  (let* ((position (list (make-string 3027 :initial-element #\a)))
         (token (cursor-token :position position)))
    (is = 4096 (length token))
    (is equal position (cursor-open token))
    (fail (cursor-token :position (list (make-string 3028 :initial-element #\a)))
        cursor-unencodable)
    (let ((long (konbini.lib.http::%sign
                 (cursor-key) (cursor-scope)
                 (concatenate '(simple-array (unsigned-byte 8) (*))
                              (subseq (cursor-octets token) 0 9)
                              (sb-ext:string-to-octets
                               (format nil "[\"~A\"]" (make-string 3028 :initial-element #\a)))))))
      (is = 4098 (length long))
      (false (cursor-open long)))))

(defun cursor-report (thunk)
  "The report of the TYPE-ERROR THUNK signals, or NIL."
  (handler-case (progn (funcall thunk) nil)
    (type-error (condition) (princ-to-string condition))))

(define-test cursor-octets-given-as-a-key-are-not-printed
  (let ((octets (make-array 32 :element-type '(unsigned-byte 8) :initial-element 171)))
    (dolist (report (list (cursor-report
                           (lambda () (encode-cursor octets (cursor-scope) '(1) :now 1)))
                          (cursor-report
                           (lambda () (decode-cursor octets (cursor-scope) "x" :now 1 :max-age 1)))
                          (cursor-report
                           (lambda () (read-page-request '() octets (cursor-scope) :now 1)))))
      (true report)
      (false (search "171" (or report ""))))))

(define-test cursor-a-refused-position-is-not-printed
  (let ((report (cursor-report
                 (lambda () (cursor-token :position (list "private-title" 1.5d0))))))
    (true report)
    (false (search "private-title" (or report "")))))
