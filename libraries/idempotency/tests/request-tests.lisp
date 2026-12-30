(in-package #:konbini.lib.idempotency.tests)

;;;; The key, the name of a record and the digest of a request (ADR 0003,
;;;; "Idempotency and retries"; MD-LIF-109).

(define-test a-key-is-1-to-128-visible-ascii-characters
  (dolist (key (list "a" "!" "~" "01993d53-1c2d-7b44-a6e0-3d0a5b7c9e21"
                     (make-string 128 :initial-element #\x)))
    (is eq t (idempotency-key? key) "~S" key))
  (dolist (key (list "" (make-string 129 :initial-element #\x) " " "a b" "a " " a"
                     (string (code-char #x20)) (string (code-char #x7F))
                     (string (code-char #x1F)) (string (code-char 0)) (string (code-char #x80))
                     "clé" "a	b" nil :key 5 '(#\a) #(1 2)))
    (is eq nil (idempotency-key? key) "~S" key))
  ;; every code up to 255, alone
  (dotimes (code 256)
    (is eq (<= #x21 code #x7E) (idempotency-key? (string (code-char code))) "~D" code)))

(define-test a-record-name-keeps-its-five-parts-as-text
  (let* ((key (copy-seq "key-1"))
         (name (name-of :key key)))
    (setf (char key 0) #\X)
    (is equal '("s-1" "POST" "/api/v1/things" "things.create" "key-1")
        (list (record-name-subject name) (record-name-method name) (record-name-path name)
              (record-name-operation name) (record-name-key name)))
    ;; what a service kept makes the name again
    (is equal "POST" (record-name-method (name-of :method (record-name-method name))))
    (setf (char (record-name-key name) 0) #\Y)
    (is equal "key-1" (record-name-key name))
    (is eq name (keyed-request-name (keyed-of :name name)))))

(define-test a-part-that-a-record-cannot-hold-is-named-and-not-shown
  (let ((surrogate (string (code-char #xD800))) (nul (string (code-char 0))))
    (dolist (member '(:subject :path :operation))
      (dolist (bad (list nil "" 5 :x surrogate nul))
        (is eq member (invalid-member (lambda () (name-of member bad))) "~A ~S" member bad)))
    (dolist (bad (list nil "" 5 "post" :|post| "PO ST" "POST1"))
      (is eq :method (invalid-member (lambda () (name-of :method bad))) "~S" bad))
    (dolist (bad (list nil "" "a b" (make-string 129 :initial-element #\x)))
      (is eq :key (invalid-member (lambda () (name-of :key bad))) "~S" bad))
    (dolist (bad (list nil "{}" '(1) #(1 2)))
      (is eq :body (invalid-member (lambda () (make-keyed-request (name-of) :body bad))) "~S" bad))
    ;; a reader given another value names what it wanted
    (dolist (row (list (list :name #'record-name-subject) (list :name #'record-name-method)
                       (list :name #'record-name-path) (list :name #'record-name-operation)
                       (list :name #'record-name-key) (list :request #'keyed-request-name)
                       (list :response #'stored-response-status)
                       (list :response #'stored-response-headers)
                       (list :response #'stored-response-media-type)
                       (list :response #'stored-response-body)))
      (is eq (first row) (invalid-member (lambda () (funcall (second row) "SECRETKEY")))))
    (dolist (bad (list 5 :x surrogate))
      (is eq :query (invalid-member (lambda () (keyed-of :query bad))))
      (is eq :validator (invalid-member (lambda () (keyed-of :validator bad))))))
  (is eq :name (invalid-member (lambda () (make-keyed-request nil :body (octets-of))))))

(define-test nothing-of-a-request-is-printed
  (dolist (row (list (list "RECORD-NAME" (name-of)) (list "KEYED-REQUEST" (keyed-of))
                     (list "STORED-RESPONSE" (response-of "hush"))))
    (destructuring-bind (type value) row
      ;; the type and nothing else: a digest is not shown either
      (is equal (format nil "#<~A>" type)
          (remove #\Space (let ((*package* (find-package '#:konbini.lib.idempotency)))
                            (prin1-to-string value)))))))

;;; The digest

(defun digest-input (body query validator)
  "The octets that the digest of a request is made of, as a list."
  (mapcan (lambda (part) (coerce part 'list))
          (konbini.lib.idempotency::digest-parts body query validator)))

(define-test the-digest-is-of-the-parts-with-their-lengths
  (is equal (coerce (octets-of "2:{}" 10 "3:a=1" 10 "4:\"v1\"" 10) 'list)
      (digest-input (octets-of "{}") "a=1" "\"v1\""))
  (is equal (coerce (octets-of "0:" 10 "-" 10 "-" 10) 'list) (digest-input (octets-of) nil nil))
  ;; the length is of octets, not of characters
  (is equal (coerce (octets-of "0:" 10 "2:" #xC3 #xA9 10 "0:" 10) 'list)
      (digest-input (octets-of) "é" ""))
  ;; SHA-256 of those octets, by sha256sum
  (is equalp (octets-of #xF0 #xD9 #x97 #x55 #x02 #xDB #x74 #x8B
                        #x59 #xC5 #xE4 #x03 #x3A #xC6 #x6A #xAD
                        #x1D #xD4 #xF7 #xEE #x74 #xE9 #xAB #x98
                        #xCF #x36 #x0C #x48 #xE8 #x17 #x73 #xF3)
      (konbini.lib.idempotency::request-digest (octets-of "{}") "a=1" "\"v1\"")))

(define-test two-requests-never-give-one-input
  ;; texts of the characters that the framing itself uses
  (let* ((text (gen-list (gen-choice (list (char-code #\1) (char-code #\2) (char-code #\:)
                                           (char-code #\-) 10))
                         4))
         (optional (lambda (source)
                     (if (= 0 (funcall (gen-integer 0 3) source))
                         :absent
                         (funcall text source)))))
    (flet ((input (triple)
             (destructuring-bind (body query validator) triple
               (flet ((text-of (codes)
                        (if (eq :absent codes) nil (map 'string #'code-char codes))))
                 (digest-input (apply #'octets-of body) (text-of query) (text-of validator))))))
      (true (check-property "distinct requests have distinct digest inputs"
                            (gen-tuple text optional optional text optional optional)
                            (lambda (parts)
                              (let ((one (subseq parts 0 3)) (other (subseq parts 3)))
                                (eq (equal one other) (equal (input one) (input other)))))
                            :cases 3000))
      ;; the pairs that a plain concatenation, or a separator alone, confuses
      (dolist (pair '((((1) (2) :absent) ((1 2) () :absent))
                      ((() :absent :absent) (() () :absent))
                      ((() () :absent) (() :absent ()))
                      (((10) :absent :absent) (() (10) :absent))
                      ((() (45) :absent) (() :absent (45)))
                      ;; a part that holds a separator and the start of the next
                      (((10 58) () :absent) (() (10 58) :absent))
                      (((10 45) () :absent) (() (10 45) :absent))))
        (false (equal (input (first pair)) (input (second pair))) "~S" pair)))))
