(in-package #:konbini.service.koseki.tests)

;;;; The decisions of the authentication budgets. The helpers of this file are prefixed BUDGET-.

(defun budget-entry-values (entry)
  "ENTRY as data, because an entry is a value: its start, its kept failures and its held units."
  (and entry (list (entry-window-start entry) (entry-kept entry) (entry-held entry))))

(defun budget-keys (address &optional login-name)
  "The keys of one attempt, as a list: the client's and the pair's."
  (multiple-value-list (attempt-keys address :login-name login-name)))

(defun budget-shared-keys (left right &key (left-name "hana") (right-name "hana"))
  "Which budgets take an attempt from LEFT and one from RIGHT as one key: a list of :CLIENT and
:PAIR."
  (destructuring-bind ((left-client left-pair) (right-client right-pair))
      (list (budget-keys left left-name) (budget-keys right right-name))
    (append (and (eql left-client right-client) '(:client))
            (and (eql left-pair right-pair) '(:pair)))))

(defun budget-type-error-text (function)
  "The report of the TYPE-ERROR that FUNCTION signals, or NIL when it signals none."
  (handler-case (progn (funcall function) nil)
    (type-error (condition) (format nil "~A ~S" condition condition))))

;;; Keys

(define-test an-ipv6-client-counts-by-48-bits-and-its-pair-by-64
  ;; the last bit inside each prefix and the first one after it
  (is equal '(:client :pair) (budget-shared-keys "2001:db8:1:2::1" "2001:db8:1:2:8000::1"))
  (is equal '(:client :pair) (budget-shared-keys "2001:db8:1:2::1"
                                                 "2001:db8:1:2:ffff:ffff:ffff:ffff"))
  (is equal '(:client) (budget-shared-keys "2001:db8:1:2::1" "2001:db8:1:3::1"))
  (is equal '(:client) (budget-shared-keys "2001:db8:1:2::1" "2001:db8:1:8002::1"))
  (is equal '() (budget-shared-keys "2001:db8:1:2::1" "2001:db8:0:2::1"))
  (is equal '() (budget-shared-keys "2001:db8:1:2::1" "a001:db8:1:2::1"))
  ;; one address written in two ways
  (is equal '(:client :pair) (budget-shared-keys "2001:db8::1" "2001:0DB8:0:0:0:0:0:1")))

(define-test an-ipv4-client-is-its-own-key
  (is equal '(:client :pair) (budget-shared-keys "192.0.2.1" "192.0.2.1"))
  (is equal '() (budget-shared-keys "192.0.2.1" "192.0.2.0"))
  (is equal '() (budget-shared-keys "192.0.2.1" "64.0.2.1"))
  ;; the number of 0.0.0.1 is that of an IPv6 prefix, and the two are not one client
  (is equal '() (budget-shared-keys "0.0.0.1" "0:0:1::"))
  (is equal '() (budget-shared-keys "0.0.0.1" "0:0:0:1::")))

(define-test an-ipv4-mapped-address-is-its-ipv4-address
  (dolist (written '("::ffff:192.0.2.1" "::FFFF:c000:201" "0:0:0:0:0:ffff:192.0.2.1"))
    (is equal '(:client :pair) (budget-shared-keys "192.0.2.1" written)))
  (is equal '() (budget-shared-keys "::ffff:192.0.2.1" "::ffff:192.0.2.2"))
  ;; an IPv6 address one group away from a mapped one counts by its prefix
  (is equal '() (budget-shared-keys "192.0.2.1" "::fffe:c000:201"))
  (is equal '(:client :pair) (budget-shared-keys "::fffe:c000:201" "::fffe:c000:202")))

(define-test every-text-that-is-no-address-is-one-client
  (dolist (text (list "" "unknown" "192.0.2" "192.0.2.256" "192.0.2.01" "::1::" "fe80::1%eth0"
                      "::192.0.2.1" "::fffe:192.0.2.1" "::ffff:192.0.2.256" ":192.0.2.1"
                      "[::1]" 7))
    (is equal '(:client :pair) (budget-shared-keys nil text)))
  (dolist (address '("0.0.0.0" "::" "::ffff:0.0.0.0"))
    (is equal '() (budget-shared-keys nil address))))

(define-test the-pair-key-is-of-the-login-name-and-the-client-key-is-not
  (is equal '(:client) (budget-shared-keys "192.0.2.1" "192.0.2.1" :right-name "hanb"))
  (is equal '(:client) (budget-shared-keys "192.0.2.1" "192.0.2.1" :right-name ""))
  (is equal '(:client) (budget-shared-keys "2001:db8::1" "2001:db8::1" :right-name "hána"))
  (is eq nil (second (budget-keys "192.0.2.1")))
  (is eql (first (budget-keys "192.0.2.1")) (first (budget-keys "192.0.2.1" "hana")))
  ;; two representations of one text
  (is equal '(:client :pair)
      (budget-shared-keys "192.0.2.1" "192.0.2.1" :right-name (coerce "hana" 'base-string))))

(define-test the-pair-key-of-a-name-and-an-address-is-pinned
  ;; computed apart from this code: 2^194, family 1, the address, and the first 128 bits of
  ;; the SHA-256 of "hana"
  (is eql #x500000000C0000201599BA25A0D7C7D671BEE93172CA7E272
      (second (budget-keys "192.0.2.1" "hana"))))

(define-test names-that-differ-only-late-get-different-keys
  (let ((start (make-string 64 :initial-element #\a)))
    (is equal '(:client)
        (budget-shared-keys "192.0.2.1" "192.0.2.1"
                            :left-name (concatenate 'string start "b")
                            :right-name (concatenate 'string start "c")))))

(define-test ten-thousand-names-get-ten-thousand-keys
  (let ((keys (make-hash-table)))
    (dotimes (number 10000)
      (setf (gethash (second (budget-keys "192.0.2.1" (format nil "name-~D" number))) keys) t))
    (is = 10000 (hash-table-count keys))))

(define-test keys-are-integers-of-a-bounded-size-and-the-kinds-never-meet
  (dolist (address (list nil "0.0.0.0" "255.255.255.255" "::" "2001:db8::1"
                         "ffff:ffff:ffff:ffff:ffff:ffff:ffff:ffff"))
    (dolist (name (list "" "a" (make-string 100000 :initial-element (code-char #x1F4D3))
                        (string (code-char #xD800))))
      (destructuring-bind (client pair) (budget-keys address name)
        (true (typep client '(integer 0)))
        (true (typep pair '(integer 0)))
        (true (<= (integer-length client) 66))
        (true (<= 194 (integer-length pair) 195))))))

(define-test a-login-name-of-another-type-is-refused-without-being-printed
  (let ((text (budget-type-error-text
               (lambda () (attempt-keys "192.0.2.1" :login-name '("canary-name"))))))
    (true text)
    (false (search "canary" text))))

;;; The window

(define-test a-window-that-ends-forgets-kept-failures-and-carries-units-in-progress
  (let ((entry (make-budget-entry 1000 3 2)))
    (is equal '(1000 3 2) (budget-entry-values (entry-at entry 1000 60000)))
    (is equal '(1000 3 2) (budget-entry-values (entry-at entry 60999 60000)))
    (is equal '(61000 0 2) (budget-entry-values (entry-at entry 61000 60000)))
    (is eq nil (entry-at (make-budget-entry 1000 3 0) 61000 60000))
    (is equal '(1000 3 0)
        (budget-entry-values (entry-at (make-budget-entry 1000 3 0) 60999 60000)))
    (is eq nil (entry-at nil 61000 60000))))

(define-test the-next-window-starts-where-the-last-one-ended
  (let ((entry (make-budget-entry 1000 3 2)))
    (is equal '(61000 0 2) (budget-entry-values (entry-at entry 120999 60000)))
    (is equal '(121000 0 2) (budget-entry-values (entry-at entry 121000 60000)))
    (is equal '(601000 0 2) (budget-entry-values (entry-at entry 612345 60000))))
  ;; a monotonic clock may read less than zero
  (is equal '(-10 0 1) (budget-entry-values (entry-at (make-budget-entry -70 1 1) -5 60))))

(define-test retry-after-is-the-seconds-to-the-end-of-the-window-rounded-up
  (let ((entry (make-budget-entry 1000 3 0)))
    (is = 60 (entry-retry-after entry 1000 60000))
    (is = 60 (entry-retry-after entry 1999 60000))
    (is = 59 (entry-retry-after entry 2000 60000))
    (is = 2 (entry-retry-after entry 59999 60000))
    (is = 1 (entry-retry-after entry 60000 60000))
    (is = 1 (entry-retry-after entry 60999 60000))
    ;; never a zero, whatever is asked
    (is = 1 (entry-retry-after entry 61000 60000))))

;;; Units

(define-test a-count-is-the-kept-failures-and-the-held-units
  (is = 0 (entry-count nil))
  (is = 5 (entry-count (make-budget-entry 1000 3 2)))
  (is = 3 (entry-count (make-budget-entry 1000 3 0)))
  (is = 2 (entry-count (make-budget-entry 1000 0 2))))

(define-test a-unit-is-taken-in-the-present-window-or-starts-one
  (is equal '(5000 0 1) (budget-entry-values (take-unit nil 5000)))
  (is equal '(1000 3 3) (budget-entry-values (take-unit (make-budget-entry 1000 3 2) 5000))))

(define-test a-unit-that-ends-is-kept-or-gone-and-only-a-clear-forgets-failures
  (dolist (kept '(0 1 2))
    (dolist (held '(1 2 3))
      (flet ((settled (action)
               (budget-entry-values (settle-unit (make-budget-entry 1000 kept held) action))))
        (is equal (list 1000 (1+ kept) (1- held)) (settled :keep))
        (is equal (and (plusp (+ kept (1- held))) (list 1000 kept (1- held)))
            (settled :refund))
        (is equal (and (plusp (1- held)) (list 1000 0 (1- held)))
            (settled :refund-and-clear))))))

(define-test a-unit-that-is-not-held-cannot-be-settled
  (dolist (action '(:keep :refund :refund-and-clear))
    (true (budget-type-error-text (lambda () (settle-unit (make-budget-entry 1000 3 0) action))))
    (true (budget-type-error-text (lambda () (settle-unit nil action)))))
  (dolist (action '(nil :clear :failed))
    (true (budget-type-error-text
           (lambda () (settle-unit (make-budget-entry 1000 3 1) action))))))

(define-test an-outcome-has-one-action-for-each-budget-and-no-other-pair-occurs
  (is equal '((:refund-and-clear :refund) (:keep :keep) (:refund :refund))
      (mapcar (lambda (outcome) (multiple-value-list (attempt-settlement outcome)))
              '(:signed-in :failed :refunded)))
  (dolist (outcome '(nil t :keep :refund :disconnected "failed"))
    (true (budget-type-error-text (lambda () (attempt-settlement outcome))))))
