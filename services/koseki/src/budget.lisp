(in-package #:konbini.service.koseki)

;;;; The decisions of the two authentication budgets (ADR 0014, "Authentication budget"; the
;;;; state model, "Authentication budget"). Pure: the time and the limits are arguments, and an
;;;; entry is a value. attempt-budget.lisp keeps the entries and holds the lock.
;;;;
;;;; Times are milliseconds of the monotonic clock.

(defstruct (budget-entry (:constructor make-budget-entry (window-start kept held))
                         (:copier nil) (:predicate nil) (:conc-name entry-))
  "What one key has in its window: when the window started, the failures KEPT, and the units
HELD by attempts still in progress."
  (window-start 0 :type integer :read-only t)
  (kept 0 :type (integer 0) :read-only t)
  (held 0 :type (integer 0) :read-only t))

(defun %group-numbers (text separator radix)
  "The numbers in base RADIX that SEPARATOR divides TEXT into; none for the empty TEXT."
  (serapeum:nlet next ((end (length text)) (numbers '()))
    (let* ((at (position separator text :from-end t :end end))
           (start (if at (1+ at) 0)))
      (cond ((= start end) numbers)
            (at (next at (cons (parse-integer text :start start :end end :radix radix) numbers)))
            (t (cons (parse-integer text :start start :end end :radix radix) numbers))))))

(defun %address-number (text)
  "The number of TEXT, a dotted IPv4 address or IPv6 groups without a dotted tail, as
konbini.lib.config reads the two, or NIL. Which of them it is, a colon in TEXT says."
  (flet ((join (numbers base)
           (reduce (lambda (number group) (+ (* base number) group)) numbers :initial-value 0)))
    (cond ((not (nth-value 1 (konbini.lib.config:parse-config-value :ip-address text))) nil)
          ((not (find #\: text)) (join (%group-numbers text #\. 10) 256))
          (t
           (let* ((gap (search "::" text))
                  (left (%group-numbers (subseq text 0 gap) #\: 16))
                  (right (if gap (%group-numbers (subseq text (+ gap 2)) #\: 16) '())))
             ;; the gap stands for the groups that are missing
             (+ (ash (join left 65536) (* 16 (- 8 (length left))))
                (join right 65536)))))))

(defun %ipv6-number (text)
  "The number of TEXT, an IPv6 address that may end in a dotted IPv4 one, or NIL."
  (let* ((colon (position #\: text :from-end t))
         (tail (and (find #\. text) (%address-number (subseq text (1+ colon))))))
    (if tail
        (let ((head (%address-number (concatenate 'string (subseq text 0 (1+ colon)) "0:0"))))
          (and head (+ head tail)))
        (%address-number text))))

(defun %client-parts (address)
  "What identifies the client of ADDRESS, as three values: its family, 0 for no address, 1 for
IPv4 and 2 for IPv6; its number in the per-client key; and its number in the pair's. A number
has at most 64 bits."
  (let* ((ipv6? (and (stringp address) (find #\: address)))
         (number (cond (ipv6? (%ipv6-number address))
                       ((stringp address) (%address-number address))))
         (mapped? (and ipv6? number (= #xFFFF (ash number -32)))))
    (cond ((null number) (values 0 0 0))
          (mapped? (let ((ipv4 (ldb (byte 32 0) number))) (values 1 ipv4 ipv4)))
          ;; a dotted tail is read in a mapped address only, as the transport stage reads it
          ((and ipv6? (find #\. address)) (values 0 0 0))
          (ipv6? (values 2 (ash number -80) (ash number -64)))
          (t (values 1 number number)))))

(defun %login-name-number (login-name)
  "The first 128 bits of the SHA-256 of the UTF-8 of LOGIN-NAME. A character that UTF-8 cannot
encode, a lone surrogate, counts as U+FFFD: the encoder's error would print it."
  (reduce (lambda (number octet) (+ (* 256 number) octet))
          (ironclad:digest-sequence
           :sha256 (sb-ext:string-to-octets
                    login-name :external-format '(:utf-8 :replacement #\ufffd)))
          :end 16 :initial-value 0))

(defun attempt-keys (client-address &key login-name)
  "The keys of one attempt, as two values: the per-client key, and the key of the pair of
LOGIN-NAME and client, or NIL without a LOGIN-NAME (a setup-token redemption). Keys are
integers, compared with EQL, of a bounded size whatever was sent; the two kinds never meet.

- CLIENT-ADDRESS is the text the application's transport stage gives: dotted IPv4, or IPv6. An
  IPv4 address counts as it is. An IPv4-mapped IPv6 address, written either way, is its IPv4
  address. Any other IPv6 address counts by its first 48 bits in the per-client key and by its
  first 64 bits in the pair's.
- LOGIN-NAME is the name after normalization, whether or not such an account exists. The pair's
  key holds the first 128 bits of the SHA-256 of its UTF-8, so a long name takes no more
  memory than a short one and no name is kept.
- A CLIENT-ADDRESS that is NIL or no address counts as one client, the same for all: it can
  only make the limit stricter. ADR 0014 refuses such a request before it reaches Koseki."
  ;; not a CHECK-TYPE, whose report would print the name
  (unless (typep login-name '(or null string))
    (error 'type-error :datum (type-of login-name) :expected-type '(or null string)))
  (multiple-value-bind (family client pair) (%client-parts client-address)
    ;; the client's key is FAMILY and 64 bits; the pair's is a 1, FAMILY, 64 bits and 128 bits
    (values (logior (ash family 64) client)
            (and login-name
                 (logior (ash 1 194) (ash family 192) (ash pair 128)
                         (%login-name-number login-name))))))

(defun entry-at (entry now window-ms)
  "ENTRY as it stands at NOW: itself while its window lasts (NOW is before its start plus
WINDOW-MS). Once the window has ended its kept failures are gone, and units still held carry
into the next window, which starts where the last one ended: the greatest start plus a whole
number of WINDOW-MS that is not after NOW. NIL when that leaves neither a kept failure nor a
held unit, and for an ENTRY of NIL: the key has no entry, and its next unit starts a window."
  (%require-unprinted entry '(or null budget-entry))
  (%require-unprinted now 'integer)
  (%require-unprinted window-ms '(integer 1))
  (cond ((null entry) nil)
        ((< now (+ (entry-window-start entry) window-ms)) entry)
        ((zerop (entry-held entry)) nil)
        (t (let ((passed (floor (- now (entry-window-start entry)) window-ms)))
             (make-budget-entry (+ (entry-window-start entry) (* passed window-ms))
                                0 (entry-held entry))))))

(defun entry-count (entry)
  "The count of ENTRY, its kept failures and held units; 0 for NIL. A key whose count is at or
above its limit takes no further unit."
  (%require-unprinted entry '(or null budget-entry))
  (if entry (+ (entry-kept entry) (entry-held entry)) 0))

(defun entry-retry-after (entry now window-ms)
  "The whole seconds from NOW until the window of ENTRY ends, rounded up, at least 1."
  (%require-unprinted entry 'budget-entry)
  (%require-unprinted now 'integer)
  (%require-unprinted window-ms '(integer 1))
  (max 1 (values (ceiling (- (+ (entry-window-start entry) window-ms) now) 1000))))

(declaim (notinline take-unit))
(defun take-unit (entry now)
  "ENTRY, as ENTRY-AT gave it for NOW, with one more unit held; for NIL a new entry whose
window starts at NOW. It checks no limit. Never inlined: the test of the race stops a thread
here, between the check and the reservation."
  (%require-unprinted entry '(or null budget-entry))
  (%require-unprinted now 'integer)
  (if entry
      (make-budget-entry (entry-window-start entry) (entry-kept entry) (1+ (entry-held entry)))
      (make-budget-entry now 0 1)))

(defun settle-unit (entry action)
  "ENTRY after one of its held units has ended with ACTION, or NIL when nothing is left in it:

  :KEEP              the unit becomes a kept failure
  :REFUND            the unit is gone; kept failures stay
  :REFUND-AND-CLEAR  the unit is gone and so are the kept failures; units held by others stay

An ENTRY that holds no unit is a TYPE-ERROR: a unit would be settled twice."
  (%require-unprinted entry 'budget-entry)
  (let ((start (entry-window-start entry))
        (kept (entry-kept entry))
        (held (entry-held entry)))
    (%require-unprinted held '(integer 1))
    (let ((kept-after (ecase action
                        (:keep (1+ kept))
                        (:refund kept)
                        (:refund-and-clear 0)))
          (held-after (1- held)))
      (and (plusp (+ kept-after held-after))
           (make-budget-entry start kept-after held-after)))))

(defun attempt-settlement (outcome)
  "What OUTCOME does to an attempt's units, as two values, the action of the pair's unit and of
the client's, each as SETTLE-UNIT takes it:

  :SIGNED-IN  :REFUND-AND-CLEAR  :REFUND   a sign-in succeeded
  :FAILED     :KEEP              :KEEP     a guess that did not match, any other PWD-05 guard,
                                           a redemption that failed on its token
  :REFUNDED   :REFUND            :REFUND   every other end: no hash slot, no storage after a
                                           match, a password change or own deletion that
                                           succeeded, a redemption that succeeded or failed on
                                           the policy, an own deletion refused by last_admin
                                           (decision 25), an error before any result

Another OUTCOME is a TYPE-ERROR."
  (%require-unprinted outcome '(member :signed-in :failed :refunded))
  (ecase outcome
    (:signed-in (values :refund-and-clear :refund))
    (:failed (values :keep :keep))
    (:refunded (values :refund :refund))))
