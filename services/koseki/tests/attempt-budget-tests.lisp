(in-package #:konbini.service.koseki.tests)

;;;; The table of the authentication budgets. The helpers of this file are prefixed ATTEMPTS-.

(defun attempts-budget (clock &key (pair-limit 5) (client-limit 100) (window-ms 60000)
                                (max-entries 1000))
  (make-attempt-budget :clock (clock-function clock) :pair-limit pair-limit
                       :client-limit client-limit :window-ms window-ms
                       :max-entries max-entries))

(defun attempts-address (number)
  "An IPv4 address of its own for each NUMBER below 2^24."
  (format nil "10.~D.~D.~D" (ldb (byte 8 16) number) (ldb (byte 8 8) number)
          (ldb (byte 8 0) number)))

(defun attempts-reserve! (budget count address &optional login-name)
  "The tickets of COUNT attempts, each of which must be admitted."
  (mapcar (lambda (index)
            (declare (ignore index))
            (let ((ticket (reserve-attempt! budget address :login-name login-name)))
              (true ticket)
              ticket))
          (alexandria:iota count)))

(defun attempts-fail! (budget count address &optional login-name)
  "Let COUNT attempts be admitted and fail."
  (dolist (ticket (attempts-reserve! budget count address login-name))
    (true (settle-attempt! budget ticket :failed))))

(defun attempts-room! (budget address &optional login-name)
  "How many more attempts BUDGET admits now. They are refunded, so nothing changes. Without a
LOGIN-NAME it is the room of the client alone."
  (let ((tickets (nlet admit ((tickets '()))
                   (let ((ticket (reserve-attempt! budget address :login-name login-name)))
                     (if ticket (admit (cons ticket tickets)) tickets)))))
    (dolist (ticket tickets) (settle-attempt! budget ticket :refunded))
    (length tickets)))

(defun attempts-refusal (budget address &optional login-name)
  "The seconds with which BUDGET refuses an attempt, or :ADMITTED."
  (multiple-value-bind (ticket seconds) (reserve-attempt! budget address :login-name login-name)
    (if ticket :admitted seconds)))

;;; Admission

(define-test the-last-unit-of-a-key-admits-one-attempt
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 1 :client-limit 10)))
    (advance-clock! clock 500)
    (let ((ticket (reserve-attempt! budget "192.0.2.1" :login-name "hana")))
      (true ticket)
      (advance-clock! clock 100)
      (is equal '(nil 60) (multiple-value-list
                           (reserve-attempt! budget "192.0.2.1" :login-name "hana")))
      (true (settle-attempt! budget ticket :refunded))
      (true (reserve-attempt! budget "192.0.2.1" :login-name "hana")))))

(define-test a-refusal-by-either-budget-reserves-nothing-in-the-other
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 2 :client-limit 5)))
    (attempts-fail! budget 2 "192.0.2.1" "hana")
    (is = 60 (attempts-refusal budget "192.0.2.1" "hana"))
    (is = 3 (attempts-room! budget "192.0.2.1"))
    (attempts-fail! budget 3 "192.0.2.1")
    (is = 60 (attempts-refusal budget "192.0.2.1" "yuki"))
    ;; no entry was made for the pair of the refused attempt
    (is = 2 (tracked-entry-count budget))))

(define-test failures-from-one-address-refuse-no-other-address
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 2 :client-limit 5)))
    (attempts-fail! budget 2 "192.0.2.1" "hana")
    (is = 2 (attempts-room! budget "192.0.2.2" "hana"))))

(define-test one-client-that-fails-under-many-names-reaches-its-own-limit
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 2 :client-limit 4)))
    (dolist (name '("a" "b" "c" "d")) (attempts-fail! budget 1 "2001:db8:1:1::1" name))
    (is = 60 (attempts-refusal budget "2001:db8:1:2::1" "e"))
    (is = 60 (attempts-refusal budget "2001:db8:1:3::1"))
    (is = 4 (attempts-room! budget "2001:db8:2:1::1"))))

(define-test retry-after-is-the-later-end-when-both-limits-are-reached
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 1 :client-limit 2)))
    ;; the client's window starts at 0 and the pair's at 20 seconds
    (attempts-fail! budget 1 "192.0.2.1")
    (advance-clock! clock 20000)
    (attempts-fail! budget 1 "192.0.2.1" "hana")
    (advance-clock! clock 10000)
    (is = 50 (attempts-refusal budget "192.0.2.1" "hana"))
    ;; the client's limit alone
    (is = 30 (attempts-refusal budget "192.0.2.1" "yuki"))))

(define-test a-window-ends-at-its-own-instant
  (let* ((clock (make-fake-clock 7))
         (budget (attempts-budget clock :pair-limit 2)))
    (attempts-fail! budget 1 "192.0.2.1" "hana")
    (advance-clock! clock 30000)
    (attempts-fail! budget 1 "192.0.2.1" "hana")
    (advance-clock! clock 29999)
    (is = 1 (attempts-refusal budget "192.0.2.1" "hana"))
    (advance-clock! clock 1)
    ;; the second failure started no window of its own
    (is = 2 (attempts-room! budget "192.0.2.1" "hana"))
    (is = 100 (attempts-room! budget "192.0.2.1"))))

(define-test a-key-with-nothing-left-in-it-starts-a-new-window
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 1)))
    (settle-attempt! budget (reserve-attempt! budget "192.0.2.1" :login-name "hana") :refunded)
    (is = 0 (tracked-entry-count budget))
    (advance-clock! clock 30000)
    (attempts-fail! budget 1 "192.0.2.1" "hana")
    (is = 60 (attempts-refusal budget "192.0.2.1" "hana"))))

;;; Settlement: each row of ADR 0014's table, under every combination of what the keys held
;;; before, of the other attempts in progress, and of a window that ends in between.

(defun attempts-row-holds? (login-name outcome pair-effect client-effect
                            &key kept held rolls? disconnected?)
  "Let one attempt end with OUTCOME, beside KEPT failures and HELD attempts of the same keys, after
the end of a window when ROLLS?. True when each budget then has the count its effect says: :KEPT,
:REFUNDED or :CLEARED."
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 9 :client-limit 20)))
    (attempts-fail! budget kept "192.0.2.1" login-name)
    (attempts-reserve! budget held "192.0.2.1" login-name)
    (let ((ticket (reserve-attempt! budget "192.0.2.1" :login-name login-name))
          (kept-now (if rolls? 0 kept)))
      (when rolls? (advance-clock! clock 60000))
      (flet ((count-after (effect)
               (+ held (ecase effect (:kept (1+ kept-now)) (:refunded kept-now) (:cleared 0)))))
        ;; a disconnect settles nothing: the unit stays until the attempt's own outcome
        (and (or (not disconnected?)
                 (= (- 20 (attempts-room! budget "192.0.2.1")) (+ kept-now held 1)))
             (eq t (settle-attempt! budget ticket outcome))
             (= (count-after client-effect) (- 20 (attempts-room! budget "192.0.2.1")))
             (or (null login-name)
                 (= (count-after pair-effect)
                    (- 9 (attempts-room! budget "192.0.2.1" login-name)))))))))

(defun attempts-check-row (login-name outcome pair-effect client-effect &key disconnected?)
  "Assert on ATTEMPTS-ROW-HOLDS? under every combination."
  (dolist (kept '(0 1 3))
    (dolist (held '(0 1 2))
      (dolist (rolls? '(nil t))
        (true (attempts-row-holds? login-name outcome pair-effect client-effect
                                   :kept kept :held held :rolls? rolls?
                                   :disconnected? disconnected?)
              "kept ~D, held ~D, rolls? ~A" kept held rolls?)))))

(define-test settlement-row-a-sign-in-succeeds
  (attempts-check-row "hana" :signed-in :cleared :refunded))

(define-test settlement-row-a-wrong-password-at-sign-in
  (attempts-check-row "hana" :failed :kept :kept))

(define-test settlement-row-an-unknown-name-is-counted-under-the-name-that-was-sent
  (attempts-check-row "no such account" :failed :kept :kept))

(define-test settlement-row-a-refused-attempt-reserved-nothing
  (dolist (kept '(0 1 2))
    (let* ((clock (make-fake-clock 0))
           (budget (attempts-budget clock :pair-limit 2 :client-limit 9)))
      (attempts-fail! budget kept "192.0.2.1" "hana")
      (attempts-reserve! budget (- 2 kept) "192.0.2.1" "hana")
      (is eq nil (reserve-attempt! budget "192.0.2.1" :login-name "hana"))
      (is = 7 (attempts-room! budget "192.0.2.1"))
      ;; and there is no ticket to settle
      (dolist (outcome '(:signed-in :failed :refunded))
        (true (budget-type-error-text (lambda () (settle-attempt! budget nil outcome))))))))

(define-test settlement-row-no-hash-slot
  (attempts-check-row "hana" :refunded :refunded :refunded))

(define-test settlement-row-a-storage-failure-after-a-match
  (attempts-check-row "hana" :refunded :refunded :refunded))

(define-test settlement-row-a-client-that-disconnects-changes-nothing
  (attempts-check-row "hana" :failed :kept :kept :disconnected? t)
  (attempts-check-row "hana" :signed-in :cleared :refunded :disconnected? t)
  (attempts-check-row "hana" :refunded :refunded :refunded :disconnected? t))

(define-test settlement-row-a-password-change-or-own-deletion-succeeds
  (attempts-check-row "hana" :refunded :refunded :refunded))

(define-test settlement-row-a-guard-at-a-password-change-or-own-deletion
  (attempts-check-row "hana" :failed :kept :kept))

(define-test settlement-row-a-redemption-succeeds
  (attempts-check-row nil :refunded nil :refunded))

(define-test settlement-row-a-redemption-fails-on-its-token
  (attempts-check-row nil :failed nil :kept))

(define-test settlement-row-a-redemption-fails-on-the-policy
  (attempts-check-row nil :refunded nil :refunded))

(define-test the-first-settlement-stands
  (dolist (first '(:signed-in :failed :refunded))
    (dolist (later '(:signed-in :failed :refunded))
      (let* ((clock (make-fake-clock 0))
             (budget (attempts-budget clock)))
        (attempts-fail! budget 1 "192.0.2.1" "hana")
        (attempts-reserve! budget 1 "192.0.2.1" "hana")
        (let ((ticket (reserve-attempt! budget "192.0.2.1" :login-name "hana")))
          (is eq t (settle-attempt! budget ticket first))
          (let ((rooms (list (attempts-room! budget "192.0.2.1" "hana")
                             (attempts-room! budget "192.0.2.1"))))
            (is eq nil (settle-attempt! budget ticket later))
            (is equal rooms (list (attempts-room! budget "192.0.2.1" "hana")
                                  (attempts-room! budget "192.0.2.1")))))))))

(define-test an-outcome-that-is-none-settles-nothing
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock))
         (ticket (reserve-attempt! budget "192.0.2.1" :login-name "hana")))
    (true (budget-type-error-text (lambda () (settle-attempt! budget ticket :disconnected))))
    (is eq t (settle-attempt! budget ticket :refunded))
    (is = 0 (tracked-entry-count budget))))

(define-test an-attempt-that-is-never-settled-holds-its-unit-in-every-window
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 2)))
    (let ((ticket (reserve-attempt! budget "192.0.2.1" :login-name "hana")))
      (attempts-fail! budget 1 "192.0.2.1" "hana")
      (is = 60 (attempts-refusal budget "192.0.2.1" "hana"))
      (dotimes (window 3)
        (advance-clock! clock 60000)
        (is = 1 (attempts-room! budget "192.0.2.1" "hana")))
      ;; a unit that ends in a later window is that window's failure, and leaves with it
      (advance-clock! clock 45000)
      (true (settle-attempt! budget ticket :failed))
      (is = 1 (attempts-room! budget "192.0.2.1" "hana"))
      (advance-clock! clock 14999)
      (is = 1 (attempts-room! budget "192.0.2.1" "hana"))
      (advance-clock! clock 1)
      (is = 2 (attempts-room! budget "192.0.2.1" "hana")))))

;;; The bound

(define-test the-table-never-holds-more-than-its-bound
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :client-limit 1 :max-entries 3)))
    (dotimes (number 3)
      (attempts-fail! budget 1 (attempts-address number))
      (advance-clock! clock 10))
    ;; at the bound every key is still held
    (is = 3 (tracked-entry-count budget))
    (dotimes (number 3) (is eql 60 (attempts-refusal budget (attempts-address number))))
    ;; one past it, the entry whose window started earliest goes, and no other
    (attempts-fail! budget 1 (attempts-address 3))
    (is = 3 (tracked-entry-count budget))
    (dolist (number '(1 2 3)) (is eql 60 (attempts-refusal budget (attempts-address number))))
    (is eq :admitted (attempts-refusal budget (attempts-address 0)))
    (is = 3 (tracked-entry-count budget))))

(define-test an-ended-window-leaves-before-a-live-one
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :client-limit 2 :max-entries 3))
         ;; in progress, so it outlives its window; its next one starts at 60 seconds
         (carried (first (attempts-reserve! budget 1 (attempts-address 0)))))
    (advance-clock! clock 10)
    (attempts-fail! budget 2 (attempts-address 1))
    (advance-clock! clock 30000)
    (attempts-fail! budget 2 (attempts-address 2))
    (advance-clock! clock 30000)
    ;; the windows of 0 and 1 have ended: 1 leaves, 0 has moved on, 2 is live
    (attempts-fail! budget 2 (attempts-address 3))
    (is = 3 (tracked-entry-count budget))
    (is eql 30 (attempts-refusal budget (attempts-address 2)))
    (is = 1 (attempts-room! budget (attempts-address 0)))
    ;; now 2 is the earliest, before 0, whose window started again
    (attempts-fail! budget 2 (attempts-address 4))
    (is = 1 (attempts-room! budget (attempts-address 0)))
    (true (settle-attempt! budget carried :refunded))
    (is = 2 (tracked-entry-count budget))
    (is = 2 (attempts-room! budget (attempts-address 2)))))

(define-test entries-leave-by-their-windows-starts-whatever-left-before-them
  ;; Attempts that are refunded leave holes anywhere in the order. The entries that stay must
  ;; still go one by one, the earliest first. A smaller table rarely has a hole that the last
  ;; node of the heap must climb from.
  (dotimes (seed 200)
    (let* ((source (make-random-source seed))
           (clock (make-fake-clock 0))
           (budget (attempts-budget clock :client-limit 1 :max-entries 64))
           (tickets (mapcar (lambda (number)
                              (advance-clock! clock 10)
                              (reserve-attempt! budget (attempts-address number)))
                            (alexandria:iota 64)))
           (refunded (remove-duplicates
                      (mapcar (lambda (index)
                                (declare (ignore index))
                                (draw-below source 64))
                              (alexandria:iota 64))))
           (left (remove-if (lambda (number) (member number refunded)) (alexandria:iota 64))))
      (dolist (number refunded)
        (settle-attempt! budget (nth number tickets) :refunded))
      (dotimes (step (length refunded))
        (advance-clock! clock 10)
        (reserve-attempt! budget (attempts-address (+ 100 step))))
      ;; as many leave as SEED says; the others are asked for only then, since a look at an
      ;; entry puts its node in order
      (let ((leaving (mod seed (length left))))
        (dotimes (step leaving)
          (advance-clock! clock 10)
          (reserve-attempt! budget (attempts-address (+ 200 step))))
        ;; an entry that is held refuses its client
        (true (every (lambda (number)
                       (integerp (attempts-refusal budget (attempts-address number))))
                     (nthcdr leaving left))
              "the seed ~D" seed)))))

(define-test an-attempt-never-evicts-its-own-other-key
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 1 :client-limit 2 :max-entries 2)))
    ;; the client's entry is the earliest of a full table when the new pair needs room
    (attempts-fail! budget 1 "192.0.2.1")
    (advance-clock! clock 10)
    (attempts-fail! budget 1 "192.0.2.2")
    (advance-clock! clock 10)
    (attempts-fail! budget 1 "192.0.2.1" "hana")
    (is = 2 (tracked-entry-count budget))
    (is eql 60 (attempts-refusal budget "192.0.2.1" "yuki")))
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :max-entries 2)))
    ;; two new keys fit in a table of two
    (attempts-fail! budget 1 "192.0.2.1" "hana")
    (attempts-fail! budget 1 "192.0.2.2" "hana")
    (is = 2 (tracked-entry-count budget))
    (is = 4 (attempts-room! budget "192.0.2.2" "hana"))))

(define-test an-evicted-entrys-ticket-settles-nothing-in-the-keys-new-entry
  (dolist (outcome '(:signed-in :failed :refunded))
    (let* ((clock (make-fake-clock 0))
           (budget (attempts-budget clock :max-entries 2))
           (evicted (reserve-attempt! budget "192.0.2.1" :login-name "hana")))
      (attempts-fail! budget 1 "192.0.2.2" "hana")
      ;; the first pair again: new entries under the same keys, a failure and a unit in each
      (attempts-fail! budget 1 "192.0.2.1" "hana")
      (attempts-reserve! budget 1 "192.0.2.1" "hana")
      (is eq t (settle-attempt! budget evicted outcome))
      (is = 3 (attempts-room! budget "192.0.2.1" "hana"))
      (is = 98 (attempts-room! budget "192.0.2.1")))))

(defun attempts-count-calls (name function)
  "How often FUNCTION calls the function NAME."
  (let ((calls 0))
    (sb-int:encapsulate name 'attempts-count
                        (lambda (function &rest arguments)
                          (incf calls)
                          (apply function arguments)))
    (unwind-protect (funcall function)
      (sb-int:unencapsulate name 'attempts-count))
    calls))

(define-test no-reservation-walks-a-full-table
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :max-entries 1000)))
    (dotimes (number 1000) (attempts-fail! budget 1 (attempts-address number)))
    (flet ((entries-looked-at (number)
             (attempts-count-calls
              'entry-at
              (lambda ()
                (true (reserve-attempt! budget (attempts-address number) :login-name "hana"))))))
      (true (<= (entries-looked-at 1000) 10))
      ;; every window ends at once, and the reservations that follow share the work
      (advance-clock! clock 60000)
      (true (<= 1 (entries-looked-at 1001) 10))
      (true (< (tracked-entry-count budget) 1000))
      (dotimes (step 500) (reserve-attempt! budget (attempts-address (+ 2000 step))))
      ;; what is left is the 500 and the two attempts of two entries each
      (is = 504 (tracked-entry-count budget)))))

;;; What is printed

(define-test nothing-of-the-budget-prints-an-address-or-a-name
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock))
         (ticket (reserve-attempt! budget "192.0.2.1" :login-name "hana"))
         (keys (budget-keys "192.0.2.1" "hana")))
    (is equal "#<ATTEMPT-BUDGET>" (prin1-to-string budget))
    (is equal "#<ATTEMPT-TICKET>" (prin1-to-string ticket))
    (dolist (text (list (prin1-to-string budget) (prin1-to-string ticket)
                        (let ((*print-readably* nil) (*print-pretty* t))
                          (format nil "~S" (list budget ticket)))
                        (budget-type-error-text (lambda () (settle-attempt! budget ticket :no)))
                        (budget-type-error-text
                         (lambda () (settle-attempt! ticket ticket :failed)))
                        (budget-type-error-text
                         (lambda () (settle-attempt! budget budget :failed)))))
      (true (stringp text))
      (dolist (secret (list* "192" "hana" "WINDOW" (mapcar #'princ-to-string keys)))
        (false (search secret text))))))

(define-test the-arguments-of-a-budget-are-checked
  (flet ((refused? (&rest changes)
           (budget-type-error-text
            (lambda ()
              (apply #'make-attempt-budget
                     (append changes (list :clock (constantly 0) :pair-limit 1 :client-limit 1
                                           :window-ms 1 :max-entries 2)))))))
    (false (refused?))
    (dolist (change '((:clock nil) (:pair-limit 0) (:client-limit 0) (:window-ms 0)
                      (:max-entries 1) (:pair-limit nil)))
      (true (apply #'refused? change)))))

;;; Many at once

(define-test the-check-and-the-reservation-are-one-step
  ;; The first thread is stopped between its check and its reservation, at TAKE-UNIT, while a
  ;; second one asks for the same last unit. Under one lock the second waits, so the wait for it
  ;; runs out; that is why it is bounded, and its length changes no verdict.
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 1))
         (stopped (sb-thread:make-semaphore))
         (go-on (sb-thread:make-semaphore))
         (rival-asks (sb-thread:make-semaphore))
         (rival-done (sb-thread:make-semaphore))
         (first-thread nil))
    (flet ((ask () (and (reserve-attempt! budget "192.0.2.1" :login-name "hana") :admitted)))
      (sb-int:encapsulate 'take-unit 'attempts-barrier
                          (lambda (function &rest arguments)
                            (when (eq sb-thread:*current-thread* first-thread)
                              (sb-thread:signal-semaphore stopped)
                              (sb-thread:wait-on-semaphore go-on :timeout 30))
                            (apply function arguments)))
      (unwind-protect
           (let* ((ready (sb-thread:make-semaphore))
                  (first (sb-thread:make-thread
                          (lambda ()
                            (sb-thread:wait-on-semaphore ready :timeout 30)
                            (ask)))))
             (setf first-thread first)
             (sb-thread:signal-semaphore ready)
             (true (sb-thread:wait-on-semaphore stopped :timeout 30))
             (let ((rival (sb-thread:make-thread
                           (lambda ()
                             (sb-thread:signal-semaphore rival-asks)
                             (prog1 (ask) (sb-thread:signal-semaphore rival-done))))))
               (true (sb-thread:wait-on-semaphore rival-asks :timeout 30))
               (false (sb-thread:wait-on-semaphore rival-done :timeout 1/2))
               ;; once for each of the two keys
               (sb-thread:signal-semaphore go-on 2)
               (is eq :admitted (sb-thread:join-thread first :timeout 30 :default :late))
               (is eq nil (sb-thread:join-thread rival :timeout 30 :default :late))))
        (sb-int:unencapsulate 'take-unit 'attempts-barrier)))))

(define-test of-many-attempts-at-once-the-last-unit-admits-one
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit 5))
         (gate (sb-thread:make-semaphore)))
    (attempts-fail! budget 4 "192.0.2.1" "hana")
    (let ((threads (mapcar (lambda (index)
                             (declare (ignore index))
                             (sb-thread:make-thread
                              (lambda ()
                                (sb-thread:wait-on-semaphore gate :timeout 30)
                                (and (reserve-attempt! budget "192.0.2.1" :login-name "hana")
                                     t))))
                           (alexandria:iota 32))))
      (sb-thread:signal-semaphore gate 32)
      (let ((answers (mapcar (lambda (thread)
                               (sb-thread:join-thread thread :timeout 30 :default :late))
                             threads)))
        (is = 1 (count t answers))
        (is = 31 (count nil answers))))))

;;; The table against a naive model: a list of the live entries, walked for everything

(defparameter *attempts-clients*
  '(("192.0.2.1" "v4-1" "v4-1") ("::ffff:192.0.2.1" "v4-1" "v4-1") ("192.0.2.2" "v4-2" "v4-2")
    ("2001:db8:1:1::1" "site-1" "net-1-1") ("2001:db8:1:2::1" "site-1" "net-1-2")
    ("2001:db8:2:1::1" "site-2" "net-2-1"))
  "Addresses, each with what names its client and what names it in its pair.")

(defconstant +attempts-pair-limit+ 2)
(defconstant +attempts-client-limit+ 3)
(defconstant +attempts-window+ 5000)

(defstruct (attempts-row (:constructor make-attempts-row (key serial start)) (:copier nil))
  "An entry of the model. It is changed in place, which a model that is walked can afford."
  key serial (start 0) (kept 0) (held 0))

(defstruct (attempts-model (:constructor make-attempts-model (bound reached)) (:copier nil))
  "The model: its ROWS, at most BOUND, the clock, the count of rows ever made, and REACHED, the
table of how often each branch was taken."
  (rows '()) (now 0) (serial 0) bound reached)

(defun attempts-reach! (model branch)
  (incf (gethash branch (attempts-model-reached model) 0)))

(defun attempts-model-advance! (model milliseconds)
  "Move the model's clock, end the windows that end, and drop the rows with nothing in them."
  (incf (attempts-model-now model) milliseconds)
  (dolist (row (attempts-model-rows model))
    (when (<= (+ (attempts-row-start row) +attempts-window+) (attempts-model-now model))
      (attempts-reach! model (if (plusp (attempts-row-held row)) :carried :ended))
      (setf (attempts-row-kept row) 0)
      (nlet next ()
        (when (<= (+ (attempts-row-start row) +attempts-window+) (attempts-model-now model))
          (incf (attempts-row-start row) +attempts-window+)
          (next)))))
  (attempts-model-drop-empty! model))

(defun attempts-model-drop-empty! (model)
  (setf (attempts-model-rows model)
        (remove-if (lambda (row) (zerop (+ (attempts-row-kept row) (attempts-row-held row))))
                   (attempts-model-rows model))))

(defun attempts-model-row (model key)
  (find key (attempts-model-rows model) :key #'attempts-row-key :test #'equal))

(defun attempts-model-evict! (model protected)
  "Drop the row whose window started earliest, the older row of two that started together, but
none of the keys PROTECTED."
  (flet ((earliest (rows)
           (first (sort (copy-list rows)
                        (lambda (a b)
                          (or (< (attempts-row-start a) (attempts-row-start b))
                              (and (= (attempts-row-start a) (attempts-row-start b))
                                   (< (attempts-row-serial a) (attempts-row-serial b)))))))))
    (let* ((rows (attempts-model-rows model))
           (victim (earliest (remove-if (lambda (row)
                                          (member (attempts-row-key row) protected :test #'equal))
                                        rows))))
      (attempts-reach! model (if (eq victim (earliest rows)) :evicted :evicted-past-own))
      (setf (attempts-model-rows model) (remove victim rows)))))

(defun attempts-model-reserve! (model client pair)
  "The rows of an admitted attempt, or the seconds of a refusal."
  (let* ((keys (if pair (list pair client) (list client)))
         (full (remove-if-not
                (lambda (key)
                  (let ((row (attempts-model-row model key)))
                    (and row
                         (>= (+ (attempts-row-kept row) (attempts-row-held row))
                             (if (eq key pair) +attempts-pair-limit+ +attempts-client-limit+)))))
                keys)))
    (cond
      (full
       (attempts-reach! model (cond ((rest full) :refused-by-both)
                                    ((eq pair (first full)) :refused-by-pair)
                                    (t :refused-by-client)))
       (reduce #'max full
               :key (lambda (key)
                      (ceiling (- (+ (attempts-row-start (attempts-model-row model key))
                                     +attempts-window+)
                                  (attempts-model-now model))
                               1000))))
      (t
       (attempts-reach! model :admitted)
       (let ((new (count-if-not (lambda (key) (attempts-model-row model key)) keys)))
         (nlet make-room ()
           (when (> (+ new (length (attempts-model-rows model))) (attempts-model-bound model))
             (attempts-model-evict! model keys)
             (make-room))))
       (mapcar (lambda (key)
                 (let ((row (or (attempts-model-row model key)
                                (first (push (make-attempts-row
                                              key (incf (attempts-model-serial model))
                                              (attempts-model-now model))
                                             (attempts-model-rows model))))))
                   (incf (attempts-row-held row))
                   row))
               keys)))))

(defun attempts-model-settle! (model rows outcome)
  (dolist (row rows)
    (let ((pair? (eq :pair (first (attempts-row-key row)))))
      (cond ((not (member row (attempts-model-rows model)))
             (attempts-reach! model :settled-after-eviction))
            (t
             (decf (attempts-row-held row))
             (when (eq outcome :failed) (incf (attempts-row-kept row)))
             (when (and pair? (eq outcome :signed-in))
               (when (plusp (attempts-row-kept row)) (attempts-reach! model :cleared))
               (setf (attempts-row-kept row) 0))))))
  (attempts-model-drop-empty! model))

(defun attempts-draw-step (source)
  "One step: (:ADVANCE MS), (:RESERVE CLIENT NAME) or (:SETTLE WHICH OUTCOME)."
  (ecase (draw-weighted source '((3 . :advance) (6 . :reserve) (5 . :settle)))
    (:advance (list :advance (draw-choice source #(1 10 700 999 1000 1700 4999 5000 12000))))
    (:reserve (list :reserve (draw-choice source *attempts-clients*)
                    (draw-choice source #("hana" "hana" "yuki" nil))))
    (:settle (list :settle (draw-below source 8)
                   (draw-choice source
                                #(:failed :failed :failed :signed-in :signed-in :refunded))))))

(defun attempts-agree? (steps bound reached)
  "True when a table of BOUND entries and the model answer every one of STEPS alike, and the
table keeps its bound."
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :pair-limit +attempts-pair-limit+
                                        :client-limit +attempts-client-limit+
                                        :window-ms +attempts-window+
                                        :max-entries bound))
         (model (make-attempts-model bound reached))
         ;; the attempts, the latest first: (TICKET ROWS SETTLED?)
         (attempts '()))
    (flet ((agree? (step)
             (ecase (first step)
               (:advance
                (advance-clock! clock (second step))
                (attempts-model-advance! model (second step))
                t)
               (:reserve
                (destructuring-bind ((address client network) name) (rest step)
                  (let ((expected (attempts-model-reserve! model (list :client client)
                                                           (and name (list :pair network name)))))
                    (multiple-value-bind (ticket seconds)
                        (reserve-attempt! budget address :login-name name)
                      (when ticket (push (list ticket expected nil) attempts))
                      (if ticket (listp expected) (eql seconds expected))))))
               (:settle
                (destructuring-bind (which outcome) (rest step)
                  (let ((attempt (nth which attempts)))
                    (cond ((null attempt) t)
                          ((third attempt)
                           (attempts-reach! model :settled-twice)
                           (null (settle-attempt! budget (first attempt) outcome)))
                          (t
                           (setf (third attempt) t)
                           (attempts-model-settle! model (second attempt) outcome)
                           (eq t (settle-attempt! budget (first attempt) outcome))))))))))
      (every (lambda (step)
               (and (agree? step)
                    ;; the table may still hold an entry whose window has ended
                    (<= (length (attempts-model-rows model)) (tracked-entry-count budget)
                        bound)))
             steps))))

(defun attempts-within (seconds function)
  "The value of FUNCTION, called in a thread of its own, or :HUNG when it has not returned within
SECONDS; the thread is then terminated. A test that waits this long has failed: the length
changes no verdict."
  (let* ((thread (sb-thread:make-thread function :name "attempt budget test"))
         (value (sb-thread:join-thread thread :timeout seconds :default :hung)))
    (when (eq :hung value)
      (sb-thread:terminate-thread thread)
      (sb-thread:join-thread thread :default nil))
    value))

(define-test a-table-that-would-never-make-room-is-an-error-and-frees-its-lock
  (let* ((clock (make-fake-clock 0))
         (budget (attempts-budget clock :max-entries 2)))
    (attempts-reserve! budget 1 "192.0.2.1" "hana")
    ;; a defect in the window: every entry looks ended again and again
    (sb-int:encapsulate 'entry-at 'attempts
                        (lambda (function entry now window-ms)
                          (declare (ignore function now window-ms))
                          (and entry (make-budget-entry (entry-window-start entry)
                                                        (entry-kept entry) (entry-held entry)))))
    (unwind-protect
         (is equal "ATTEMPT-BUDGET-INCONSISTENT"
             (attempts-within 20 (lambda ()
                                   (handler-case (progn (reserve-attempt! budget "192.0.2.2") :none)
                                     (error (condition)
                                       (symbol-name (type-of condition)))))))
      (sb-int:unencapsulate 'entry-at 'attempts))
    (is = 2 (attempts-within 20 (lambda () (tracked-entry-count budget))))))

(defun attempts-model-holds? (reached)
  "True when tables of two sizes and the model agree on every case, REACHED counting the branches."
  (every (lambda (bound)
           ;; a table of 5 is full most of the time, and in one of 8 more of the windows end
           (check-property (format nil "the budget table of ~D and its model" bound)
                           (lambda (source)
                             (mapcar (lambda (index)
                                       (declare (ignore index))
                                       (attempts-draw-step source))
                                     (alexandria:iota (+ 20 (draw-below source 100)))))
                           (lambda (steps) (attempts-agree? steps bound reached))
                           :cases 1000))
         '(5 8)))

(define-test the-table-answers-as-a-naive-model-does
  (let ((reached (make-hash-table)))
    ;; a defect can make the table hang, and a hang must fail
    (is eq t (attempts-within 120 (lambda () (attempts-model-holds? reached))))
    ;; a branch that is not reached is not judged
    (dolist (branch '(:admitted :refused-by-pair :refused-by-client :refused-by-both :ended
                      :carried :evicted :evicted-past-own :settled-after-eviction
                      :settled-twice :cleared))
      (true (<= 40 (gethash branch reached 0)) "~A was reached ~D times" branch
            (gethash branch reached 0)))))

(define-test a-node-shows-no-key-however-it-is-printed
  (let ((node (konbini.service.koseki::%make-node 987654321987654321 1
                                                  (make-budget-entry 0 0 1))))
    (dolist (text (list (prin1-to-string node) (princ-to-string node)
                        (with-output-to-string (out) (describe node out))
                        (with-output-to-string (out)
                          (let ((*print-readably* nil)) (pprint (list node) out)))))
      (false (search "987654321987654321" text))
      (false (search "KEY" text)))))
