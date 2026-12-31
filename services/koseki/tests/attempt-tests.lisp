(in-package #:konbini.service.koseki.tests)

;;;; An attempt is settled however it ends.

(define-test an-attempt-left-by-a-condition-is-refunded-and-a-failed-guess-is-not
  ;; WATCHED: settle only after a normal return; or refund after a :FAILED
  (let ((budget (make-attempt-budget :clock (constantly 0) :pair-limit 1 :client-limit 5
                                     :window-ms 1000 :max-entries 10)))
    (flet ((attempt! (function)
             (let ((ticket (reserve-attempt! budget "192.0.2.1" :login-name "hana")))
               (when ticket
                 (handler-case (with-attempt (settle budget ticket)
                                 (funcall function #'settle))
                   (operation-aborted () :aborted))))))
      (is eq :aborted (attempt! (lambda (settle)
                                  (declare (ignore settle))
                                  (error 'operation-aborted))))
      (is eq :aborted (attempt! (lambda (settle)
                                  (funcall settle :failed)
                                  (error 'operation-aborted))))
      ;; the failure is kept, so the pair's limit of 1 is reached
      (is eq nil (attempt! (constantly :admitted))))))

;;; What each outcome does, and every way out. The helpers are prefixed ATTEMPT-.

(defun attempt-budget-with-failures (&key (pair-limit 5))
  "A budget of PAIR-LIMIT for a pair and 20 for a client in which Hana and Ren have each failed once
from one address."
  (let ((budget (attempts-budget (make-fake-clock 0) :pair-limit pair-limit :client-limit 20)))
    (attempts-fail! budget 1 "192.0.2.1" "hana")
    (attempts-fail! budget 1 "192.0.2.1" "ren")
    budget))

(defun attempt-rooms (budget)
  "The room left for Hana, for Ren and for the client, all at the one address."
  (list (attempts-room! budget "192.0.2.1" "hana") (attempts-room! budget "192.0.2.1" "ren")
        (attempts-room! budget "192.0.2.1")))

(defun attempt-rooms-after (function)
  "ATTEMPT-ROOMS once FUNCTION, of a budget and the ticket of an attempt as Hana, has ended."
  (let* ((budget (attempt-budget-with-failures))
         (ticket (first (attempts-reserve! budget 1 "192.0.2.1" "hana"))))
    (is equal '(3 4 17) (attempt-rooms budget) "the attempt holds a unit in each budget")
    (funcall function budget ticket)
    ;; whatever happened, the ticket is spent
    (is eq nil (settle-attempt! budget ticket :failed))
    (attempt-rooms budget)))

(define-test an-attempt-is-settled-with-the-outcome-its-body-reports
  ;; WATCHED: one outcome settled as another; WITH-ATTEMPT that loses the values
  (dolist (row '((:signed-in (5 4 18)) (:failed (3 4 17)) (:refunded (4 4 18))))
    (destructuring-bind (outcome rooms) row
      (is equal rooms
          (attempt-rooms-after
           (lambda (budget ticket)
             (is equal '(1 nil 3)
                 (multiple-value-list (with-attempt (settle budget ticket)
                                        (true (settle outcome))
                                        ;; the first settlement stands
                                        (false (settle :refunded))
                                        (false (settle :failed))
                                        (values 1 nil 3))))))
          "~S" outcome))))

(define-test an-attempt-that-reports-nothing-is-refunded-on-every-exit
  ;; WATCHED: the refund made after a condition and not after a THROW or a return
  (flet ((refunded! (what function)
           (is equal '(4 4 18) (attempt-rooms-after function) "~A" what)))
    (refunded! "a return" (lambda (budget ticket)
                            (is eq :value (with-attempt (settle budget ticket) :value))))
    (refunded! "a condition" (lambda (budget ticket)
                               (fail (with-attempt (settle budget ticket)
                                       (error 'operation-aborted))
                                   'operation-aborted)))
    (refunded! "a throw" (lambda (budget ticket)
                           (is eq :left (catch 'attempt-left
                                          (with-attempt (settle budget ticket)
                                            (throw 'attempt-left :left))))))
    (refunded! "an outcome that is none"
               (lambda (budget ticket)
                 (fail (with-attempt (settle budget ticket) (settle :unknown)) 'type-error)))
    (refunded! "a function that is none"
               (lambda (budget ticket)
                 (fail (call-with-attempt budget ticket (redaction-opaque nil)) 'type-error)))))

(define-test an-attempt-whose-thread-is-terminated-is-settled
  (flet ((terminated (outcome)
           (attempt-rooms-after
            (lambda (budget ticket)
              (let* ((entered (sb-thread:make-semaphore))
                     (never (sb-thread:make-semaphore))
                     (thread (fake-argon2-spawn
                              (lambda ()
                                (with-attempt (settle budget ticket)
                                  (when outcome (settle outcome))
                                  (sb-thread:signal-semaphore entered)
                                  (sb-thread:wait-on-semaphore never))))))
                (true (fake-argon2-reached? entered))
                (sb-thread:terminate-thread thread)
                (is equal '(:terminated) (fake-argon2-finish thread)))))))
    (is equal '(4 4 18) (terminated nil))
    (is equal '(3 4 17) (terminated :failed))))

(defun attempt-interrupted-settling (outcome)
  "ATTEMPT-ROOMS-AFTER an attempt whose thread is made to leave as the first of its two units is
settled, with OUTCOME, or with none by its body."
  (let ((armed? nil)
        (this-thread sb-thread:*current-thread*))
    (sb-int:encapsulate 'settle-unit 'attempt-interrupt
                        (lambda (function &rest arguments)
                          (when armed?
                            (setf armed? nil)
                            (sb-thread:interrupt-thread
                             this-thread (lambda () (throw 'attempt-left :interrupted))))
                          (apply function arguments)))
    (unwind-protect
         (attempt-rooms-after
          (lambda (budget ticket)
            (setf armed? t)
            (is eq :interrupted (catch 'attempt-left
                                  (with-attempt (settle budget ticket)
                                    (when outcome (settle outcome)))
                                  :returned))))
      (sb-int:unencapsulate 'settle-unit 'attempt-interrupt))))

(define-test an-interrupt-while-an-attempt-is-settled-leaves-no-unit-half-settled
  ;; WATCHED: SETTLE or the refund open to interrupts: the ticket is then spent, its units are held
  (is equal '(4 4 18) (attempt-interrupted-settling nil))
  (is equal '(5 4 18) (attempt-interrupted-settling :signed-in))
  (is equal '(3 4 17) (attempt-interrupted-settling :failed)))

(define-test call-with-attempt-shows-no-argument
  (let* ((budget (attempts-budget (make-fake-clock 0)))
         (ticket (reserve-attempt! budget "192.0.2.1")))
    (redaction-each
      (call-with-attempt m ticket #'identity)
      (call-with-attempt budget m #'identity)
      (call-with-attempt budget ticket m))))

;;; A thread terminated at any moment

(defconstant +attempt-terminations+ 6000
  "How many threads the test below terminates.")

(defun attempt-spin (count)
  (dotimes (turn count)
    (sb-ext:spin-loop-hint)))

(defun attempt-spin-until-terminated ()
  (serapeum:nlet spin ()
    (sb-ext:spin-loop-hint)
    (spin)))

(defun attempt-terminate-once (state stay?)
  "Run an attempt on a thread and terminate it at a random moment at or after its body's start.
With STAY? the body does not leave by itself, so the thread is terminated inside it whatever the
speed of the machine; without, the end can come in the body, in the cleanup or after it.
Two values: whether its body was entered and not left, and whether a unit is still held though the
body was entered."
  (let* ((budget (make-attempt-budget :clock (constantly 0) :pair-limit 5 :client-limit 5
                                      :window-ms 1000 :max-entries 10))
         (ticket (reserve-attempt! budget "192.0.2.1" :login-name "hana"))
         (work (random 200 state))
         (delay (random 400 state))
         (entered (list nil))
         (left (list nil))
         (thread (sb-thread:make-thread
                  (lambda ()
                    (call-with-attempt budget ticket
                                       (lambda (settle)
                                         (declare (ignore settle))
                                         (setf (car entered) t)
                                         (sb-thread:barrier (:write))
                                         (if stay?
                                             (attempt-spin-until-terminated)
                                             (attempt-spin work))
                                         (setf (car left) t)))))))
    (serapeum:nlet await ()
      (sb-thread:barrier (:read))
      (unless (or (car entered) (not (sb-thread:thread-alive-p thread)))
        (sb-thread:thread-yield)
        (await)))
    (attempt-spin delay)
    (handler-case (sb-thread:terminate-thread thread)
      ;; it had ended already
      (sb-thread:interrupt-thread-error () nil))
    (sb-thread:join-thread thread :default nil)
    (values (and (car entered) (not (car left)))
            ;; true of a unit that nothing had settled
            (and (car entered) (settle-attempt! budget ticket :refunded)))))

(define-test no-unit-is-left-held-by-a-thread-terminated-once-the-body-was-entered
  ;; WATCHED: the cleanup entered with interrupts open
  (let ((state (sb-ext:seed-random-state 3))
        (inside 0)
        (held 0))
    (dotimes (trial +attempt-terminations+)
      (multiple-value-bind (inside? held?) (attempt-terminate-once state (evenp trial))
        (when inside? (incf inside))
        (when held? (incf held))))
    (is = 0 held)
    ;; else the loop proves nothing: every second thread stays in its body until it is terminated,
    ;; so this count does not depend on the machine's speed
    (true (>= inside (floor +attempt-terminations+ 2))
          "only ~D threads were terminated inside the body" inside)))
