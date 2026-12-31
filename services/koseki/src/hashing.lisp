(in-package #:konbini.service.koseki)

;;;; Password hashing in a bounded number of slots (ADR 0014, "Hash slots"). Shell. Nothing is
;;;; hashed or verified without a slot: the functions take the slot and not the hasher.

(defstruct (password-hasher (:constructor %make-password-hasher
                                (%argon2 %random-octets %semaphore %wait-ms))
                            (:copier nil) (:predicate nil))
  "libargon2, the source of salts, and the slots: a semaphore of koseki.auth.max-concurrent-
hashes and the longest wait for one. Safe from any thread."
  (%argon2 nil :type argon2 :read-only t)
  (%random-octets nil :type function :read-only t)
  (%semaphore nil :type sb-thread:semaphore :read-only t)
  (%wait-ms 0 :type (integer 0) :read-only t))

(defstruct (hash-slot (:constructor %make-hash-slot (%hasher)) (:copier nil) (:predicate nil))
  "The right to hash, for the extent of one CALL-WITH-HASH-SLOT. %HASHER is NIL once that
extent has ended, which is why it can change."
  (%hasher nil :type (or null password-hasher)))

(defun make-password-hasher (argon2 &key random-octets slots wait-ms)
  "A PASSWORD-HASHER over ARGON2 with SLOTS slots, an integer from 1 to 16, each waited for at
most WAIT-MS milliseconds, an integer from 100 to 10000. RANDOM-OCTETS is the function a
service is constructed with (:RANDOM-OCTETS): of a count, so many octets. It hashes nothing.
create-admin makes one of its own (WP22)."
  (%require-unprinted argon2 'argon2)
  (%require-unprinted random-octets 'function)
  (%require-unprinted slots '(integer 1 16))
  (%require-unprinted wait-ms '(integer 100 10000))
  (%make-password-hasher argon2 random-octets
                         (sb-thread:make-semaphore :name "koseki hash slots" :count slots)
                         wait-ms))

(defun call-with-hash-slot (hasher function)
  "The values of FUNCTION, called with a HASH-SLOT of HASHER once one is free.

- When none is free within the hasher's wait, HASH-CAPACITY-UNAVAILABLE, and FUNCTION is not
  called.
- The slot is given back on every exit, once, a condition and a termination of the thread
  included, and no slot is lost when either arrives between the wait and the call.
- A sign-in's one verification and the hash that may follow it happen in one slot (the state
  model, \"Password verification and hashing\", step 4). A caller holds no database
  connection and no transaction while it is in here, and does not call it again inside.

The wait and the count are the semaphore's; the order in which waiters are served is not
promised."
  (%require-unprinted hasher 'password-hasher)
  (%require-unprinted function 'function)
  (let ((semaphore (password-hasher-%semaphore hasher))
        ;; set by the semaphore in one step with its count, so it alone says whether to give back
        (taken (sb-thread:make-semaphore-notification))
        (slot (%make-hash-slot hasher)))
    ;; Only the wait and the call can be interrupted. An interrupt that arrives in the cleanup
    ;; waits until the slot is given back.
    (sb-sys:without-interrupts
      (unwind-protect
           (sb-sys:with-local-interrupts
             (unless (sb-thread:wait-on-semaphore
                      semaphore :timeout (/ (password-hasher-%wait-ms hasher) 1000)
                                :notification taken)
               (error 'hash-capacity-unavailable))
             (funcall function slot))
        (setf (hash-slot-%hasher slot) nil)
        (when (sb-thread:semaphore-notification-status taken)
          (sb-thread:signal-semaphore semaphore))))))

(defmacro with-hash-slot ((slot hasher) &body body)
  "BODY with SLOT a hash slot of HASHER: see CALL-WITH-HASH-SLOT."
  `(call-with-hash-slot ,hasher (lambda (,slot) ,@body)))

(defun %slot-hasher (slot)
  "The hasher of SLOT. Anything but a slot whose extent has not ended is a TYPE-ERROR that does
not hold it: a password may have been given in its place."
  (%require-unprinted slot 'hash-slot)
  (let ((hasher (hash-slot-%hasher slot)))
    (%require-unprinted hasher 'password-hasher)
    hasher))

(defun %hash-octets (hasher octets)
  "The PHC string of OCTETS under the current profile, with a fresh salt."
  (argon2-hash (password-hasher-%argon2 hasher) octets
               (funcall (password-hasher-%random-octets hasher) +argon2-salt-octets+)))

(defun hash-password (slot password)
  "The PHC string of PASSWORD under the current profile, with a fresh salt of
+ARGON2-SALT-OCTETS+ octets from the hasher's random source. It does not judge the policy: the
caller has asked PASSWORD-PROBLEM. A slot whose extent has ended is a TYPE-ERROR; ARGON2-FAILED
and RANDOM-SOURCE-UNAVAILABLE pass through."
  (let ((hasher (%slot-hasher slot)))
    (%require-unprinted password 'password)
    (%require-unwiped password)
    (%hash-octets hasher (password-%octets password))))

(defun verify-password (slot phc password)
  "T when PASSWORD is the password of PHC, NIL when it is not. Exactly one call of libargon2,
also for a PASSWORD of a length the policy refuses, whose answer is then NIL when it was too
long to be normalized (see MAKE-PASSWORD). PHC may be the dummy string. A PHC whose
PHC-STANDING is :UNACCEPTABLE is PASSWORD-HASH-UNACCEPTABLE, and libargon2 is not called. It
does not judge the policy (PWD-02's second guard is the caller's), and says nothing of an
obsolete profile: ask PHC-STANDING."
  (let ((hasher (%slot-hasher slot)))
    (%require-unprinted password 'password)
    (%require-unwiped password)
    (when (eq :unacceptable (phc-standing phc))
      (error 'password-hash-unacceptable))
    ;; the verification comes first, so that every answer has cost one
    (and (argon2-verify (password-hasher-%argon2 hasher) phc (password-%octets password))
         (password-%text password)
         t)))

(defun make-dummy-phc (slot)
  "A PHC string of the current profile that belongs to no account: the hash of 32 octets of
the hasher's random source, which are then forgotten. Koseki makes one at each start and keeps
it in memory (ADR 0012, \"Authentication linearization\")."
  (let ((hasher (%slot-hasher slot)))
    (%hash-octets hasher (funcall (password-hasher-%random-octets hasher) 32))))
