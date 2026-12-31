(in-package #:konbini.service.koseki)

;;;; The binding of libargon2 (ADR 0015, "Password hashing and message authentication"): its two
;;;; functions argon2id_hash_encoded and argon2id_verify. Shell. Loading this file opens no
;;;; library and names no foreign symbol to the linker: OPEN-ARGON2! looks both up, so there is no
;;;; CFFI:DEFCFUN here, which would warn of an undefined alien at every load.

(defstruct (argon2 (:constructor make-argon2 (&key hash-function verify-function))
                   (:copier nil) (:predicate nil))
  "libargon2 as two functions, so that a test can give others in their place. They return
libargon2's own codes, which only ARGON2-HASH and ARGON2-VERIFY interpret.

HASH-FUNCTION   of (PASSWORD-OCTETS SALT-OCTETS TIME-COST MEMORY-KIB PARALLELISM TAG-OCTETS):
                two values, the code and, when it is 0, the PHC string
VERIFY-FUNCTION of (PHC PASSWORD-OCTETS): the code

Each allocates and releases its own foreign memory, writes zeros over the foreign copy of the
password before releasing it, on every exit, and keeps nothing."
  (hash-function nil :type function :read-only t)
  (verify-function nil :type function :read-only t))

;;; libargon2's codes

(defconstant +argon2-ok+ 0 "ARGON2_OK.")
(defconstant +argon2-verify-mismatch+ -35 "ARGON2_VERIFY_MISMATCH: the password is another.")

;;; Foreign memory

(defun %release-room! (pointer size)
  "Write zeros over the SIZE octets at POINTER and free them. The declaration keeps the call of
FOREIGN-FREE a call, which a test wraps to see the zeros."
  (declare (notinline cffi:foreign-free))
  (dotimes (index size)
    (setf (cffi:mem-aref pointer :unsigned-char index) 0))
  (cffi:foreign-free pointer))

(defun %call-with-foreign-room (function size)
  "The values of FUNCTION, called with a pointer to SIZE octets that hold zeros. They are zeroed
and freed however FUNCTION is left. The caller holds interrupts off (%CALL-UNINTERRUPTED), so none
comes between the allocation and its protection."
  (let ((pointer (cffi:foreign-alloc :unsigned-char :count (max 1 size) :initial-element 0)))
    (unwind-protect (funcall function pointer)
      (%release-room! pointer size))))

(defun %call-with-foreign-octets (function octets)
  "The values of FUNCTION, called with a pointer to a foreign copy of OCTETS; see
%CALL-WITH-FOREIGN-ROOM."
  (%call-with-foreign-room (lambda (pointer)
                             (dotimes (index (length octets))
                               (setf (cffi:mem-aref pointer :unsigned-char index)
                                     (aref octets index)))
                             (funcall function pointer))
                           (length octets)))

;;; The two functions, called by address

(defconstant +argon2id+ 2 "Argon2_id of argon2.h, the type argon2_encodedlen asks for.")

(defun %foreign-hash-function (hash encoded-length)
  "The HASH-FUNCTION of an ARGON2 over the addresses of argon2id_hash_encoded and
argon2_encodedlen."
  (lambda (password-octets salt-octets time-cost memory-kib parallelism tag-octets)
    ;; the length counts the NUL at the end
    (let ((size (cffi:foreign-funcall-pointer
                 encoded-length () :uint32 time-cost :uint32 memory-kib :uint32 parallelism
                 :uint32 (length salt-octets) :uint32 tag-octets :int +argon2id+ :size)))
      (%call-with-foreign-octets
       (lambda (password)
         (%call-with-foreign-octets
          (lambda (salt)
            (%call-with-foreign-room
             (lambda (encoded)
               (let ((code (cffi:foreign-funcall-pointer
                            hash () :uint32 time-cost :uint32 memory-kib :uint32 parallelism
                            :pointer password :size (length password-octets)
                            :pointer salt :size (length salt-octets) :size tag-octets
                            :pointer encoded :size size :int)))
                 (values code
                         (when (eql code +argon2-ok+)
                           (cffi:foreign-string-to-lisp encoded :max-chars size
                                                                :encoding :ascii)))))
             size))
          salt-octets))
       password-octets))))

(defun %foreign-verify-function (verify)
  "The VERIFY-FUNCTION of an ARGON2 over the address of argon2id_verify."
  (lambda (phc password-octets)
    (%call-with-foreign-octets
     (lambda (encoded)
       (%call-with-foreign-octets
        (lambda (password)
          (cffi:foreign-funcall-pointer verify () :pointer encoded :pointer password
                                                  :size (length password-octets) :int))
        password-octets))
     (sb-ext:string-to-octets phc :external-format :ascii :null-terminate t))))

(defun %argon2-address (name)
  "The address of the foreign function NAME, or ARGON2-UNAVAILABLE."
  (or (cffi:foreign-symbol-pointer name)
      (error 'argon2-unavailable :reason :no-function)))

(defun open-argon2! ()
  "The ARGON2 of the installed library: libargon2.so.1, or libargon2.so where that is not
found, by the loader's own search. Called when Koseki starts, and by create-admin, whose
service is not started; never at load. Calling it again is harmless, and nothing closes the
library.

Signals ARGON2-UNAVAILABLE: :NO-LIBRARY (CFFI:LOAD-FOREIGN-LIBRARY-ERROR, whose report has
paths, is handled here) or :NO-FUNCTION when CFFI:FOREIGN-SYMBOL-POINTER finds one of the two
functions, or argon2_encodedlen, which gives the size of the output buffer, missing."
  (handler-case (cffi:load-foreign-library '(:or "libargon2.so.1" "libargon2.so"))
    (cffi:load-foreign-library-error () (error 'argon2-unavailable :reason :no-library)))
  (let ((hash (%argon2-address "argon2id_hash_encoded"))
        (encoded-length (%argon2-address "argon2_encodedlen"))
        (verify (%argon2-address "argon2id_verify")))
    (make-argon2 :hash-function (%foreign-hash-function hash encoded-length)
                 :verify-function (%foreign-verify-function verify))))

;;; What Koseki calls

(deftype %octets ()
  '(simple-array (unsigned-byte 8) (*)))

(defun %visible-ascii? (text)
  "True when TEXT, a string, has only characters from #\\! to #\\~, as every PHC string does. A NUL
would end the string for C, which would then judge a part of it."
  (every (lambda (character) (char<= #\! character #\~)) text))

(defmacro %call-uninterrupted (function &rest arguments)
  "The values of FUNCTION, one of an ARGON2's two, of ARGUMENTS, with interrupts of this thread
held off until it has returned and its foreign memory is freed."
  `(sb-sys:without-interrupts (funcall ,function ,@arguments)))

(defun argon2-verify (argon2 phc password-octets)
  "T when PASSWORD-OCTETS is the password of PHC, NIL when it is not.

libargon2's code 0 is a match and -35 (ARGON2_VERIFY_MISMATCH) a mismatch. Every other code
is ARGON2-FAILED with the code, a failed allocation (-22) and a string it cannot read (-32)
included: never NIL. The verify function runs inside SB-SYS:WITHOUT-INTERRUPTS: an interrupt
or a termination of this thread runs once the call has returned (ADR 0007: a thread inside a
hash is never interrupted; on arm64 a termination ended the process). A TYPE-ERROR of this
function holds neither PHC nor the octets."
  (%require-unprinted argon2 'argon2)
  ;; two steps: of (and string (satisfies ...)) SBCL may ask the second part first, whose own
  ;; error would hold an octet of the argument
  (%require-unprinted phc 'string)
  (%require-unprinted phc '(satisfies %visible-ascii?))
  (%require-unprinted password-octets '%octets)
  (let ((code (%call-uninterrupted (argon2-verify-function argon2) phc password-octets)))
    (cond ((eql code +argon2-ok+) t)
          ((eql code +argon2-verify-mismatch+) nil)
          (t (error 'argon2-failed :code code)))))

(defun argon2-hash (argon2 password-octets salt)
  "The PHC string of PASSWORD-OCTETS with SALT, octets, under the current profile (the
constants of phc.lisp). Any code but 0 is ARGON2-FAILED. A SALT of fewer than
+ARGON2-SALT-OCTETS+ octets is a TYPE-ERROR, before the library is called. Interrupts are
held off as in ARGON2-VERIFY."
  (%require-unprinted argon2 'argon2)
  (%require-unprinted password-octets '%octets)
  (%require-unprinted salt '%octets)
  (unless (<= +argon2-salt-octets+ (length salt))
    (error 'type-error :datum :redacted
                       :expected-type `(simple-array (unsigned-byte 8)
                                                     (,+argon2-salt-octets+))))
  (multiple-value-bind (code phc)
      (%call-uninterrupted (argon2-hash-function argon2) password-octets salt
                           +argon2-time-cost+ +argon2-memory-kib+ +argon2-parallelism+
                           +argon2-tag-octets+)
    (unless (eql code +argon2-ok+)
      (error 'argon2-failed :code code))
    phc))
