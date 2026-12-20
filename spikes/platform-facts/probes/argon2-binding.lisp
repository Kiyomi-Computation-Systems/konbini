;;;; The two libargon2 functions ADR 0015 names, through CFFI. Spike code.

(asdf:load-system "cffi")
(in-package #:platform-facts)

(cffi:define-foreign-library libargon2
  (:unix (:or "libargon2.so.1" "libargon2.so")))
(cffi:use-foreign-library libargon2)

(cffi:defcfun ("argon2id_hash_encoded" %argon2id-hash-encoded) :int
  (t-cost :uint32) (m-cost :uint32) (parallelism :uint32)
  (password :pointer) (password-length :size)
  (salt :pointer) (salt-length :size)
  (hash-length :size) (encoded :pointer) (encoded-length :size))

(cffi:defcfun ("argon2id_verify" %argon2id-verify) :int
  (encoded :string) (password :pointer) (password-length :size))

(cffi:defcfun ("argon2_encodedlen" %argon2-encodedlen) :size
  (t-cost :uint32) (m-cost :uint32) (parallelism :uint32)
  (salt-length :uint32) (hash-length :uint32) (type :int))

(cffi:defcfun ("argon2_error_message" argon2-error-message) :string (code :int))

(defconstant +argon2-id+ 2)

(defun argon2id-hash (password &key (t-cost 3) (m-cost 65536) (parallelism 4)
                                    (salt "0123456789abcdef") (hash-length 32))
  "The PHC string for PASSWORD, or (:error code message). ADR 0004's
parameters are the defaults. The salt is fixed: this is a probe."
  (let ((encoded-length (%argon2-encodedlen t-cost m-cost parallelism (length salt)
                                            hash-length +argon2-id+)))
    (cffi:with-foreign-strings (((password-pointer password-length) password :null-terminated-p nil)
                                ((salt-pointer salt-length) salt :null-terminated-p nil))
      (cffi:with-foreign-pointer (encoded encoded-length)
        (let ((code (%argon2id-hash-encoded t-cost m-cost parallelism
                                            password-pointer password-length
                                            salt-pointer salt-length
                                            hash-length encoded encoded-length)))
          (if (zerop code)
              (cffi:foreign-string-to-lisp encoded)
              (list :error code (argon2-error-message code))))))))

(defun argon2id-verify (encoded password)
  "0 for a match; libargon2's code otherwise (-35 is a mismatch)."
  (cffi:with-foreign-strings (((password-pointer password-length) password :null-terminated-p nil))
    (%argon2id-verify encoded password-pointer password-length)))

(defun status-field (name)
  "A field of /proc/self/status in kB, such as VmRSS or VmHWM."
  (with-open-file (stream "/proc/self/status")
    (serapeum:nlet next ()
      (let ((line (read-line stream nil nil)))
        (cond ((null line) nil)
              ((uiop:string-prefix-p (format nil "~A:" name) line)
               (parse-integer line :start (1+ (length name)) :junk-allowed t))
              (t (next)))))))

(defun os-thread-count ()
  (length (uiop:subdirectories "/proc/self/task/")))
