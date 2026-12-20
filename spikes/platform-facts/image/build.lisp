;;;; Builds the standalone probe binary. Run in the image's build stage:
;;;;
;;;;   scripts/sbcl-sealed.sh --non-interactive \
;;;;     --load spikes/platform-facts/image/build.lisp
;;;;
;;;; The binary is saved as ADR 0015 says the product's will be:
;;;; :save-runtime-options :accept-runtime-options. PROBE_BINARY names it.

(defparameter *probes*
  (merge-pathnames "../probes/" (uiop:pathname-directory-pathname *load-truename*)))
(load (merge-pathnames "common.lisp" *probes*))
(load (merge-pathnames "argon2-binding.lisp" *probes*))
(load (merge-pathnames "lock-lib.lisp" *probes*))
(asdf:load-system "sqlite")
(in-package #:platform-facts)

(defun say (what value)
  (format t "~&~A: ~A~%" what value)
  (finish-output))

(defun facts (directory)
  "What the binary can see and do where it runs."
  (say "lisp" (machine))
  (say "uid" (sb-posix:getuid))
  (say "arguments" (format nil "~S" (uiop:command-line-arguments)))
  (say "dynamic space MiB" (round (sb-ext:dynamic-space-size) 1048576))
  (say "LANG" (uiop:getenv "LANG"))
  (say "default external format" (stream-external-format *standard-output*))
  (say "foreign libraries"
       (format nil "~{~A~^, ~}" (mapcar #'sb-alien::shared-object-namestring
                                         sb-alien::*shared-objects*)))
  (let* ((path (namestring (merge-pathnames "facts.db" (uiop:ensure-directory-pathname directory))))
         (db (sqlite:connect path)))
    (say "sqlite version" (sqlite:execute-single db "select sqlite_version()"))
    (say "journal_mode=WAL returns" (sqlite:execute-single db "PRAGMA journal_mode=WAL"))
    (sqlite:execute-non-query db "create table if not exists t (n integer)")
    (sqlite:execute-non-query db "insert into t values (1)")
    (say "rows written to a database on the volume" (sqlite:execute-single db "select count(*) from t"))
    (sqlite:disconnect db))
  (multiple-value-bind (values seconds) (timed (argon2id-hash "correct horse battery staple"))
    (say "argon2id hash" (first values))
    (say "argon2id milliseconds" (round (* 1000 seconds)))
    (say "argon2id verify" (argon2id-verify (first values) "correct horse battery staple")))
  0)

(defun main ()
  (let ((arguments (uiop:command-line-arguments)))
    (uiop:quit
     (handler-case
         (cond ((equal (first arguments) "facts") (facts (second arguments)))
               ((equal (first arguments) "lock")
                (platform-facts.lock:hold-lock-command
                 (second arguments)
                 (intern (string-upcase (third arguments)) "KEYWORD")
                 (parse-integer (fourth arguments))))
               (t (format t "~&probe binary's own usage. arguments seen: ~S~%" arguments) 2))
       (error (condition)
         (format t "~&error: ~A: ~A~%" (type-of condition) condition)
         70)))))

(sb-ext:save-lisp-and-die (uiop:getenv "PROBE_BINARY")
                          :executable t
                          :toplevel #'main
                          :save-runtime-options :accept-runtime-options)
