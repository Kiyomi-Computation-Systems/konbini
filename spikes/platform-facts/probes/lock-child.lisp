;;;; Run by file-lock.lisp. PROBE_LOCK_PATH, PROBE_LOCK_KIND (lockf or
;;;; flock) and PROBE_LOCK_HOLD (seconds) say what to do.

(load (merge-pathnames "lock-lib.lisp" (uiop:pathname-directory-pathname *load-truename*)))
(uiop:quit
 (platform-facts.lock:hold-lock-command
  (uiop:getenv "PROBE_LOCK_PATH")
  (intern (string-upcase (uiop:getenv "PROBE_LOCK_KIND")) "KEYWORD")
  (parse-integer (uiop:getenv "PROBE_LOCK_HOLD"))))
