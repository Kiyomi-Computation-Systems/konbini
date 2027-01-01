(in-package #:konbini.service.koseki.tests)

;;;; What a started Koseki holds beside its pool, and what a start that fails gives back. All but
;;;; one of these starts hash on the fake library: the product's hash is of 64 MiB.

(defun start-held (service)
  "For each thing SERVICE holds while it is started, whether it holds it now."
  (mapcar (lambda (reader) (and (funcall reader service) t))
          (list #'koseki-verifier-keys #'koseki-blocklist #'koseki-password-hasher
                #'koseki-dummy-phc #'koseki-attempt-budget #'koseki-pool)))

(defun start-resources ()
  "What a process can leak: its threads, the count of its descriptors, its foreign libraries."
  (list (sb-thread:list-all-threads) (open-descriptors)
        (mapcar #'sb-alien::shared-object-namestring sb-sys:*shared-objects*)))

(defun start-canaries ()
  (make-canary-search (cons (make-canary "blocklist-line" *blocklist-line*) (koseki-canaries))))

(define-test a-started-service-can-hash-and-a-stopped-one-holds-nothing
  (with-database (path)
    (let ((service (service-at path)))
      (is equal '(nil nil nil nil nil nil) (start-held service))
      (with-started-service (started ledger service)
        (is equal '(t t t t t t) (start-held started)))
      (is equal '(nil nil nil nil nil nil) (start-held service)))))

(define-test start-on-the-real-library-makes-a-dummy-of-the-current-profile
  ;; the one start of the suite that makes a real hash
  (with-database (path)
    (let ((service (service-at path))
          (ledger (make-handle-ledger)))
      (unwind-protect
           (progn
             (start-service! service (open-context) ledger)
             (is eq :current (phc-standing (koseki-dummy-phc service)))
             (true (find-if (lambda (name) (search "argon2" name)) (third (start-resources)))))
        (stop-and-release! service ledger)))))

;;; Construction and preflight

(define-test construction-opens-no-library-and-asks-for-no-octet-and-no-time
  (let ((asked '()))
    (flet ((asking (name) (lambda (&rest arguments)
                            (declare (ignore arguments))
                            (push name asked)
                            (error "the constructor asked for ~A" name))))
      (let ((before (start-resources)))
        (is equal '() (handler-case
                          (call-with-opening
                           (asking :argon2)
                           (lambda ()
                             (service-of (slice-for "/nowhere/koseki.db")
                                         :clock (asking :clock) :random-octets (asking :octets))
                             asked))
                        (error () asked)))
        (is equal before (start-resources))))))

(define-test preflight-refuses-verifier-keys-before-it-looks-at-the-database
  (with-path (path)
    (let* ((opened 0)
           (key (secret (key-text "session-verifier-key")))
           (service (service-of (slice-for path :settings
                                           (list (cons "token-verifier-key-ref" key)))))
           (condition (call-with-opening
                       (lambda (open) (declare (ignore open)) (incf opened))
                       (lambda ()
                         (handler-case (progn (preflight-service! service (open-context)) nil)
                           (verifier-keys-invalid (condition) condition))))))
      ;; there is no database: that would have been DATABASE-UNAVAILABLE
      (is equal '("koseki.session-verifier-key-ref" "koseki.token-verifier-key-ref")
          (and condition (verifier-keys-invalid-names condition)))
      (is equal '() (file-names path))
      (is = 0 opened)
      (is equal '(nil nil nil nil nil nil) (start-held service)))))

;;; A start that does not finish

(define-test a-start-stopped-before-any-step-gives-back-what-it-had
  (with-database (path)
    ;; the library, once opened, stays: so it is opened before the first count
    (open-argon2!)
    (let ((service (service-at path))
          (resources (start-resources)))
      (start-each-check
       (lambda (check held-kinds)
         (let ((ledger (make-handle-ledger)))
           (fail (start! service (aborted-at-check check) ledger) 'operation-aborted)
           (is equal held-kinds (ledger-held-kinds ledger) "stopped at check ~D" check)
           (is equal '(() () ()) (multiple-value-list (stop-and-release! service ledger)))
           (is equal '(nil nil nil nil nil nil) (start-held service))
           (is equal resources (start-resources) "stopped at check ~D" check))))
      ;; and there is no twelfth check
      (let ((ledger (make-handle-ledger)))
        (start! service (aborted-at-check 12) ledger)
        (is equal *start-kinds* (ledger-held-kinds ledger))
        (stop-and-release! service ledger)))))

(defun start-each-check (function)
  "Call FUNCTION with the number of each check of a start, one before each of its eleven steps, and
the kinds of what the start holds there. Three steps hold nothing: the second, libargon2, the eighth,
the key generations, and the ninth, the question for the administrators."
  (dolist (row '((1 0) (2 1) (3 1) (4 2) (5 3) (6 4) (7 5) (8 6) (9 6) (10 6) (11 7)))
    (funcall function (first row) (subseq *start-kinds* 0 (second row)))))

(defun start-failure (service &rest options)
  "Start SERVICE, which fails: the type of the condition, and how many handles were held. It
asserts that the condition shows no secret and that a release gives everything back."
  (let ((resources (start-resources))
        (ledger (make-handle-ledger)))
    (handler-case (progn (apply #'start! service (open-context) ledger options)
                         (stop-and-release! service ledger)
                         :started)
      (error (condition)
        (let ((held (ledger-held-kinds ledger)))
          (is equal '() (search-condition (start-canaries) condition))
          (is equal '(() () ()) (multiple-value-list (stop-and-release! service ledger)))
          (is equal '(nil nil nil nil nil nil) (start-held service))
          (is equal resources (start-resources))
          (is equal (subseq *start-kinds* 0 (length held)) held)
          (list (if (typep condition 'type-error) 'type-error (type-of condition))
                (length held)))))))

(define-test a-start-that-fails-at-any-step-gives-back-what-it-had
  (open-argon2!)
  (with-database (path)
    (flet ((service (&rest settings) (service-of (slice-for path :settings settings))))
      (is equal '(verifier-keys-invalid 0)
          (start-failure (service (cons "session-verifier-previous-key-label" "s1"))))
      (is equal '(argon2-unavailable 1)
          (start-failure (service) :opening (lambda (open)
                                              (declare (ignore open))
                                              (error 'argon2-unavailable :reason :no-library))))
      ;; a value the application's validation would have refused
      (is equal '(type-error 1)
          (start-failure (service (cons "password-blocklist-ref" *blocklist-line*))))
      (is equal '(type-error 2)
          (start-failure (service (cons "auth.max-concurrent-hashes" 0))))
      (is equal '(argon2-failed 3)
          (start-failure (service) :opening (lambda (open)
                                              (funcall open)
                                              (fake-argon2-value (make-fake-argon2 :code -22)))))
      (is equal '(type-error 4) (start-failure (service (cons "auth.max-tracked-keys" 1))))
      (sb-int:encapsulate 'konbini.lib.sqlite:open-readiness-probe! 'start-tests
                          (lambda (&rest arguments)
                            (declare (ignore arguments))
                            (error 'database-unavailable :reason :absent)))
      (unwind-protect (is equal '(database-unavailable 6) (start-failure (service)))
        (sb-int:unencapsulate 'konbini.lib.sqlite:open-readiness-probe! 'start-tests))))
  ;; the pool, where there is no database
  (with-path (path)
    (is equal '(database-unavailable 5) (start-failure (service-at path)))))

(define-test a-service-stops-twice-and-starts-again-afresh
  (with-database (path)
    (let* ((service (service-at path))
           (first-ledger (make-handle-ledger))
           (second-ledger (make-handle-ledger)))
      (start! service (open-context) first-ledger)
      (let ((dummy (koseki-dummy-phc service))
            (resources nil))
        (reserve-attempt! (koseki-attempt-budget service) "192.0.2.1" :login-name "hana")
        (is = 2 (tracked-entry-count (koseki-attempt-budget service)))
        (dotimes (time 2)
          (stop-service! service (open-context))
          (is equal '(() () ()) (multiple-value-list (stop-and-release! service first-ledger)))
          (is equal '(nil nil nil nil nil nil) (start-held service)))
        (setf resources (start-resources))
        (start! service (open-context) second-ledger)
        (is equal '(t t t t t t) (start-held service))
        (true (health-ready? (service-health service)))
        ;; the budget is lost at a restart (ADR 0014), and each start makes its own dummy
        (is = 0 (tracked-entry-count (koseki-attempt-budget service)))
        (false (string= dummy (koseki-dummy-phc service)))
        (stop-and-release! service second-ledger)
        (is equal resources (start-resources))))))

;;; Each thing is made as the records say

(define-test the-dummy-is-hashed-in-a-slot
  (with-database (path)
    (let* ((service (service-of (slice-for path :settings '(("auth.max-concurrent-hashes" . 1)
                                                            ("auth.hash-wait-ms" . 100)))))
           (seen '())
           (fake (make-fake-argon2
                  :before (lambda (kind)
                            ;; inside the hash: is the one slot free?
                            (push (list kind (hashing-slot-free? (koseki-password-hasher service)))
                                  seen))))
           (ledger (make-handle-ledger)))
      (start! service (open-context) ledger :opening (constantly (fake-argon2-value fake)))
      (is equal '((:hash nil)) seen)
      ;; and it was given back
      (true (hashing-one-slot-left? (koseki-password-hasher service)))
      (stop-and-release! service ledger))))

(define-test the-dummy-comes-from-the-random-source-of-the-service
  (with-database (path)
    (flet ((dummy (seed)
             (with-started-service (service ledger
                                            (service-of (slice-for path)
                                                        :random-octets (make-fake-entropy seed)))
               (koseki-dummy-phc service))))
      (true (string= (dummy 1) (dummy 1)))
      (false (string= (dummy 1) (dummy 2))))))

(define-test each-authentication-setting-has-its-own-effect
  (with-database (path)
    (let* ((clock (make-fake-clock 5000))
           (service (service-of (slice-for path :settings
                                           '(("auth.max-failures-per-login-and-client" . 3)
                                             ("auth.max-failures-per-client" . 10)
                                             ("auth.window-seconds" . 60)
                                             ("auth.max-tracked-keys" . 14)
                                             ("auth.max-concurrent-hashes" . 3)
                                             ("auth.hash-wait-ms" . 150)))
                                :clock (clock-function clock))))
      (with-started-service (started ledger service)
        (let ((budget (koseki-attempt-budget started)))
          (flet ((attempt (address name)
                   (multiple-value-bind (ticket seconds)
                       (reserve-attempt! budget address :login-name name)
                     (if ticket :admitted seconds))))
            ;; three for one name, then seven others from the same address
            (is equal '(:admitted :admitted :admitted 60)
                (mapcar (lambda (name) (attempt "192.0.2.1" name)) '("a" "a" "a" "a")))
            (is equal '(:admitted :admitted :admitted :admitted :admitted :admitted :admitted 60)
                (mapcar (lambda (name) (attempt "192.0.2.1" name))
                        '("b" "c" "d" "e" "f" "g" "h" "i")))
            ;; the monotonic clock, not the wall clock
            (advance-clock! clock 59000)
            (is eql 1 (attempt "192.0.2.1" "b"))
            ;; the last millisecond of the window of 60 seconds
            (advance-clock! clock 999)
            (is eql 1 (attempt "192.0.2.1" "b"))
            (dolist (name '("p" "q" "r" "s" "t"))
              (attempt "198.51.100.1" name))
            (is = 14 (tracked-entry-count budget))))
        (let ((hasher (koseki-password-hasher started)))
          (is eq :three (with-hash-slot (one hasher)
                          (with-hash-slot (two hasher)
                            (with-hash-slot (three hasher) (and one two three :three)))))
          (multiple-value-bind (outcome milliseconds)
              (milliseconds-of
               (lambda ()
                 (with-hash-slot (one hasher)
                   (with-hash-slot (two hasher)
                     (with-hash-slot (three hasher)
                       (list one two three (hashing-slot-free? hasher)))))))
            (is eq nil (fourth outcome))
            (true (<= 140 milliseconds 1500) "the wait was ~D ms" milliseconds)))))))

(define-test the-blocklist-and-the-keys-are-those-of-the-configuration
  (with-database (path)
    (with-started-service
        (service ledger
                 (service-of
                  (slice-for path :settings
                             (list (cons "session-verifier-previous-key-ref"
                                         (secret (make-string 64 :initial-element #\c)))
                                   (cons "session-verifier-previous-key-label" "s1")))))
      (is = 1 (blocklist-count (koseki-blocklist service)))
      (is eq :blocked
          (password-problem (make-password *blocklist-line*) (koseki-blocklist service)))
      (is equal '("s2" "s1") (accepted-generations (koseki-verifier-keys service) :session))
      (is equal '("t2") (accepted-generations (koseki-verifier-keys service) :api-token)))))

(define-test nothing-a-started-service-prints-holds-a-secret
  (with-database (path)
    (with-started-service (service ledger path)
      (dolist (text (list (prin1-to-string service)
                          (with-output-to-string (out) (describe service out))))
        (is equal '() (search-content (start-canaries) "printed service" text))
        ;; the default description cuts a long value short, so its start is looked for
        (false (search "argon2id" text))))))

;;; A blocklist file is a text file: its ends are not a secret's ends

(defun start-blocklist-of (content)
  "The handle of the blocklist that a file of CONTENT gives, assembled as the application
assembles it: its resolver removes one final line feed and nothing else."
  (let* ((end (length content))
         (resolved (if (and (plusp end) (char= #\Newline (char content (1- end))))
                       (subseq content 0 (1- end))
                       content)))
    (cdr (assoc "koseki.password-blocklist-ref"
                (configuration-of '()
                                  :resolver (lambda (reference)
                                              (if (string= "/run/secrets/blocklist"
                                                           (konbini.lib.config:secret-reference-payload
                                                            reference))
                                                  resolved
                                                  (configuration-secret reference))))
                :test #'string=))))

(define-test a-blocklist-file-with-white-space-at-its-ends-starts-the-service
  (let ((first-line "first-blocked-password")
        (last-line "last-blocked-password"))
    (dolist (row (list (list "CRLF" (format nil "~A~C~%~A~C~%" first-line #\Return
                                            last-line #\Return)
                             (list first-line last-line) '())
                       (list "a blank line at the end" (format nil "~A~%~A~%~%" first-line last-line)
                             (list first-line last-line) '())
                       (list "a space first" (format nil " ~A~%~A~%" first-line last-line)
                             (list (format nil " ~A" first-line) last-line) (list first-line))))
      (destructuring-bind (what content blocked allowed) row
        (with-database (path)
          (with-started-service
              (service ledger
                       (service-of (slice-for path :settings
                                              (list (cons "password-blocklist-ref"
                                                          (start-blocklist-of content))))))
            (let ((blocklist (koseki-blocklist service)))
              (is = 2 (blocklist-count blocklist) "~A" what)
              (dolist (text blocked)
                (is eq :blocked (password-problem (make-password text) blocklist) "~A" what))
              (dolist (text allowed)
                (is eq nil (password-problem (make-password text) blocklist) "~A" what)))))))))
