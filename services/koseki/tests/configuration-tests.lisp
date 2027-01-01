(in-package #:konbini.service.koseki.tests)

;;;; Koseki's configuration keys, assembled as the application assembles them.

(defparameter *configuration-required*
  '(("KONBINI_KOSEKI_SESSION_VERIFIER_KEY_REF" . "env:SESSION_KEY")
    ("KONBINI_KOSEKI_SESSION_VERIFIER_KEY_LABEL" . "s1")
    ("KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF" . "env:TOKEN_KEY")
    ("KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_LABEL" . "t1")
    ("KONBINI_KOSEKI_PASSWORD_BLOCKLIST_REF" . "file:/run/secrets/blocklist"))
  "A value for every required key.")

(defun configuration-key-text (digit)
  "The text of a verifier key whose digits are all DIGIT."
  (make-string 64 :initial-element digit))

(defun configuration-secret (reference)
  "The secret of REFERENCE, as a resolver answers it: each name has another."
  (let ((payload (konbini.lib.config:secret-reference-payload reference)))
    (cond ((string= payload "SESSION_KEY") (configuration-key-text #\a))
          ((string= payload "TOKEN_KEY") (configuration-key-text #\b))
          ((string= payload "OLD_SESSION_KEY") (configuration-key-text #\c))
          ((string= payload "OLD_TOKEN_KEY") (configuration-key-text #\d))
          ((string= payload "/run/secrets/blocklist") *blocklist-line*))))

(defun configuration-of (settings &key (name "koseki") (resolver #'configuration-secret))
  "The slice of NAME in the configuration of an environment with a value for every required key
and SETTINGS, a list of variable names and texts, in which NIL takes the variable away."
  (let ((settings (alexandria:plist-alist settings)))
    (konbini.lib.config:config-slice
     (konbini.lib.config:assemble-configuration
      (koseki-declarations name) :rules (koseki-rules name)
      :reader (constantly (remove nil (remove-duplicates (append settings *configuration-required*)
                                                         :key #'car :test #'string= :from-end t)
                                  :key #'cdr))
      :resolver resolver)
     name)))

(defun configuration-refusal (settings &key (resolver #'configuration-secret))
  "The INVALID-CONFIGURATION of CONFIGURATION-OF the arguments, or NIL when it is accepted."
  (handler-case (progn (configuration-of settings :resolver resolver) nil)
    (konbini.lib.config:invalid-configuration (condition) condition)))

(defun configuration-problems-of (condition)
  "The problems of CONDITION, or none for NIL, each a list of the class and the names."
  (and condition
       (mapcar (lambda (problem)
                 (list (konbini.lib.config:config-problem-class problem)
                       (konbini.lib.config:config-problem-names problem)))
               (konbini.lib.config:invalid-configuration-problems condition))))

(defun configuration-problems (&rest settings)
  (configuration-problems-of (configuration-refusal settings)))

(defun configuration-variable (key) (konbini.lib.config:environment-name key))

;;; The declarations

(define-test configuration-every-other-key-takes-its-default-when-unset
  (is equal '(("koseki.api-tokens.max-per-subject" . 25)
              ("koseki.audit.retention-days" . 365)
              ("koseki.auth.hash-wait-ms" . 2000)
              ("koseki.auth.max-concurrent-hashes" . 2)
              ("koseki.auth.max-failures-per-client" . 100)
              ("koseki.auth.max-failures-per-login-and-client" . 10)
              ("koseki.auth.max-tracked-keys" . 100000)
              ("koseki.auth.window-seconds" . 900)
              ("koseki.deletion.lease-seconds" . 300)
              ("koseki.deletion.max-attempts" . 10)
              ("koseki.deletion.retry-base-seconds" . 60)
              ("koseki.maintenance.interval-hours" . 24)
              ("koseki.password-blocklist-ref" . :secret)
              ("koseki.password-setup.ttl-seconds" . 86400)
              ("koseki.session-verifier-key-label" . "s1")
              ("koseki.session-verifier-key-ref" . :secret)
              ("koseki.session.absolute-ttl-seconds" . 2592000)
              ("koseki.session.idle-ttl-seconds" . 604800)
              ("koseki.token-verifier-key-label" . "t1")
              ("koseki.token-verifier-key-ref" . :secret))
      (mapcar (lambda (entry)
                (if (typep (cdr entry) 'konbini.lib.config:secret-handle)
                    (cons (car entry) :secret)
                    entry))
              (configuration-of '()))))

(define-test configuration-each-number-is-refused-outside-its-range
  ;; ADR 0014's tables; ADR 0009, AC 9
  (dolist (row '(("koseki.session.absolute-ttl-seconds" 300 7776000)
                 ("koseki.session.idle-ttl-seconds" 300 7776000)
                 ("koseki.password-setup.ttl-seconds" 300 604800)
                 ("koseki.api-tokens.max-per-subject" 1 100)
                 ("koseki.auth.max-failures-per-login-and-client" 3 100)
                 ("koseki.auth.max-failures-per-client" 10 10000)
                 ("koseki.auth.window-seconds" 60 86400)
                 ("koseki.auth.max-tracked-keys" 1000 1000000)
                 ("koseki.auth.max-concurrent-hashes" 1 16)
                 ("koseki.auth.hash-wait-ms" 100 10000)
                 ;; ADR 0014, "Maintenance work" and "Audit access and retention"
                 ("koseki.maintenance.interval-hours" 1 168)
                 ("koseki.audit.retention-days" 30 3650)
                 ;; ADR 0012, "Leases, retries, and blocking"; its AC 31 is the lease of 59 s
                 ("koseki.deletion.lease-seconds" 60 3600)
                 ("koseki.deletion.retry-base-seconds" 1 3600)
                 ("koseki.deletion.max-attempts" 1 100)))
    (destructuring-bind (key minimum maximum) row
      (flet ((malformed? (number)
               ;; a lifetime at its bound may still break the rule between the two
               (and (member (list :malformed (list key))
                            (configuration-problems (configuration-variable key)
                                                    (princ-to-string number))
                            :test #'equal)
                    t)))
        (is equal '(t nil nil t)
            (mapcar #'malformed? (list (1- minimum) minimum maximum (1+ maximum)))
            "~A" key)))))

(define-test configuration-each-required-reference-is-named-when-it-is-missing
  (dolist (key '("koseki.session-verifier-key-ref" "koseki.token-verifier-key-ref"
                 "koseki.password-blocklist-ref"))
    (is equal (list (list :missing-required (list key)))
        (configuration-problems (configuration-variable key) nil))))

(define-test configuration-the-label-of-a-current-key-is-required
  ;; a label is required and has no default (the owner, 2026-12-31)
  (dolist (key '("koseki.session-verifier-key-label" "koseki.token-verifier-key-label"))
    (is equal (list (list :missing-required (list key)))
        (configuration-problems (configuration-variable key) nil))))

(define-test configuration-a-label-is-1-to-32-lowercase-letters-digits-and-hyphens
  (dolist (key '("koseki.session-verifier-key-label" "koseki.token-verifier-key-label"
                 "koseki.session-verifier-previous-key-label"
                 "koseki.token-verifier-previous-key-label"))
    (flet ((problems (label) (configuration-problems (configuration-variable key) label)))
      (dolist (good (list "a" "2026-12" (make-string 32 :initial-element #\z)))
        (is equal '() (problems good)))
      (dolist (bad (list "" "A" "a_b" "a b" "a." (string (code-char 233))
                         (make-string 33 :initial-element #\z)))
        (is equal (list (list :malformed (list key))) (problems bad))))))

(define-test configuration-the-keys-are-those-of-the-service-s-own-name
  (true (every (lambda (declaration)
                 (and (string= "other" (konbini.lib.config:declaration-owner declaration))
                      (alexandria:starts-with-subseq
                       "other." (konbini.lib.config:declaration-key declaration))))
               (koseki-declarations "other")))
  (true (every (lambda (rule)
                 (every (lambda (key) (alexandria:starts-with-subseq "other." key))
                        (konbini.lib.config:rule-keys rule)))
               (koseki-rules "other"))))

;;; The secrets

(defparameter *configuration-references*
  '("koseki.session-verifier-key-ref" "koseki.session-verifier-previous-key-ref"
    "koseki.token-verifier-key-ref" "koseki.token-verifier-previous-key-ref")
  "The keys whose secret is a verifier key.")

(defun configuration-canaries ()
  "The search for the secrets of a configuration."
  (make-canary-search (cons (make-canary "blocklist-line" *blocklist-line*) (koseki-canaries))))

(define-test configuration-a-secret-given-as-a-literal-is-refused-and-not-shown
  (dolist (key (cons "koseki.password-blocklist-ref" *configuration-references*))
    (let ((refusal (configuration-refusal (list (configuration-variable key)
                                                (key-text "session-verifier-key")))))
      (is equal (list (list :invalid-reference (list key))) (configuration-problems-of refusal))
      (is equal '() (search-condition (configuration-canaries) refusal)))))

(define-test configuration-a-verifier-key-is-64-lowercase-hexadecimal-digits
  (let ((good (key-text "session-verifier-key")))
    (dolist (key *configuration-references*)
      (flet ((refusal (text)
               (configuration-refusal
                (list (configuration-variable key) "env:THIS_ONE")
                :resolver (lambda (reference)
                            (if (string= "THIS_ONE"
                                         (konbini.lib.config:secret-reference-payload reference))
                                text
                                (configuration-secret reference))))))
        (is eq nil (refusal good))
        (dolist (bad (list (subseq good 1) (concatenate 'string good "0") (string-upcase good)
                           (substitute #\g #\6 good)
                           ;; the 32 octets themselves
                           (subseq "canary~~~session-verifier-key~~~~~~~~~" 0 32)))
          (let ((refusal (refusal bad)))
            (is equal (list (list :invalid-secret (list key)))
                (configuration-problems-of refusal))
            (is equal '() (search-condition (configuration-canaries) refusal))))))))

(define-test configuration-a-blocklist-that-is-missing-or-too-large-is-named-by-its-key
  ;; the application's resolver reads the file: NIL is one that is absent or unreadable
  (let ((limits '()))
    (flet ((refusal (answer)
             (configuration-refusal
              '()
              :resolver (lambda (reference)
                          (let ((limit (konbini.lib.config:secret-reference-max-octets reference)))
                            (cond ((string= "/run/secrets/blocklist"
                                            (konbini.lib.config:secret-reference-payload reference))
                                   (push limit limits)
                                   (funcall answer limit))
                                  (t (configuration-secret reference))))))))
      (dolist (row (list (cons :unresolvable-secret (constantly nil))
                         (cons :secret-too-large
                               (lambda (limit)
                                 (error 'konbini.lib.config:secret-over-limit :limit limit)))))
        (let ((refusal (refusal (cdr row))))
          (is equal (list (list (car row) '("koseki.password-blocklist-ref")))
              (configuration-problems-of refusal))
          (false (search "/run/secrets" (princ-to-string refusal)))))
      (is eq nil (refusal (constantly *blocklist-line*)))
      ;; 16 MiB
      (is equal '(16777216 16777216 16777216) limits))))

;;; The rules between keys

(define-test the-idle-lifetime-is-no-longer-than-the-absolute-one
  (is equal '() (configuration-problems "KONBINI_KOSEKI_SESSION_ABSOLUTE_TTL_SECONDS" "604800"))
  (is equal '((:conflict ("koseki.session.absolute-ttl-seconds"
                          "koseki.session.idle-ttl-seconds")))
      (configuration-problems "KONBINI_KOSEKI_SESSION_ABSOLUTE_TTL_SECONDS" "604799")))

(define-test configuration-the-two-current-keys-have-distinct-references
  (dolist (reference '("env:ONE_KEY" "file:/run/secrets/key"))
    (is equal '((:conflict ("koseki.session-verifier-key-ref" "koseki.token-verifier-key-ref")))
        (configuration-problems "KONBINI_KOSEKI_SESSION_VERIFIER_KEY_REF" reference
                                "KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF" reference))))

;;; The verifier keys of a slice

(defun configuration-keys-refusal (&rest settings)
  "The reason and the names with which the verifier keys of SETTINGS are refused, or NIL."
  (handler-case (progn (configured-verifier-keys "koseki" (configuration-of settings)) nil)
    (verifier-keys-invalid (condition)
      (is equal '() (search-content (configuration-canaries) "report" (princ-to-string condition)))
      (list (verifier-keys-invalid-reason condition) (verifier-keys-invalid-names condition)))))

(defun configuration-known-key (label digit)
  (make-verifier-key label (make-array 32 :element-type '(unsigned-byte 8)
                                          :initial-element (* 17 (digit-char-p digit 16)))))

(define-test configuration-each-configured-key-is-the-key-of-its-purpose-and-generation
  (let ((configured (configured-verifier-keys
                     "koseki"
                     (configuration-of
                      '("KONBINI_KOSEKI_SESSION_VERIFIER_PREVIOUS_KEY_REF" "env:OLD_SESSION_KEY"
                        "KONBINI_KOSEKI_SESSION_VERIFIER_PREVIOUS_KEY_LABEL" "s0"
                        "KONBINI_KOSEKI_TOKEN_VERIFIER_PREVIOUS_KEY_REF" "env:OLD_TOKEN_KEY"
                        "KONBINI_KOSEKI_TOKEN_VERIFIER_PREVIOUS_KEY_LABEL" "t0"))))
        ;; the generations that were current before, each made by hand
        (before (make-verifier-keys :session (configuration-known-key "s0" #\c)
                                    :token (configuration-known-key "t0" #\d)))
        (now (make-verifier-keys :session (configuration-known-key "s1" #\a)
                                 :token (configuration-known-key "t1" #\b))))
    (is equal '("s1" "s0") (accepted-generations configured :session))
    (is equal '("t1" "t0") (accepted-generations configured :api-token))
    (dolist (kind '(:session :api-token))
      (let ((credential (make-credential kind *canary-credential-id*
                                         (utf-8 (make-string 32 :initial-element #\x)))))
        (is equalp (multiple-value-list (make-verifier now credential))
            (multiple-value-list (make-verifier configured credential)))
        (multiple-value-bind (verifier generation) (make-verifier before credential)
          (true (verifier-matches? configured credential generation verifier)))))))

(define-test configuration-without-previous-keys-only-the-current-generations-are-accepted
  (let ((keys (configured-verifier-keys "koseki" (configuration-of '()))))
    (is equal '("s1") (accepted-generations keys :session))
    (is equal '("t1") (accepted-generations keys :setup-token))))

(define-test configuration-a-previous-key-and-its-label-go-together
  (dolist (row '(("SESSION" "OLD_SESSION_KEY" "koseki.session-verifier-previous-key")
                 ("TOKEN" "OLD_TOKEN_KEY" "koseki.token-verifier-previous-key")))
    (destructuring-bind (kind secret stem) row
      (flet ((variable (end) (format nil "KONBINI_KOSEKI_~A_VERIFIER_PREVIOUS_KEY_~A" kind end)))
        ;; the key that is missing is the one named
        (is equal (list :incomplete-previous (list (concatenate 'string stem "-label")))
            (configuration-keys-refusal (variable "REF") (concatenate 'string "env:" secret)))
        (is equal (list :incomplete-previous (list (concatenate 'string stem "-ref")))
            (configuration-keys-refusal (variable "LABEL") "x0"))))))

(define-test configuration-a-rotation-that-kept-the-label-is-refused
  (is equal '(:same-label ("koseki.session-verifier-key-label"
                           "koseki.session-verifier-previous-key-label"))
      (configuration-keys-refusal
       "KONBINI_KOSEKI_SESSION_VERIFIER_PREVIOUS_KEY_REF" "env:OLD_SESSION_KEY"
       "KONBINI_KOSEKI_SESSION_VERIFIER_PREVIOUS_KEY_LABEL" "s1"))
  (is equal '(:same-label ("koseki.token-verifier-key-label"
                           "koseki.token-verifier-previous-key-label"))
      (configuration-keys-refusal
       "KONBINI_KOSEKI_TOKEN_VERIFIER_PREVIOUS_KEY_REF" "env:OLD_TOKEN_KEY"
       "KONBINI_KOSEKI_TOKEN_VERIFIER_PREVIOUS_KEY_LABEL" "t1"))
  ;; a session's generation and a token's may share a label
  (is eq nil (configuration-keys-refusal "KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_LABEL" "s1")))

(define-test configuration-one-key-under-two-references-is-refused
  (flet ((refusal (&rest settings)
           (handler-case
               (progn (configured-verifier-keys
                       "koseki"
                       (configuration-of settings
                                         :resolver (lambda (reference)
                                                     ;; COPY_A and COPY_B hold one key
                                                     (or (configuration-secret reference)
                                                         (configuration-key-text #\e)))))
                      nil)
             (verifier-keys-invalid (condition)
               (list (verifier-keys-invalid-reason condition)
                     (verifier-keys-invalid-names condition))))))
    (is equal '(:same-key ("koseki.session-verifier-key-ref" "koseki.token-verifier-key-ref"))
        (refusal "KONBINI_KOSEKI_SESSION_VERIFIER_KEY_REF" "env:COPY_A"
                 "KONBINI_KOSEKI_TOKEN_VERIFIER_KEY_REF" "env:COPY_B"))
    (is equal '(:same-key ("koseki.session-verifier-previous-key-ref"
                           "koseki.token-verifier-previous-key-ref"))
        (refusal "KONBINI_KOSEKI_SESSION_VERIFIER_PREVIOUS_KEY_REF" "env:COPY_A"
                 "KONBINI_KOSEKI_SESSION_VERIFIER_PREVIOUS_KEY_LABEL" "s0"
                 "KONBINI_KOSEKI_TOKEN_VERIFIER_PREVIOUS_KEY_REF" "env:COPY_B"
                 "KONBINI_KOSEKI_TOKEN_VERIFIER_PREVIOUS_KEY_LABEL" "t0"))))
