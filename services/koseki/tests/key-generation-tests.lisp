(in-package #:konbini.service.koseki.tests)

;;;; Which generations of a verifier key are lost, and what changed between two starts (KEY-01 to
;;;; KEY-04), without a database. The helpers are prefixed GENERATION-.

(defun generation-facts (use)
  "(PURPOSE LABEL SESSIONS API-TOKENS SETUP-TOKENS) of USE, a GENERATION-USE."
  (list (generation-use-purpose use) (generation-use-generation use) (generation-use-sessions use)
        (generation-use-api-tokens use) (generation-use-setup-tokens use)))

(defun generation-key (label octet)
  "The VERIFIER-KEY of LABEL whose 32 octets are each OCTET."
  (make-verifier-key label (credential-secret-of octet)))

(define-test a-lost-generation-is-found-by-its-purpose
  ;; The starting test of WP31, KEY-04. The keys accept s2 for sessions and t2 for tokens, so a token
  ;; under s2 and a session under t2 are both lost.
  ;; WATCHED: the two purposes share one set of labels
  (let ((uses (list (make-generation-use :session "s2" :sessions 1)
                    (make-generation-use :session "t2" :sessions 2)
                    (make-generation-use :token "s2" :api-tokens 3 :setup-tokens 1)
                    (make-generation-use :token "t2" :api-tokens 4))))
    (is equal '((:session "t2" 2 0 0) (:token "s2" 0 3 1))
        (mapcar #'generation-facts (lost-generations uses (store-keys))))
    (is equal '() (lost-generations '() (store-keys)))))

(define-test the-previous-generation-is-not-lost
  ;; KEY-02: the old current key stays accepted. WATCHED: the current label alone compared
  (let ((uses (list (make-generation-use :session "s1" :sessions 1)
                    (make-generation-use :session "s2" :sessions 1)
                    (make-generation-use :token "t1" :setup-tokens 1))))
    (is equal '((:token "t1" 0 0 1))
        (mapcar #'generation-facts (lost-generations uses (store-keys :previous? t))))))

(define-test a-use-prints-its-counts-and-not-its-label
  ;; WATCHED: the label printed too
  (let ((use (make-generation-use :token "canary-label" :api-tokens 3 :setup-tokens 1)))
    (is string= "#<GENERATION-USE token sessions 0 api-tokens 3 setup-tokens 1>" (prin1-to-string use))
    (false (search "canary" (with-output-to-string (out) (describe use out))))))

;;; The digest of a key

(defun generation-hex (octets)
  "OCTETS as a text of lowercase hexadecimal digits."
  (map 'string #'code-char (hex-text octets nil)))

(define-test the-digest-of-a-key-is-pinned
  ;; It is compared with what an earlier release stored, so another form would warn of every key once.
  ;; The two were made with Python's hmac. WATCHED: a field without its length
  (is equal '("4f5076e685260df2da39b68ea63154fdd62e121f5fb4a0f880be317d1bb44d8e"
              "f4745403a9297228feea8a872d4139db9ef141b52cb34a972a867c1296835916")
      (list (generation-hex (generation-digest (generation-key "s2" 2) :session))
            (generation-hex (generation-digest (generation-key "t2" 3) :token)))))

(define-test a-digest-tells-key-label-and-purpose-apart-and-is-no-verifier
  ;; WATCHED: the purpose, or the label, left out of the HMAC
  (let ((digest (generation-digest (generation-key "a" 1) :session)))
    (is equalp digest (generation-digest (generation-key "a" 1) :session))
    (is = 32 (length digest))
    (dolist (other (list (generation-digest (generation-key "a" 2) :session)
                         (generation-digest (generation-key "b" 1) :session)
                         (generation-digest (generation-key "a" 1) :token)))
      (false (equalp digest other)))))

(define-test the-accepted-rows-are-two-to-four-in-order
  ;; WATCHED: the previous generation left out
  (flet ((shown (keys)
           (mapcar (lambda (row) (list (first row) (second row) (generation-hex (third row))))
                   (accepted-generation-rows keys)))
         (row (purpose label octet)
           (list (string-downcase (symbol-name purpose)) label
                 (generation-hex (generation-digest (generation-key label octet) purpose)))))
    (is equal (list (row :session "s2" 2) (row :token "t2" 3)) (shown (store-keys)))
    (is equal (list (row :session "s2" 2) (row :session "s1" 1) (row :token "t2" 3)
                    (row :token "t1" 4))
        (shown (make-verifier-keys :session (generation-key "s2" 2)
                                   :previous-session (generation-key "s1" 1)
                                   :token (generation-key "t2" 3)
                                   :previous-token (generation-key "t1" 4))))))

;;; What changed

(defun generation-row (purpose label octet)
  "A row whose digest is 32 times OCTET, a fresh vector."
  (list purpose label (credential-secret-of octet)))

(define-test each-kind-of-change-is-judged-by-purpose
  ;; KEY-01 to KEY-03, and the owner's answer 8A.
  ;; WATCHED: the digests not compared; the purposes not told apart; FIRST? never true
  (flet ((judged (accepted stored)
           (judge-generations (mapcar (lambda (row) (apply #'generation-row row)) accepted)
                              (mapcar (lambda (row) (apply #'generation-row row)) stored)))
         (entry (purpose &key first? added removed replaced)
           (list purpose :first? first? :added added :removed removed :replaced replaced)))
    (let ((both '(("session" "a" 1) ("token" "a" 2))))
      (is equal '() (judged both both) "an ordinary restart")
      (is equal (list (entry "session" :first? t :added '("a")) (entry "token" :first? t :added '("a")))
          (judged both '()) "a first start")
      (is equal (list (entry "token" :first? t :added '("a")))
          (judged both '(("session" "a" 1))) "the first of one purpose")
      (is equal (list (entry "session" :added '("b")))
          (judged '(("session" "b" 3) ("session" "a" 1) ("token" "a" 2)) both) "a rotation")
      (is equal (list (entry "session" :added '("c") :removed '("a")))
          (judged '(("session" "c" 4) ("session" "b" 3) ("token" "a" 2))
                  '(("session" "a" 1) ("session" "b" 3) ("token" "a" 2)))
          "a second rotation")
      (is equal (list (entry "token" :removed '("b")))
          (judged both (append both '(("token" "b" 5)))) "a retirement")
      (is equal (list (entry "token" :replaced '("a")))
          (judged '(("session" "a" 1) ("token" "a" 9)) both) "another key under the old label")
      (is equal '()
          (judged '(("session" "b" 3) ("session" "a" 1) ("token" "a" 2))
                  '(("session" "a" 1) ("session" "b" 3) ("token" "a" 2)))
          "current and previous swapped"))))

(define-test nothing-about-generations-shows-an-argument-in-the-wrong-place
  ;; WATCHED: CHECK-TYPE in place of %REQUIRE-UNPRINTED
  (let ((key (generation-key "a" 1)))
    (redaction-each
      (lost-generations m (store-keys))
      (lost-generations (list (make-generation-use :session "a")) m)
      (generation-digest m :session)
      (generation-digest key m)
      (accepted-generation-rows m)
      (judge-generations m '())
      (judge-generations '() m)
      (count-dependent-artifacts m :now 0 :absolute-ms 0 :idle-ms 0)
      (record-accepted-generations! m (store-keys))
      (record-accepted-generations! (service-of (slice-for "/nowhere/koseki.db")) m)
      (audit-database! m m)
      (audit-database! (service-of (slice-for "/nowhere/koseki.db")) m))))
