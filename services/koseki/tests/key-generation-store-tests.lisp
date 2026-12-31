(in-package #:konbini.service.koseki.tests)

;;;; Who depends on a generation, against a database (the state model: "An artifact depends on the
;;;; generation named in its row"). The helpers are prefixed GENERATION-, as in
;;;; key-generation-tests.lisp.

(defun generation-counts (connection &key (now +store-now+))
  "GENERATION-FACTS of what COUNT-DEPENDENT-ARTIFACTS answers at NOW."
  (mapcar #'generation-facts
          (with-read-transaction (connection)
            (count-dependent-artifacts connection :now now :absolute-ms +sessions-absolute-ms+
                                                  :idle-ms +sessions-idle-ms+))))

(defun generation-plant! (connection kind number label &rest row)
  "One artifact of KIND, :SESSION, :API-TOKEN or :SETUP-TOKEN, with the identifier NUMBER, whose row
names the generation LABEL. ROW is given to the STORE- function of the kind."
  (let ((id (invariant-uuid number)))
    (multiple-value-bind (store! credential table)
        (ecase kind
          (:session (values #'store-session! (store-credential id) "sessions"))
          (:api-token (values #'store-api-token! (store-token-credential kind id) "api_tokens"))
          (:setup-token (values #'store-setup-token! (store-token-credential kind id)
                                "password_setup_tokens")))
      (apply store! connection (store-keys) credential row)
      (execute! connection (format nil "UPDATE ~A SET generation = ? WHERE id = ?" table) label id))))

(define-test one-setup-token-keeps-the-generation-of-the-token-key
  ;; ADR 0012: "while an unexpired, unrevoked artifact still depends" on it.
  ;; WATCHED: the setup tokens left out of the count
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (store-setup-token! connection (store-keys) (store-token-credential :setup-token))
      (is equal '((:token "t2" 0 0 1)) (generation-counts connection)))))

(define-test a-session-past-its-idle-lifetime-does-not-count
  ;; WATCHED: the idle lifetime not judged
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (store-session! connection (store-keys) (store-credential (invariant-uuid 1)))
      (store-session! connection (store-keys) (store-credential (invariant-uuid 2))
                      :issued-at (- +store-now+ +sessions-idle-ms+))
      (is equal '((:session "s2" 1 0 0)) (generation-counts connection)))))

(define-test an-artifact-counts-exactly-while-it-can-authenticate
  ;; Each row is the only one of its database's kind: the count is one or nothing, on both sides of
  ;; every limit. A count that is too high refuses a good start, one too low signs people out.
  ;; WATCHED, each: the revocation, by kind, the consumption or a lifetime not judged; <= for <, by
  ;; kind; an API token without an expiry left out
  (let ((now +store-now+))
    (dolist (row `((1 :session :issued-at ,now)
                   (0 :session :issued-at ,now :revoked-at ,now)
                   ;; used a moment ago, and at the end of the absolute lifetime
                   (1 :session :issued-at ,(- now +sessions-absolute-ms+ -1) :last-used-at ,now)
                   (0 :session :issued-at ,(- now +sessions-absolute-ms+) :last-used-at ,now)
                   (1 :session :issued-at ,(- now +sessions-idle-ms+ -1))
                   (0 :session :issued-at ,(- now +sessions-idle-ms+))
                   ;; a clock set back
                   (1 :session :issued-at ,(+ now 5000))
                   (1 :api-token)
                   (1 :api-token :issued-at 1)
                   (0 :api-token :revoked-at ,now)
                   (1 :api-token :issued-at 1 :expires-at ,(1+ now))
                   (0 :api-token :issued-at 1 :expires-at ,now)
                   (0 :api-token :issued-at 1 :expires-at ,(1+ now) :revoked-at 2)
                   (1 :setup-token :issued-at 1 :expires-at ,(1+ now))
                   (0 :setup-token :issued-at 1 :expires-at ,now)
                   (0 :setup-token :consumed-at ,now)
                   (0 :setup-token :revoked-at ,now)))
      (destructuring-bind (count kind . options) row
        (with-database (path)
          (with-connection (connection path)
            (store-account! connection)
            (apply #'generation-plant! connection kind 1 "a" options)
            (is equal (if (zerop count)
                          '()
                          (list (ecase kind
                                  (:session '(:session "a" 1 0 0))
                                  (:api-token '(:token "a" 0 1 0))
                                  (:setup-token '(:token "a" 0 0 1)))))
                (generation-counts connection) "~S" row)))))))

(define-test an-api-token-without-an-expiry-depends-for-ever
  ;; ADR 0012: it "never stops depending on its generation by itself".
  ;; WATCHED: a token without an expiry left out
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (generation-plant! connection :api-token 1 "t1")
      (generation-plant! connection :setup-token 2 "t1")
      (generation-plant! connection :session 3 "s1")
      (is equal '((:token "t1" 0 1 0))
          (generation-counts connection :now (+ +store-now+ (* 100 366 86400000)))))))

(define-test the-uses-are-by-purpose-and-label-and-the-tokens-of-one-label-are-one-use
  ;; WATCHED: the setup tokens an entry of their own; no order
  (with-database (path)
    (with-connection (connection path)
      (store-account! connection)
      (store-account! connection :subject +store-other-subject+ :login-name "ren")
      (dolist (artifact '((:setup-token 1 "a") (:api-token 3 "b") (:api-token 4 "a")
                          (:api-token 5 "a") (:session 6 "z") (:session 7 "a") (:session 8 "z")))
        (apply #'generation-plant! connection artifact))
      (dolist (artifact '((:setup-token 2 "c") (:session 9 "z")))
        (apply #'generation-plant! connection (append artifact
                                                      (list :subject +store-other-subject+))))
      (is equal '((:session "a" 1 0 0) (:session "z" 3 0 0)
                  (:token "a" 0 2 1) (:token "b" 0 1 0) (:token "c" 0 0 1))
          (generation-counts connection)))))

(define-test the-count-runs-on-a-connection-that-refuses-writes
  ;; a preflight's connection
  (with-database (path)
    (with-connection (connection path) (store-account! connection)
      (generation-plant! connection :session 1 "a"))
    (with-connection (connection path :verifier)
      (is equal '((:session "a" 1 0 0)) (generation-counts connection)))))
