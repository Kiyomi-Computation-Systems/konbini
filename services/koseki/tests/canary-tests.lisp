(in-package #:konbini.service.koseki.tests)

;;;; The canary search can fail: each form and each place gets a planted value.

(defparameter *canary-value* "canary~~~1"
  "The value of the canary these tests plant.")

(defparameter *canary-body* "{\"password\":\"canary~~~1\"}"
  "A request body that holds it.")

(defparameter *canary-planted-forms*
  '(((:value :raw) . "63616e6172797e7e7e31")
    ((:value :hex-lower) . "63616e6172797e7e7e31")
    ((:value :hex-upper) . "63616E6172797E7E7E31")
    ((:value :base64) . "Y2FuYXJ5fn5+MQ")
    ((:value :base64url) . "Y2FuYXJ5fn5-MQ")
    ((:value :base64-at-1) . "NhbmFyeX5+fj")
    ((:value :base64-at-2) . "jYW5hcnl+fn4x")
    ((:value :base64url-at-1) . "NhbmFyeX5-fj")
    ((:value :base64url-at-2) . "jYW5hcnl-fn4x")
    ((:value :percent-lower) . "%63%61%6e%61%72%79%7e%7e%7e%31")
    ((:value :percent-upper) . "%63%61%6E%61%72%79%7E%7E%7E%31")
    ((:value :sha-256 :raw) . "0cae9719a955437fdb346f651947e144f2a57e7f78b7aa5215f3a8ce20abd283")
    ((:value :sha-256 :hex-lower) . "0cae9719a955437fdb346f651947e144f2a57e7f78b7aa5215f3a8ce20abd283")
    ((:value :sha-256 :hex-upper) . "0CAE9719A955437FDB346F651947E144F2A57E7F78B7AA5215F3A8CE20ABD283")
    ((:value :sha-256 :base64) . "DK6XGalVQ3/bNG9lGUfhRPKlfn94t6pSFfOoziCr0oM")
    ((:value :sha-256 :base64url) . "DK6XGalVQ3_bNG9lGUfhRPKlfn94t6pSFfOoziCr0oM")
    ((:value :sha-256 :percent-lower) . "%0c%ae%97%19%a9%55%43%7f%db%34%6f%65%19%47%e1%44%f2%a5%7e%7f%78%b7%aa%52%15%f3%a8%ce%20%ab%d2%83")
    ((:value :sha-256 :percent-upper) . "%0C%AE%97%19%A9%55%43%7F%DB%34%6F%65%19%47%E1%44%F2%A5%7E%7F%78%B7%AA%52%15%F3%A8%CE%20%AB%D2%83")
    ((:value :sha-1 :raw) . "8d84438198369e6056f0029444ded55d7a81208e")
    ((:value :sha-1 :hex-lower) . "8d84438198369e6056f0029444ded55d7a81208e")
    ((:value :sha-1 :hex-upper) . "8D84438198369E6056F0029444DED55D7A81208E")
    ((:value :sha-1 :base64) . "jYRDgZg2nmBW8AKURN7VXXqBII4")
    ((:value :sha-1 :base64url) . "jYRDgZg2nmBW8AKURN7VXXqBII4")
    ((:value :sha-1 :percent-lower) . "%8d%84%43%81%98%36%9e%60%56%f0%02%94%44%de%d5%5d%7a%81%20%8e")
    ((:value :sha-1 :percent-upper) . "%8D%84%43%81%98%36%9E%60%56%F0%02%94%44%DE%D5%5D%7A%81%20%8E")
    ((:value :md5 :raw) . "9aa1b272f2a5c128f5ccc5b2fd9249ff")
    ((:value :md5 :hex-lower) . "9aa1b272f2a5c128f5ccc5b2fd9249ff")
    ((:value :md5 :hex-upper) . "9AA1B272F2A5C128F5CCC5B2FD9249FF")
    ((:value :md5 :base64) . "mqGycvKlwSj1zMWy/ZJJ/w")
    ((:value :md5 :base64url) . "mqGycvKlwSj1zMWy_ZJJ_w")
    ((:value :md5 :percent-lower) . "%9a%a1%b2%72%f2%a5%c1%28%f5%cc%c5%b2%fd%92%49%ff")
    ((:value :md5 :percent-upper) . "%9A%A1%B2%72%F2%A5%C1%28%F5%CC%C5%B2%FD%92%49%FF")
    ((:request-body :sha-256 :raw) . "885a5edb4e709d7e9673f01f316de5083eee0d229c53f6e125b3f55f7fd786fb")
    ((:request-body :sha-256 :hex-lower) . "885a5edb4e709d7e9673f01f316de5083eee0d229c53f6e125b3f55f7fd786fb")
    ((:request-body :sha-256 :hex-upper) . "885A5EDB4E709D7E9673F01F316DE5083EEE0D229C53F6E125B3F55F7FD786FB")
    ((:request-body :sha-256 :base64) . "iFpe205wnX6Wc/AfMW3lCD7uDSKcU/bhJbP1X3/Xhvs")
    ((:request-body :sha-256 :base64url) . "iFpe205wnX6Wc_AfMW3lCD7uDSKcU_bhJbP1X3_Xhvs")
    ((:request-body :sha-256 :percent-lower) . "%88%5a%5e%db%4e%70%9d%7e%96%73%f0%1f%31%6d%e5%08%3e%ee%0d%22%9c%53%f6%e1%25%b3%f5%5f%7f%d7%86%fb")
    ((:request-body :sha-256 :percent-upper) . "%88%5A%5E%DB%4E%70%9D%7E%96%73%F0%1F%31%6D%E5%08%3E%EE%0D%22%9C%53%F6%E1%25%B3%F5%5F%7F%D7%86%FB")
    ((:request-body :sha-1 :raw) . "0bc238a5d7e3683f1a9f00a21806b57a21affd69")
    ((:request-body :sha-1 :hex-lower) . "0bc238a5d7e3683f1a9f00a21806b57a21affd69")
    ((:request-body :sha-1 :hex-upper) . "0BC238A5D7E3683F1A9F00A21806B57A21AFFD69")
    ((:request-body :sha-1 :base64) . "C8I4pdfjaD8anwCiGAa1eiGv/Wk")
    ((:request-body :sha-1 :base64url) . "C8I4pdfjaD8anwCiGAa1eiGv_Wk")
    ((:request-body :sha-1 :percent-lower) . "%0b%c2%38%a5%d7%e3%68%3f%1a%9f%00%a2%18%06%b5%7a%21%af%fd%69")
    ((:request-body :sha-1 :percent-upper) . "%0B%C2%38%A5%D7%E3%68%3F%1A%9F%00%A2%18%06%B5%7A%21%AF%FD%69")
    ((:request-body :md5 :raw) . "52db9040bd5d30004dcf9d02dcea57a6")
    ((:request-body :md5 :hex-lower) . "52db9040bd5d30004dcf9d02dcea57a6")
    ((:request-body :md5 :hex-upper) . "52DB9040BD5D30004DCF9D02DCEA57A6")
    ((:request-body :md5 :base64) . "UtuQQL1dMABNz50C3OpXpg")
    ((:request-body :md5 :base64url) . "UtuQQL1dMABNz50C3OpXpg")
    ((:request-body :md5 :percent-lower) . "%52%db%90%40%bd%5d%30%00%4d%cf%9d%02%dc%ea%57%a6")
    ((:request-body :md5 :percent-upper) . "%52%DB%90%40%BD%5D%30%00%4D%CF%9D%02%DC%EA%57%A6")
    ((:request-body :stored-request :raw) . "c7c469aedd98b55ea7767a8e74609e77191e549a2e58ac8fbe6372a8d11e26ee")
    ((:request-body :stored-request :hex-lower) . "c7c469aedd98b55ea7767a8e74609e77191e549a2e58ac8fbe6372a8d11e26ee")
    ((:request-body :stored-request :hex-upper) . "C7C469AEDD98B55EA7767A8E74609E77191E549A2E58AC8FBE6372A8D11E26EE")
    ((:request-body :stored-request :base64) . "x8Rprt2YtV6ndnqOdGCedxkeVJouWKyPvmNyqNEeJu4")
    ((:request-body :stored-request :base64url) . "x8Rprt2YtV6ndnqOdGCedxkeVJouWKyPvmNyqNEeJu4")
    ((:request-body :stored-request :percent-lower) . "%c7%c4%69%ae%dd%98%b5%5e%a7%76%7a%8e%74%60%9e%77%19%1e%54%9a%2e%58%ac%8f%be%63%72%a8%d1%1e%26%ee")
    ((:request-body :stored-request :percent-upper) . "%C7%C4%69%AE%DD%98%B5%5E%A7%76%7A%8E%74%60%9E%77%19%1E%54%9A%2E%58%AC%8F%BE%63%72%A8%D1%1E%26%EE"))
  "Each form of the two, computed by another program: a :RAW form in hexadecimal, every other
one as it stands in a text.")

(defun canary-planted-octets (entry)
  "The octets of ENTRY, one of *CANARY-PLANTED-FORMS*."
  (destructuring-bind (form . text) entry
    (if (eq :raw (first (last form)))
        (coerce (nlet next ((index (- (length text) 2)) (octets '()))
                  (if (minusp index)
                      octets
                      (next (- index 2)
                            (cons (parse-integer text :start index :end (+ index 2) :radix 16)
                                  octets))))
                '(vector (unsigned-byte 8)))
        (utf-8 text))))

(defun canary-planted (&rest form)
  "The octets of the planted form named FORM."
  (canary-planted-octets (assoc form *canary-planted-forms* :test #'equal)))

(defun canary-planted-text (&rest form)
  (map 'string #'code-char (apply #'canary-planted form)))

(defun canary-test-search ()
  (make-canary-search (list (make-canary "test-secret" *canary-value*))
                      :request-bodies (list *canary-body*)))

(defun canary-between (octets)
  "OCTETS with other text before and after."
  (concatenate '(vector (unsigned-byte 8)) (utf-8 "before ") octets (utf-8 " after")))

(define-test a-base64url-copy-in-the-database-is-found
  ;; the package's watched failure
  (with-database (path)
    (with-connection (connection path)
      (execute! connection
                "INSERT INTO accounts (subject, login_name, display_name, state, revision, created_at_ms, updated_at_ms) VALUES ('s-1', 'hana', ?, 'active', 1, 1, 1)"
                (canary-planted-text :value :base64url)))
    (true (member '("database koseki.db table accounts column display_name" "test-secret"
                    (:value :base64url))
                  (search-database (canary-test-search) path) :test #'equal))))

(define-test every-form-of-a-canary-is-found
  (let ((search (canary-test-search)))
    (dolist (entry *canary-planted-forms*)
      (let ((found (search-content search "here" (canary-between (canary-planted-octets entry)))))
        (true (member (list "here" "test-secret" (car entry)) found :test #'equal)
              "the form ~S was not found" (car entry))))
    ;; at the two ends of a content, and as the whole of it
    (dolist (content (list "canary~~~1 after" "before canary~~~1" "canary~~~1"))
      (is equal '(("here" "test-secret" (:value :raw))) (search-content search "here" content)))
    ;; the forms are these and no others
    (is equal '()
        (set-exclusive-or (mapcar #'car *canary-planted-forms*) (canary-search-forms search)
                          :test #'equal))))

(define-test a-canary-with-ends-is-found-by-its-first-and-last-eight
  ;; WATCHED: the ends left out of the forms
  (let* ((value "0123456789abcdefghij")
         (search (make-canary-search (list (make-canary "secret" value :ends? t)))))
    (is equal '(("here" "secret" (:value :first-8))) (search-content search "here" "a 01234567 b"))
    (is equal '(("here" "secret" (:value :last-8))) (search-content search "here" "a cdefghij b"))
    (is equal '() (search-content search "here" "0123456 defghij 89abcdef"))
    (is equal '() (search-content (make-canary-search (list (make-canary "secret" value))) "here"
                                  "a 01234567 b cdefghij")))
  ;; a value with no more than eight has no ends of its own
  (is equal '() (search-content (make-canary-search (list (make-canary "short" "01234567" :ends? t)))
                                "here" "1234567")))

(define-test a-value-in-a-basic-credential-is-found
  ;; WATCHED: the alignments left out of the forms
  (let ((search (make-canary-search (list (make-canary "test-secret" *canary-value*)))))
    (dolist (user '("" "a" "ad" "ada" "adam"))
      (true (search-content search "here"
                            (base64-text (utf-8 (format nil "~A:~A" user *canary-value*))))
            "the user ~S" user))))

(define-test what-koseki-may-store-is-no-finding
  ;; the verification plan: a keyed verifier and an Argon2id PHC string are allowed
  (let ((search (canary-test-search)))
    (dolist (content (list "" "can" "canary~~~" "anary~~~1" "canary~~~2" nil 7 1.5d0
                           "$argon2id$v=19$m=65536,t=3,p=4$c2FsdHNhbHRzYWx0c2FsdA$aGFzaA"
                           ;; HMAC-SHA-256 of the value under the key "key", hexadecimal
                           "11334a69db2aed264e92b01b53539f595b4d524b20b27e686d2d7812f7f80121"))
      (is equal '() (search-content search "here" content)))))

(define-test an-answer-is-searched-in-its-headers-and-its-body
  (let ((search (canary-test-search))
        (copy (canary-planted-text :value :base64url)))
    (flet ((places (headers body)
             (mapcar #'first (search-answer search "sign-in" (list 201 headers body)))))
      (is equal '() (places '(:content-type "application/json") "{}"))
      (is equal '("answer sign-in header set-cookie")
          (places (list :content-type "text/plain" :set-cookie copy) nil))
      (is equal '("answer sign-in body") (places '() copy))
      (is equal '("answer sign-in body") (places '() (utf-8 copy)))
      ;; a body in pieces is one body
      (is equal '("answer sign-in body")
          (places '() (list (subseq copy 0 5) (subseq copy 5))))
      ;; a refusal and a failure are answers like any other
      (dolist (status '(200 304 400 404 500))
        (is equal '("answer sign-in header x-a" "answer sign-in body")
            (mapcar #'first (search-answer search "sign-in"
                                           (list status (list :x-a copy) copy)))))
      ;; the name of a header is searched as it is and in lowercase
      (is equal '("answer sign-in header name") (places '(:|CANARY~~~1| "1") nil))
      (is equal '((:value :hex-upper) (:value :hex-lower))
          (mapcar #'third (search-answer search "sign-in"
                                         (list 200 (list (canary-planted-text :value :hex-upper) "1")
                                               nil))))
      ;; and a place never shows a canary
      (is equal '("answer sign-in header name" "a place whose name holds a canary")
          (remove-duplicates (places (list :|CANARY~~~1| "1" "canary~~~1" copy) nil)
                             :test #'string=)))))

(define-test a-log-event-is-searched-and-named
  (let ((recorder (make-log-recorder)))
    (funcall (recorder-function recorder) (make-event 1 :info "sign_in" '(("subject" . "s-1"))))
    (is equal '() (search-log (canary-test-search) recorder))
    (funcall (recorder-function recorder)
             (make-event 1 :warn "sign_in_failed"
                         (list (cons "reason" (canary-planted-text :value :base64url)))))
    (is equal '(("log event sign_in_failed" "test-secret" (:value :base64url)))
        (search-log (canary-test-search) recorder)))
  ;; whatever the level
  (dolist (level '(:debug :info :warn :error))
    (let ((recorder (make-log-recorder)))
      (funcall (recorder-function recorder)
               (make-event 1 level "sign_in" '(("reason" . "canary~~~1"))))
      (is equal '(("log event sign_in" "test-secret" (:value :raw)))
          (search-log (canary-test-search) recorder) "at the level ~A" level))))

(define-condition canary-reported (error)
  ((text :initarg :text :reader canary-reported-text))
  (:report (lambda (condition stream) (write-string (canary-reported-text condition) stream))))

(define-condition canary-printed (error)
  ((text :initarg :text :reader canary-printed-text))
  (:report "Nothing to see."))

(defmethod print-object ((condition canary-printed) stream)
  (if *print-escape*
      (print-unreadable-object (condition stream :type t)
        (write-string (canary-printed-text condition) stream))
      (call-next-method)))

(define-test a-condition-is-searched-in-its-report-and-as-it-prints
  (let ((search (canary-test-search))
        (copy (canary-planted-text :value :hex-lower)))
    (is equal '() (search-condition search (make-condition 'canary-reported :text "nothing")))
    (is equal '(("report of canary-reported" "test-secret" (:value :hex-lower)))
        (search-condition search (make-condition 'canary-reported :text copy)))
    (is equal '(("printed form of canary-printed" "test-secret" (:value :hex-lower)))
        (search-condition search (make-condition 'canary-printed :text copy)))))

(define-test a-raw-secret-in-an-idempotency-record-is-found
  ;; FL-KOS-SECRET-01, by the library that stores the record
  (with-database (path)
    (flet ((store! (key request-body response-body)
             (with-connection (connection path)
               (with-write-transaction (connection)
                 (store-response!
                  connection
                  (make-keyed-request (make-record-name :subject "s-1" :method :post
                                                        :path "/api-tokens"
                                                        :operation "accounts.createApiToken"
                                                        :key key)
                                      :body (utf-8 request-body))
                  1 (make-stored-response 201 '() :media-type "application/json"
                                                  :body (utf-8 response-body))))))
           (columns ()
             (remove "file" (search-database (canary-test-search) path)
                     :key (lambda (finding) (subseq (first finding) 0 4)) :test #'string=)))
      (store! "key-1" "{}" "{}")
      (is equal '() (search-database (canary-test-search) path))
      (store! "key-2" "{}" "{\"token\":\"canary~~~1\"}")
      (is equal '(("database koseki.db table idempotency_records column body" "test-secret"
                   (:value :raw)))
          (columns))
      ;; and the digest the library makes of a body that held the secret
      (store! "key-3" *canary-body* "{}")
      (true (member '("database koseki.db table idempotency_records column request_digest"
                      "test-secret" (:request-body :stored-request :raw))
                    (columns) :test #'equal)))))

(define-test a-digest-of-a-key-without-the-key-is-found
  ;; what a start stores of a key is no plain digest of it (the owner's answer 8A)
  (with-database (path)
    (let ((search (make-canary-search (koseki-canaries))))
      (with-started-service (service ledger path) (values))
      (with-connection (connection path)
        (is = 2 (query-value connection "SELECT count(*) FROM verifier_key_generations"))
        (is equal '() (search-database search path))
        (execute! connection "UPDATE verifier_key_generations SET digest = ? WHERE purpose = 'token'"
                  (sha-256 (canary-octets (find "token-verifier-key" (koseki-canaries)
                                                :key #'canary-name :test #'string=)))))
      (is equal '(("database koseki.db table verifier_key_generations column digest"
                   "token-verifier-key" (:value :sha-256 :raw)))
          (remove "file" (search-database search path)
                  :key (lambda (finding) (subseq (first finding) 0 4)) :test #'string=)))))

(define-test every-column-of-every-table-is-searched
  (with-database (path)
    (with-connection (connection path)
      (execute! connection "CREATE TABLE later (id INTEGER PRIMARY KEY, a TEXT NOT NULL DEFAULT 'x,(y', b BLOB CHECK (length(b) IN (1, 2, 10)), CONSTRAINT later_a UNIQUE (a, b), CHECK (a <> b))")
      (execute! connection "ALTER TABLE later ADD COLUMN \"c\" TEXT")
      (flet ((found-in ()
               (remove-if-not (lambda (place) (search "table" place))
                              (mapcar #'first (search-database (canary-test-search) path)))))
        (is equal '() (found-in))
        (execute! connection "INSERT INTO later (b) VALUES (?)" (canary-planted :value :raw))
        (is equal '("database koseki.db table later column b") (found-in))
        (execute! connection "UPDATE later SET b = NULL, c = ?"
                  (canary-planted-text :value :base64url))
        (is equal '("database koseki.db table later column c") (found-in))))))

(define-test a-value-no-row-holds-is-found-in-the-files
  ;; a removed row in the write-ahead log, then a comment of the schema in the main file
  (with-database (path)
    (with-connection (keeper path)
      (declare (ignorable keeper))
      (with-connection (connection path)
        (execute! connection "CREATE TABLE gone (a TEXT) STRICT")
        (execute! connection "INSERT INTO gone (a) VALUES (?)" "canary~~~1")
        (execute! connection "DROP TABLE gone"))
      (is equal '(("file koseki.db-wal" "test-secret" (:value :raw)))
          (search-database (canary-test-search) path))))
  (with-database (path)
    (with-connection (connection path)
      (execute! connection "CREATE TABLE odd (a TEXT /* canary~~~1 */) STRICT"))
    (is equal '(("file koseki.db" "test-secret" (:value :raw)))
        (search-database (canary-test-search) path))))

(define-test the-canaries-are-distinct-and-each-form-of-one-differs
  ;; a value whose Base64 equals its Base64url would hide a search that skips one
  (let ((canaries (koseki-canaries)))
    (is equal '("password" "session-secret" "api-token-secret" "setup-token-secret"
                "session-verifier-key" "token-verifier-key")
        (mapcar #'canary-name (subseq canaries 0 6)))
    (dolist (canary (subseq canaries 0 6))
      (let ((octets (canary-octets canary)))
        (is = 7 (length (remove-duplicates (mapcar (lambda (encoding)
                                                     (funcall (cdr encoding) octets))
                                                   *encodings*)
                                           :test #'equalp)))
        (unless (string= "password" (canary-name canary))
          (is = 32 (length octets)))
        ;; found under its own name only
        (is equal (list (list "here" (canary-name canary) '(:value :base64url)))
            (search-content (make-canary-search canaries) "here" (base64url-text octets)))))))

(define-test the-credential-texts-and-the-csrf-token-are-canaries
  (let* ((canaries (koseki-canaries))
         (search (make-canary-search canaries)))
    (is equal '("session-text" "api-token-text" "setup-token-text" "csrf-token")
        (mapcar #'canary-name (nthcdr 6 canaries)))
    (flet ((names (text)
             (sort (remove-duplicates (mapcar #'second (search-content search "here" text))
                                      :test #'string=)
                   #'string<)))
      (canary-each-wire-text
       (lambda (kind name secret-name)
         (let ((credential (make-credential kind *canary-credential-id*
                                            (canary-octets
                                             (find secret-name canaries
                                                   :key #'canary-name :test #'string=)))))
           ;; the text holds its secret in base64url, so both are found
           (is equal (sort (list name secret-name) #'string<)
               (names (credential-text credential))))))
      (is equal '("csrf-token")
          (names (csrf-token (make-credential :session *canary-credential-id*
                                              (canary-octets (second canaries)))))))))

(defun canary-each-wire-text (function)
  (funcall function :session "session-text" "session-secret")
  (funcall function :api-token "api-token-text" "api-token-secret")
  (funcall function :setup-token "setup-token-text" "setup-token-secret"))

(defparameter *canary-shapes*
  (list '("canary~~~1") '("a" . "canary~~~1") '|canary~~~1| :|canary~~~1| (vector "canary~~~1")
        (vector (vector "canary~~~1")) (coerce (utf-8 *canary-value*) 'list)
        (coerce (utf-8 *canary-value*) 'simple-vector) #p"/canary~~~1"
        (make-condition 'canary-reported :text "canary~~~1"))
  "A canary in each shape that is neither a text, octets nor a number.")

(defun canary-shown? (text)
  "True when TEXT shows the canary, as itself or as printed octets."
  (or (search "canary~~~1" text :test #'char-equal) (search "99 97 110" text)))

(defun canary-refusal (function)
  "The condition with which FUNCTION refuses, or NIL. The condition as it reports itself and
as it prints must not show the canary."
  (handler-case (progn (funcall function) nil)
    (error (condition)
      (false (canary-shown? (princ-to-string condition)))
      (false (canary-shown? (prin1-to-string condition)))
      condition)))

(define-test what-cannot-be-searched-is-refused-and-not-shown
  (let ((search (canary-test-search)))
    (flet ((refused (what place function)
             (let ((condition (canary-refusal function)))
               (true (typep condition 'content-unsearchable) "~A was not refused" what)
               (when (typep condition 'content-unsearchable)
                 (is string= place (content-unsearchable-place condition))))))
      (dolist (shape *canary-shapes*)
        (refused "a content" "here" (lambda () (search-content search "here" shape)))
        (refused "a header" "answer x header set-cookie"
                 (lambda () (search-answer search "x" (list 200 (list :set-cookie shape) nil))))
        (refused "a part of a body" "answer x body"
                 (lambda () (search-answer search "x" (list 200 '() (list "a" shape)))))
        (unless (equal '("canary~~~1") shape) ; which is a body in one piece
          (unless (equal '("a" . "canary~~~1") shape)
            (refused "headers" "answer x headers"
                     (lambda () (search-answer search "x" (list 200 (list :a 1 shape) nil)))))
          (refused "a body" "answer x body"
                   (lambda () (search-answer search "x" (list 200 '() shape)))))
        (unless (symbolp shape)
          (refused "the name of a header" "answer x header name"
                   (lambda () (search-answer search "x" (list 200 (list shape "1") nil)))))
        (refused "an answer" "answer x" (lambda () (search-answer search "x" (list 200 shape))))
        (refused "an answer" "answer x" (lambda () (search-answer search "x" shape)))
        (refused "a log event" "log recorder"
                 (lambda () (funcall (recorder-function (make-log-recorder)) shape)))
        (refused "a request body" "request body"
                 (lambda () (make-canary-search '() :request-bodies (list shape))))
        (refused "a canary" "canaries" (lambda () (make-canary-search (list shape)))))
      ;; the place of a refusal shows no canary either
      (refused "a header" "a place whose name holds a canary"
               (lambda () (search-answer search "x" (list 200 '("canary~~~1" (1)) nil)))))
    ;; a number is searched as its digits
    (is equal '(("here" "digits" (:value :raw)))
        (search-content (make-canary-search (list (make-canary "digits" "12345678"))) "here"
                        9912345678))))

(define-test a-value-the-search-cannot-look-for-is-no-canary
  (flet ((reason (name value)
           (let ((condition (canary-refusal (lambda () (make-canary name value)))))
             (when (typep condition 'canary-refused)
               (canary-refused-reason condition)))))
    (is eq :too-short (reason "a" ""))
    (is eq :too-short (reason "a" "abc"))
    (is eq nil (reason "a" "abcd"))
    ;; a JSON text writes these two in another way
    (is eq :escaped-in-json (reason "a" "canary~~~1\""))
    (is eq :escaped-in-json (reason "a" "canary~~~1\\"))
    (dolist (shape *canary-shapes*)
      (is eq :neither-text-nor-octets (reason "a" shape))
      (is eq :name (reason shape "abcd")))
    (is eq :no-canary-held
        (canary-refused-reason
         (canary-refusal (lambda ()
                           (make-canary-search (list (make-canary "a" "abcd"))
                                               :request-bodies '("canary~~~1"))))))))

(define-test base64-of-a-value-with-text-after-it-is-found
  ;; the last digit of a value alone holds bits that the next octet fills
  (let ((octets (utf-8 "canary~~~1 and more")))
    (is equal '(("here" "test-secret" (:value :base64)))
        (search-content (canary-test-search) "here" (base64-text octets)))
    (is equal '(("here" "test-secret" (:value :base64url)))
        (search-content (canary-test-search) "here" (base64url-text octets)))))

(define-test a-body-digest-is-named-after-the-canary-its-body-holds
  (let ((search (make-canary-search (list (make-canary "other" "canary~~~other")
                                          (make-canary "test-secret" *canary-value*))
                                    :request-bodies (list *canary-body*))))
    (is equal '(("here" "test-secret" (:request-body :md5 :hex-lower)))
        (search-content search "here" (canary-planted :request-body :md5 :hex-lower)))))

(define-test the-search-changes-no-file
  (with-logged-copy (copy)
    (let ((before (file-contents copy)))
      (search-database (canary-test-search) copy)
      (is equalp before (file-contents copy)))))

(define-test nothing-of-the-harness-prints-a-canary
  (let ((search (canary-test-search)))
    (dolist (object (list (make-canary "test-secret" *canary-value*) search
                          (search-content search "here" *canary-value*)))
      (is equal '() (search-content search "printed" (format nil "~S ~:*~A" object))))))

;;; The digests and encodings

(defun canary-hex (octets) (map 'string #'code-char (hex-text octets nil)))

(define-test sha-1-and-md5-give-the-published-values
  ;; FIPS 180 and RFC 1321: each name stands for its own algorithm
  (dolist (case '(("" "da39a3ee5e6b4b0d3255bfef95601890afd80709"
                   "d41d8cd98f00b204e9800998ecf8427e")
                  ("abc" "a9993e364706816aba3e25717850c26c9cd0d89d"
                   "900150983cd24fb0d6963f7d28e17f72")))
    (destructuring-bind (text sha-1 md5) case
      (is string= sha-1 (canary-hex (sha-1 (utf-8 text))))
      (is string= md5 (canary-hex (md5 (utf-8 text)))))))

(define-test base64-gives-the-published-values
  ;; RFC 4648, section 10, without the padding
  (flet ((text (octets) (map 'string #'code-char octets)))
    (dolist (case '(("" . "") ("f" . "Zg") ("fo" . "Zm8") ("foo" . "Zm9v") ("foob" . "Zm9vYg")
                    ("fooba" . "Zm9vYmE") ("foobar" . "Zm9vYmFy")))
      (is string= (cdr case) (text (base64-text (utf-8 (car case)))))
      (is string= (cdr case) (text (base64url-text (utf-8 (car case))))))
    (is string= "+/8" (text (base64-text (coerce '(251 255) '(vector (unsigned-byte 8))))))
    (is string= "-_8" (text (base64url-text (coerce '(251 255) '(vector (unsigned-byte 8))))))))
