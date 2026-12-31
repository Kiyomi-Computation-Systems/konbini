(in-package #:konbini.service.koseki.tests)

;;;; The gate and the stored answers of the operations that take a key. Helpers are prefixed GATE-.

(defun gate-text (stored)
  (sb-ext:octets-to-string (stored-response-body stored) :external-format :utf-8))

(defun gate-metadata (&rest more)
  (json-object-from-alist (list* (cons "id" *canary-credential-id*) (cons "expires_at" :null)
                                 more)))

(define-test an-answer-comes-back-from-its-record-as-it-was
  (let* ((answer (list 201 (list :location "/api/v1/x/1" :etag "\"abc\"")
                       (json-object-from-alist '(("id" . "1") ("name" . "Zoë") ("none" . #())))))
         (again (replayed-answer (stored-answer answer))))
    (is equal (subseq answer 0 2) (subseq again 0 2))
    (is equal "{\"id\":\"1\",\"name\":\"Zoë\",\"none\":[]}" (gate-text (stored-answer answer)))
    (is equal (write-json (third answer)) (write-json (third again)))))

(define-test an-answer-of-another-shape-is-refused-without-being-shown
  ;; DESTRUCTURING-BIND's condition prints the answer. WATCHED: the answer destructured unchecked
  (dolist (answer (list (list 201 "canary-marker")
                        (list 201 '() :null "canary-marker")
                        (list* 201 '() "canary-marker")
                        "canary-marker"))
    (credential-refusal-is-silent "an answer" (lambda () (stored-answer answer)))))

(define-test the-record-of-a-secret-is-a-refusal-that-says-which-credential-was-made
  ;; FL-KOS-SECRET-01; ADR 0014, "Idempotency and retries"; the owner's open question (b), whose
  ;; answer changes the one text here. WATCHED: the members at the top, beside credential
  (let ((stored (not-replayable-response (gate-metadata))))
    (is eql 409 (stored-response-status stored))
    (is equal '() (stored-response-headers stored))
    (is equal (format nil "{\"credential\":{\"id\":\"~A\",\"expires_at\":null}}"
                      *canary-credential-id*)
        (gate-text stored))
    (let ((refusal (replayed-answer stored)))
      (is equal "credential_secret_not_replayable" (konbini.lib.http:refusal-code refusal))
      (is equal '("credential") (mapcar #'car (konbini.lib.http:refusal-members refusal))))))

(define-test the-body-that-shows-a-secret-is-refused-as-metadata
  ;; WATCHED: %METADATA? that takes any object
  (credential-refusal-is-silent
   "a body with a token"
   (lambda () (not-replayable-response (gate-metadata (cons "token" "canary")))))
  (credential-refusal-is-silent "no object" (lambda () (not-replayable-response "canary"))))

(define-test what-a-look-found-is-answered-or-left-to-the-operation
  (is eq nil (record-answer :first-use nil))
  (is eq nil (record-answer :made nil))
  (is equal "idempotency_key_reused"
      (konbini.lib.http:refusal-code (record-answer :idempotency-key-reused nil)))
  (is eql 201 (first (record-answer :replay (stored-answer (list 201 '() (gate-metadata))))))
  (is equal "credential_secret_not_replayable"
      (konbini.lib.http:refusal-code
       (record-answer :replay (not-replayable-response (gate-metadata))))))

(defun gate-ask (world &key (subject +store-subject+) (path "/x") (operation "x.make") (key "one")
                         (body "{}") query)
  "What the gate of OPERATION says to one request."
  (multiple-value-list
   (funcall (koseki-gate (world-service world) operation)
            (fixture-request-context :subject-id subject :principal-kind :session)
            (list :method :post :path path :query-string query)
            nil (utf-8 body) key)))

(define-test the-gate-passes-the-first-use-of-a-key-and-answers-every-other
  ;; WATCHED: the query left out of the digest; the operation, the path or the subject left out of
  ;; the name
  (with-sign-in-world (world)
    (flet ((use! (stored &rest request)
             (destructuring-bind (outcome keyed) (apply #'gate-ask world request)
               (is eq :pass outcome)
               (call-with-keyed-transaction (world-service world) keyed +store-now+
                                            (lambda (connection)
                                              (declare (ignore connection))
                                              (values :made stored nil))))))
      (use! (stored-answer (list 201 '() (gate-metadata))))
      (destructuring-bind (outcome answer) (gate-ask world)
        (is eq :replay outcome)
        (is eql 201 (first answer)))
      (dolist (other '((:body "[]") (:query "a=1")))
        (destructuring-bind (outcome refusal) (apply #'gate-ask world other)
          (is eq :refuse outcome "~S" other)
          (is equal "idempotency_key_reused" (konbini.lib.http:refusal-code refusal))))
      (dolist (other (list '(:key "two") '(:path "/y") '(:operation "x.other")
                           (list :subject +store-other-subject+)))
        (is eq :pass (first (apply #'gate-ask world other)) "~S" other))
      ;; the record of a secret refuses at the gate too: the application replays no 409
      (use! (not-replayable-response (gate-metadata)) :key "two")
      (destructuring-bind (outcome refusal) (gate-ask world :key "two")
        (is eq :refuse outcome)
        (is equal "credential_secret_not_replayable" (konbini.lib.http:refusal-code refusal))))))
