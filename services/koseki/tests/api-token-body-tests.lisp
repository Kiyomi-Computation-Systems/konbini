(in-package #:konbini.service.koseki.tests)

;;;; The representation ApiToken, and the body that makes one. The helpers are prefixed TOKEN-BODY-.

(define-test an-api-token-is-shown-without-its-secret-unless-that-is-given
  ;; FL-KOS-SECRET-01; TOK-08; the owner's answer 4A. WATCH IT FAIL: the member token written as null
  ;; when it is not given; state in the metadata; a missing label left out
  (let* ((token (make-api-token :id *canary-credential-id* :subject +store-subject+ :label nil
                                :permissions '(:admin) :issued-at +store-now+ :generation "t2"
                                :expires-at (+ 1000 +store-now+)))
         (id (format nil "{\"id\":\"~A\"," *canary-credential-id*))
         (made "\"label\":null,\"permissions\":[\"admin\"],\"created_at\":\"2026-09-13T14:25:31.482Z\",")
         (end "\"expires_at\":\"2026-09-13T14:25:32.482Z\",\"key_generation\":\"t2\"")
         (used "\"last_used_at\":null,"))
    (flet ((text (&rest parts) (apply #'concatenate 'string parts)))
      (is equal (text id made end "}") (write-json (api-token-metadata token)))
      (is equal (text id made used end ",\"state\":\"active\"}")
          (write-json (api-token-body token +store-now+)))
      (is equal (text id made used end ",\"state\":\"expired\"}")
          (write-json (api-token-body token (+ 1000 +store-now+))))
      (is equal (text id "\"token\":\"abc\"," made used end ",\"state\":\"active\"}")
          (write-json (api-token-body token +store-now+ :text "abc"))))))

(define-test a-token-body-takes-each-member-from-its-own-slot
  ;; WATCH IT FAIL: two times exchanged; the grant left out; the subject or the time of the
  ;; revocation shown
  (let ((token (make-api-token :id "canary-id" :subject "canary-subject" :label "laptop"
                               :permissions '() :generation "t9" :issued-at 0 :last-used-at 1000
                               :expires-at 3000 :revoked-at 2000)))
    (is equalp '(("id" . "canary-id") ("label" . "laptop") ("permissions" . #())
                 ("created_at" . "1970-01-01T00:00:00.000Z")
                 ("last_used_at" . "1970-01-01T00:00:01.000Z")
                 ("expires_at" . "1970-01-01T00:00:03.000Z") ("key_generation" . "t9")
                 ("state" . "revoked"))
        (konbini.lib.json:json-object-members (api-token-body token 2500)))
    (is equal '("id" "label" "permissions" "created_at" "expires_at" "key_generation")
        (mapcar #'car (konbini.lib.json:json-object-members (api-token-metadata token))))))

(define-test a-token-body-refuses-a-wrong-argument-without-showing-it
  (let ((token (make-api-token :id "i" :subject "s" :generation "g")))
    (dolist (text (list (vector "canary") (list "canary") 'canary 7
                        (format nil "canary~C" (code-char 0))
                        (format nil "canary~C" (code-char #xD800))))
      (credential-refusal-is-silent "a text" (lambda () (api-token-body token 1 :text text))))
    (credential-refusal-is-silent "a time" (lambda () (api-token-body token "canary")))
    (dolist (value (list "canary" nil (vector "canary")))
      (credential-refusal-is-silent "a token" (lambda () (api-token-body value 1)))
      (credential-refusal-is-silent "a token" (lambda () (api-token-metadata value))))))

;;; What a client sends

(defun token-body-read (text)
  "What the validator says of the body TEXT: the property list it passes, or the (CODE POINTER) of
each issue."
  (multiple-value-bind (outcome value)
      (funcall (api-token-creation-validator) nil '() (parse-json (utf-8 text)))
    (cond ((eq :pass outcome) value)
          (t
           (is equal "validation_error" (konbini.lib.http:refusal-code value))
           ;; no value that was sent is in an issue
           (false (search "canary" (prin1-to-string (konbini.lib.http:refusal-issues value))))
           (mapcar (lambda (issue)
                     (list (konbini.lib.http:issue-code issue)
                           (konbini.lib.http:issue-pointer issue)))
                   (konbini.lib.http:refusal-issues value))))))

(define-test the-body-of-a-new-token-is-read-into-its-label-grant-and-expiry
  ;; the owner's answer 3A. WATCH IT FAIL: permissions optional; a null that is refused; the label
  ;; not normalized
  (flet ((passed (label permissions expires-at)
           (list :label label :permissions permissions :expires-at expires-at)))
    (is equal (passed nil '() nil) (token-body-read "{\"permissions\":[]}"))
    (is equal (passed nil '(:admin) nil)
        (token-body-read "{\"permissions\":[\"admin\"],\"label\":null,\"expires_at\":null}"))
    (is equal (passed "My laptop" '() 1789309531482)
        (token-body-read "{\"permissions\":[],\"label\":\"My laptop\",\"expires_at\":\"2026-09-13T16:25:31.482+02:00\"}"))
    ;; NFC, as a display name; 64 of these are 128 code points as they are sent
    (let ((sent (format nil "{\"permissions\":[],\"label\":\"~V@{~A~:*~}\"}" 64
                        (coerce (list #\e (code-char #x301)) 'string))))
      (is equal (make-string 64 :initial-element (code-char #xE9))
          (getf (token-body-read sent) :label)))
    ;; that the time has passed is the transaction's to say
    (is equal (passed nil '() 0)
        (token-body-read "{\"permissions\":[],\"expires_at\":\"1970-01-01T00:00:00Z\"}"))))

(define-test the-body-of-a-new-token-is-refused-with-every-fault-and-no-value
  ;; WATCHED: the first issue alone. WATCH IT FAIL: an empty label taken for none
  (flet ((issues (&rest members)
           (token-body-read (format nil "{~{~A~^,~}}" members))))
    (let ((good "\"permissions\":[]"))
      (is equal '(("required" "/permissions")) (issues))
      (is equal '(("not_an_array" "/permissions")) (issues "\"permissions\":null"))
      (is equal '(("not_an_array" "/permissions")) (issues "\"permissions\":\"admin\""))
      (is equal '(("unknown_permission" "/permissions/0") ("repeated_permission" "/permissions/2"))
          (issues "\"permissions\":[\"canary\",\"admin\",\"admin\"]"))
      (dolist (label '("\"\"" "\"   \"" "\"canary\\u0007\""))
        (is equal '(("invalid_label" "/label")) (issues good (format nil "\"label\":~A" label))
            "~A" label))
      (is equal '(("invalid_label" "/label"))
          (issues good (format nil "\"label\":\"~A\"" (make-string 65 :initial-element #\a))))
      (dolist (label '("7" "false" "[\"canary\"]" "{}"))
        (is equal '(("not_a_string" "/label")) (issues good (format nil "\"label\":~A" label))
            "~A" label))
      (dolist (time '("\"canary\"" "\"\"" "\"2026-09-13\"" "\"2026-09-13T14:25:31\""
                      "\"2026-02-30T00:00:00Z\""))
        (is equal '(("invalid_timestamp" "/expires_at"))
            (issues good (format nil "\"expires_at\":~A" time)) "~A" time))
      (is equal '(("not_a_string" "/expires_at")) (issues good "\"expires_at\":1789309531482"))
      ;; one answer tells all that is wrong, an unknown member first
      (is equal '(("unknown_member" "/colour") ("invalid_label" "/label")
                  ("required" "/permissions") ("invalid_timestamp" "/expires_at"))
          (issues "\"label\":\"\"" "\"expires_at\":\"canary\"" "\"colour\":1"))))
  (is equal '(("not_an_object" "")) (token-body-read "[]")))
