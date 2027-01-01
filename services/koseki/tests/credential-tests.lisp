(in-package #:konbini.service.koseki.tests)

;;;; The text of the three credentials. This file alone holds examples of the wire form.

(defparameter *credential-id* "0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05")

(defun credential-secret-of (octet)
  (make-array 32 :element-type '(unsigned-byte 8) :initial-element octet))

(define-test a-credential-reads-back-from-its-text-as-its-own-kind-only
  (dolist (kind '(:session :api-token :setup-token))
    (let ((text (credential-text (make-credential kind *credential-id*
                                                  (credential-secret-of 255)))))
      (dolist (other '(:session :api-token :setup-token))
        (let ((read (parse-credential other text)))
          (is equal (and (eq kind other) (list kind *credential-id* text))
              (and read (list (credential-kind read) (credential-id read)
                              (credential-text read)))))))))

;;; The wire form the owner decided on 2026-12-31, as literal texts. It outlives a release.

(defun credential-counting-secret ()
  "The octets 0 to 31."
  (let ((secret (make-array 32 :element-type '(unsigned-byte 8))))
    (dotimes (index 32 secret)
      (setf (aref secret index) index))))

(defparameter *credential-session-text*
  "konbini_session_0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05_AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8")

(defparameter *credential-texts*
  (list (cons :session *credential-session-text*)
        (cons :api-token
              "konbini_api_0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05_AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8")
        (cons :setup-token
              "konbini_setup_0199d0c5-7a10-7c3e-9f10-2b8e6a4d1c05_AAECAwQFBgcICQoLDA0ODxAREhMUFRYXGBkaGxwdHh8")))

(define-test each-credential-has-the-pinned-text
  (credential-each-text
   (lambda (kind text)
     (is string= text (credential-text (make-credential kind *credential-id*
                                                        (credential-counting-secret)))))))

(defun credential-each-text (function)
  (dolist (entry *credential-texts*)
    (funcall function (car entry) (cdr entry))))

(defun credential-altered (position replacement)
  "The pinned session text with the character at POSITION replaced by the text REPLACEMENT;
a negative POSITION counts from the end."
  (let* ((text *credential-session-text*)
         (at (if (minusp position) (+ (length text) position) position)))
    (concatenate 'string (subseq text 0 at) replacement (subseq text (1+ at)))))

(define-test every-other-spelling-is-no-credential
  (let ((text *credential-session-text*))
    (true (parse-credential :session text))
    (dolist (case (list (cons "uppercase identifier" (credential-altered 20 "D"))
                        (cons "version 4" (credential-altered 30 "4"))
                        (cons "another variant" (credential-altered 35 "c"))
                        (cons "no hyphen" (credential-altered 24 "0"))
                        (cons "another prefix" (credential-altered 0 "K"))
                        (cons "another separator" (credential-altered 52 "-"))
                        (cons "one short" (subseq text 0 (1- (length text))))
                        (cons "one more" (concatenate 'string text "A"))
                        (cons "padding" (concatenate 'string text "="))
                        (cons "padding in place" (credential-altered -1 "="))
                        (cons "a plus" (credential-altered -2 "+"))
                        (cons "a slash" (credential-altered -2 "/"))
                        (cons "a dot" (credential-altered -2 "."))
                        (cons "not ASCII" (credential-altered -2 (string (code-char 233))))
                        (cons "unused bits set" (credential-altered -1 "9"))
                        (cons "leading space" (concatenate 'string " " text))
                        (cons "trailing newline" (format nil "~A~%" text))
                        (cons "empty" "")
                        (cons "prefix alone" "konbini_session_")
                        (cons "very long" (make-string 1000000 :initial-element #\a))
                        (cons "very long with a good start"
                              (concatenate 'string text
                                           (make-string 1000000 :initial-element #\a)))))
      (true (null (parse-credential :session (cdr case))) "~A was read" (car case)))))

(define-test a-credential-holds-a-copy-of-its-secret
  (let* ((secret (credential-counting-secret))
         (credential (make-credential :session *credential-id* secret)))
    (fill secret 0)
    (is string= *credential-session-text* (credential-text credential))))

(defparameter *credential-canary* "canary~~~secret"
  "A text that must not turn up in a condition.")

(defun credential-refusal-is-silent (what function)
  "FUNCTION signals a TYPE-ERROR that neither holds nor prints what it was given."
  (let ((condition (handler-case (progn (funcall function) nil)
                     (type-error (condition) condition))))
    (true condition "~A was not refused" what)
    (when condition
      (is eq :redacted (type-error-datum condition))
      (false (search "canary" (princ-to-string condition)))
      (false (search "canary" (prin1-to-string condition))))))

(define-test a-refused-argument-is-not-shown
  (let ((secret (credential-counting-secret))
        (short (map '(vector (unsigned-byte 8)) #'char-code "canary~~~")))
    (credential-refusal-is-silent
     "a kind" (lambda () (make-credential *credential-canary* *credential-id* secret)))
    (credential-refusal-is-silent
     "an identifier" (lambda () (make-credential :session *credential-canary* secret)))
    (credential-refusal-is-silent
     "a text as secret" (lambda () (make-credential :session *credential-id* *credential-canary*)))
    (credential-refusal-is-silent
     "a short secret" (lambda () (make-credential :session *credential-id* short)))
    (credential-refusal-is-silent
     "no text" (lambda () (parse-credential :session (vector *credential-canary*))))
    (credential-refusal-is-silent
     "a text as kind" (lambda () (parse-credential *credential-canary* *credential-canary*)))
    (credential-refusal-is-silent
     "no credential" (lambda () (credential-text *credential-canary*)))))

(define-test a-credential-prints-no-secret
  (let ((credential (make-credential :session *credential-id* (credential-counting-secret))))
    (dolist (shown (list (prin1-to-string credential)
                         (princ-to-string credential)
                         (with-output-to-string (out) (describe credential out))))
      (false (search "AAECAw" shown))
      (false (search "1 2 3" shown)))))

;;; Every secret is drawn anew (ADR 0014: "Opaque random value with at least 256 bits of entropy")

(defun credential-secret-part (credential)
  "The 43 characters of CREDENTIAL's text that hold its secret."
  (let ((text (credential-text credential)))
    (subseq text (- (length text) 43))))

(define-test every-issued-secret-is-another
  ;; With the random source of the application, not the fake one. WATCHED: every credential that is no
  ;; session given the one secret that was read when the code was loaded
  (let ((service (service-of (slice-for "/nowhere/koseki.db") :random-octets #'konbini.lib.random:random-octets)))
    (dolist (kind '(:api-token :setup-token :session))
      (is string/= (credential-secret-part (new-credential service kind 1))
          (credential-secret-part (new-credential service kind 1))
          "two of ~(~A~)" kind)
      (let ((secrets (mapcar (lambda (index)
                               (declare (ignore index))
                               (credential-secret-part (new-credential service kind 1)))
                             (alexandria:iota 64))))
        (is = 64 (length (remove-duplicates secrets :test #'string=)) "64 of ~(~A~)" kind)))))
