(in-package #:konbini.service.koseki.tests)

;;;; When an API token is good, and for what (TOK-02, TOK-06).

(define-test an-api-token-is-live-and-has-its-word-by-its-two-times
  ;; TOK-01, TOK-02, TOK-10. WATCHED: <= for < at the expiry; EFFECTIVE-PERMISSIONS that gives the
  ;; grant alone. The rows marked (a) follow the owner's open question on the words
  (dolist (row '((nil nil 5 t :active) (6 nil 5 t :active) (5 nil 5 nil :expired)
                 (4 nil 5 nil :expired) (nil 3 5 nil :revoked) (9 3 5 nil :revoked)
                 (4 3 5 nil :revoked)
                 (4 4 5 nil :expired) (4 5 5 nil :expired))) ; (a)
    (destructuring-bind (expires-at revoked-at now live? state) row
      (is eq live? (and (api-token-live? expires-at revoked-at now) t) "~S" row)
      (is eq state (api-token-state expires-at revoked-at now) "~S" row)))
  (is equal '(:admin) (effective-permissions '(:admin) '(:admin)))
  (is equal '() (effective-permissions '(:admin) '()))
  ;; a permission gained after the creation never appears
  (is equal '() (effective-permissions '() '(:admin))))

(define-test the-word-of-a-token-changes-once-at-most
  ;; Over every pair of times from 0 to 4. WATCHED: every token with a revocation time called
  ;; revoked: one that is swept would turn from expired to revoked
  (flet ((words (expires-at revoked-at)
           ;; the row has its revocation time from that time on
           (mapcar (lambda (now)
                     (api-token-state expires-at
                                      (and revoked-at (<= revoked-at now) revoked-at) now))
                   (alexandria:iota 7))))
    (dolist (expires-at '(nil 1 2 3 4))
      (dolist (revoked-at '(nil 0 1 2 3 4))
        (let* ((words (words expires-at revoked-at))
               (end (find :active words :test-not #'eq))
               (since (position :active words :test-not #'eq)))
          (is eq (cond ((and revoked-at (or (null expires-at) (< revoked-at expires-at))) :revoked)
                       (expires-at :expired))
              end "~S ~S" expires-at revoked-at)
          (when end
            (true (every (lambda (word) (eq end word)) (nthcdr since words)) "~S" words)
            (is = (reduce #'min (remove nil (list expires-at revoked-at))) since))
          ;; active is said exactly when it is live
          (dolist (now (alexandria:iota 7))
            (let ((revoked-at (and revoked-at (<= revoked-at now) revoked-at)))
              (is eq (eq :active (api-token-state expires-at revoked-at now))
                  (and (api-token-live? expires-at revoked-at now) t)
                  "~S ~S ~S" expires-at revoked-at now))))))))

(define-test the-effective-permissions-keep-the-order-of-the-grant
  ;; with words that are no permissions, since there is only one so far
  (is equal '(:c :a) (effective-permissions '(:c :b :a) '(:a :c :d)))
  (is equal '() (effective-permissions '(:c) '(:a))))
