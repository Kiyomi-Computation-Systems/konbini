(in-package #:konbini.app.tests)

;;;; The sidecar manifest of a backup (ADR 0005, "Verification, backup, and
;;;; recovery"). Pure code.

(defparameter *mf-digest* (make-string 64 :initial-element #\a))

(defun mf-manifest (&rest overrides)
  (apply #'make-backup-manifest
         (append overrides
                 (list :service "spine-store"
                       :fingerprint (concatenate 'string "sha256:" *mf-digest*)
                       :revision "1.2.3" :sqlite-version "3.53.1"
                       :history '("0001-notes" "0002-tags")
                       :completed-at "2026-12-23T10:11:12Z"))))

(defun mf-fields (manifest)
  (list (backup-manifest-service manifest) (backup-manifest-fingerprint manifest)
        (backup-manifest-revision manifest) (backup-manifest-sqlite-version manifest)
        (backup-manifest-history manifest) (backup-manifest-completed-at manifest)))

(define-test manifest-the-text-is-one-json-object-with-a-format-and-the-seven-fields
  (is equal
      (format nil "{\"format\":1,\"service\":\"spine-store\",\"fingerprint\":\"sha256:~A\",~
                   \"target_revision\":\"1.2.3\",\"sqlite_version\":\"3.53.1\",~
                   \"migration_history\":[\"0001-notes\",\"0002-tags\"],~
                   \"completed_at\":\"2026-12-23T10:11:12Z\",\"verified\":true}~%" *mf-digest*)
      (manifest-text (mf-manifest)))
  (true (search "\"migration_history\":[]," (manifest-text (mf-manifest :history '())))))

(define-test manifest-what-is-written-is-what-is-read
  (dolist (manifest (list (mf-manifest)
                          (mf-manifest :history '())
                          (mf-manifest :revision (format nil "odd \"rev\" \\ ~C" (code-char 233)))))
    (let ((read (parse-manifest (manifest-text manifest))))
      (true (backup-manifest? read))
      (is equal (mf-fields manifest) (mf-fields read)))))

(define-test manifest-text-that-is-not-a-manifest-is-nil
  (let ((good (manifest-text (mf-manifest))))
    (true (parse-manifest good))
    (flet ((with-replaced (old new)
             (let ((at (search old good)))
               (concatenate 'string (subseq good 0 at) new (subseq good (+ at (length old)))))))
      (dolist (text (list "" "not json" "[]" "{}" "null" "{\"format\":1}"
                          (with-replaced "\"format\":1" "\"format\":2")
                          (with-replaced "\"format\":1" "\"format\":\"1\"")
                          (with-replaced "\"service\":\"spine-store\"" "\"service\":7")
                          (with-replaced "\"service\":\"spine-store\"" "\"service\":\"\"")
                          (with-replaced "\"service\":\"spine-store\"," "")
                          (with-replaced "sha256:a" "sha512:a")
                          (with-replaced "sha256:a" "sha256:A")
                          (with-replaced "sha256:a" "sha256:")
                          (with-replaced "sha256:a" "sha256:aa")
                          (with-replaced "[\"0001-notes\",\"0002-tags\"]" "\"0001-notes\"")
                          (with-replaced "[\"0001-notes\",\"0002-tags\"]" "[\"0001-notes\",2]")
                          (with-replaced "\"2026-12-23T10:11:12Z\"" "null")
                          ;; Jzon signals a floating-point trap for these
                          (with-replaced "\"format\":1" "\"format\":1e999")
                          (with-replaced "\"format\":1" "\"format\":-1e999")
                          (with-replaced "\"format\":1" "\"format\":1e-999")
                          ;; a digit that is not ASCII
                          (with-replaced "sha256:a" (format nil "sha256:~C" (code-char #x661)))
                          (with-replaced "\"verified\":true" "\"verified\":\"no\"")
                          (with-replaced "\"verified\":true" "\"verified\":0")
                          (concatenate 'string good good)
                          (concatenate 'string
                                       (make-string 70000 :initial-element #\Space) good)))
        (false (parse-manifest text) "~A" (subseq text 0 (min 80 (length text)))))))
  (fail (parse-manifest 7) 'type-error))

(define-test manifest-a-manifest-is-made-of-checked-values
  (fail (mf-manifest :service "") 'type-error)
  (fail (mf-manifest :service nil) 'type-error)
  (fail (mf-manifest :fingerprint *mf-digest*) 'type-error)
  (fail (mf-manifest :history '("a" 2)) 'type-error)
  (fail (mf-manifest :history "0001-notes") 'type-error)
  (fail (mf-manifest :completed-at nil) 'type-error)
  (fail (manifest-text :manifest) 'type-error))

(define-test manifest-a-backup-says-whether-it-verified
  (true (backup-manifest-verified? (mf-manifest)))
  (true (search "\"verified\":true}" (manifest-text (mf-manifest))))
  (let ((unverified (mf-manifest :verified? nil)))
    (false (backup-manifest-verified? unverified))
    (true (search "\"verified\":false}" (manifest-text unverified)))
    (false (backup-manifest-verified? (parse-manifest (manifest-text unverified)))))
  ;; A manifest written before the member existed is of a verified backup
  (let* ((text (manifest-text (mf-manifest)))
         (older (concatenate 'string (subseq text 0 (search ",\"verified\"" text))
                             (string #\}))))
    (true (backup-manifest-verified? (parse-manifest older)))))

(define-test manifest-the-path-is-beside-the-backup
  (is equal "/b/taken.db.manifest.json" (manifest-path "/b/taken.db"))
  (fail (manifest-path "taken.db") 'type-error))

(define-test manifest-a-time-is-rfc-3339-in-utc
  (is equal "1900-01-01T00:00:00Z" (rfc-3339-utc 0))
  (is equal "2026-12-23T10:11:12Z" (rfc-3339-utc (encode-universal-time 12 11 10 23 12 2026 0)))
  (is equal "2024-02-29T23:59:59Z" (rfc-3339-utc (encode-universal-time 59 59 23 29 2 2024 0)))
  (fail (rfc-3339-utc -1) 'type-error)
  (fail (rfc-3339-utc "now") 'type-error))
