(in-package #:konbini.lib.http.tests)

;;;; Helpers of this file are prefixed CONDITIONS-.
;;;;
;;;; Every condition type prints, for each shape of its slots. A report that
;;;; names a reader that does not exist fails here, not in a server's log.

(defun conditions-text (type &rest initargs)
  "The printed text of a condition of TYPE made with INITARGS."
  (princ-to-string (apply #'make-condition type initargs)))

(define-test conditions-mount-invalid-prints
  (is string= "The mount of capability archives is refused (empty)."
      (conditions-text 'mount-invalid :reason :empty :capability :archives))
  (is string= "The mount of capability archives is refused (duplicate); the other capability is auth."
      (conditions-text 'mount-invalid :reason :duplicate :capability :archives
                                      :other-capability :auth))
  (is string= "The mount of capability archives is refused (duplicate-capability); the other capability is archives."
      (conditions-text 'mount-invalid :reason :duplicate-capability :capability :archives
                                      :other-capability :archives))
  ;; no slot given
  (is string= "The mount of capability nil is refused (unspecified)."
      (conditions-text 'mount-invalid)))

(define-test conditions-mount-invalid-never-prints-the-mount
  (flet ((text (bindings)
           (handler-case (progn (validate-mounts bindings) :no-error)
             (mount-invalid (condition) (princ-to-string condition)))))
    (dolist (bindings (list '((:archives . "/api/v1/Hush_secret"))
                            '((:archives . "/api/v1/hush-secret") (:auth . "/api/v1/hush-secret"))
                            '((:archives . "/api/v1/hush-secret")
                              (:auth . "/api/v1/hush-secret/inside"))
                            '((:archives . "/hush-secret"))
                            '((:archives . "/api/v1/hush-secret") (:archives . "/api/v1/other"))))
      (let ((text (text bindings)))
        (true (stringp text))
        (false (search "hush" text :test #'char-equal))
        (false (search "secret" text :test #'char-equal))
        (false (search "/api" text))))))

(define-test conditions-template-invalid-prints
  (is string= "The route template is refused (bad-literal)."
      (conditions-text 'template-invalid :reason :bad-literal))
  (is string= "The route template is refused (bad-literal) at operation 3."
      (conditions-text 'template-invalid :reason :bad-literal :position 3))
  (is string= "The route template is refused (unspecified)."
      (conditions-text 'template-invalid)))

(define-test conditions-manifest-invalid-prints
  (is string= "The route manifest is refused (bad-kind) at operation 3."
      (conditions-text 'manifest-invalid :reason :bad-kind :position 3))
  (is string= "The route manifest is refused (bad-kind) at operation 0."
      (conditions-text 'manifest-invalid :reason :bad-kind :position 0))
  (is string= "The route manifest is refused (missing-key)."
      (conditions-text 'manifest-invalid :reason :missing-key))
  (is string= "The route manifest is refused (unspecified)."
      (conditions-text 'manifest-invalid)))

(define-test conditions-composition-invalid-prints
  (is string= "The route table is refused (duplicate-route); operations archives.a, archives.b."
      (conditions-text 'composition-invalid :reason :duplicate-route
                                            :operations '("archives.a" "archives.b")))
  (is string= "The route table is refused (head-inconsistent); operations archives.h."
      (conditions-text 'composition-invalid :reason :head-inconsistent
                                            :operations '("archives.h")))
  (is string= "The route table is refused (duplicate-capability); capabilities archives."
      (conditions-text 'composition-invalid :reason :duplicate-capability
                                            :operations '() :capabilities '(:archives)))
  (is string= "The route table is refused (unspecified)."
      (conditions-text 'composition-invalid)))

(define-test conditions-are-all-errors-of-the-surface
  (dolist (type '(mount-invalid template-invalid manifest-invalid composition-invalid))
    (let ((condition (make-condition type :reason :x)))
      (true (typep condition 'http-surface-error))
      (true (typep condition 'error)))))

(define-test conditions-the-condition-of-a-real-fault-prints
  (flet ((printed (thunk)
           (handler-case (progn (funcall thunk) :no-error)
             (http-surface-error (condition) (princ-to-string condition)))))
    (is string= "The mount of capability archives is refused (query)."
        (printed (lambda () (validate-mounts '((:archives . "/api/v1/a?b"))))))
    (is string= "The route template is refused (empty)."
        (printed (lambda () (parse-route-template ""))))
    (is string= "The route manifest is refused (missing-key)."
        (printed (lambda () (read-route-manifest '()))))
    (is string= "The route table is refused (unmounted-capability); capabilities ghost."
        (printed (lambda ()
                   (compose-route-table (validate-mounts '())
                                        (list (cons :ghost (read-route-manifest
                                                            '(:operations ()))))))))))

(define-test conditions-reports-say-what-is-at-fault
  ;; The application logs the report at boot: it must name the operation or
  ;; the capabilities, not only the reason.
  (is string= "The route template is refused (wildcard) at operation 3."
      (princ-to-string (make-condition 'template-invalid :reason :wildcard :position 3)))
  (is string= "The route template is refused (wildcard)."
      (princ-to-string (make-condition 'template-invalid :reason :wildcard)))
  (is string= "The route table is refused (unmounted-capability); capabilities archives, reader."
      (princ-to-string (make-condition 'composition-invalid
                                       :reason :unmounted-capability
                                       :capabilities '(:archives :reader))))
  (is string= "The route table is refused (duplicate-route); operations a.b, a.c."
      (princ-to-string (make-condition 'composition-invalid
                                       :reason :duplicate-route
                                       :operations '("a.b" "a.c")))))
