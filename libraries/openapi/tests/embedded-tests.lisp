(in-package #:konbini.lib.openapi.tests)

;;;; EMBEDDED-DOCUMENT: what it refuses while it expands, and where it reads.

(defun em-refusal (thunk)
  "The source and reason of the EMBEDDED-DOCUMENT-UNAVAILABLE that THUNK
signals, or :PASSED."
  (handler-case (progn (funcall thunk) :passed)
    (embedded-document-unavailable (condition)
      (list (embedded-document-unavailable-source condition)
            (embedded-document-unavailable-reason condition)))))

(defun em-expand (source &key (from (asdf:system-relative-pathname
                                     "konbini.lib.openapi" "src/embedded.lisp")))
  "The expansion of EMBEDDED-DOCUMENT of SOURCE as if the file FROM, or no
file, were being compiled."
  (let ((*compile-file-truename* from)
        (*load-truename* from))
    (macroexpand-1 (list 'embedded-document source))))

(defun call-with-em-root (function)
  "Call FUNCTION with a fresh empty directory, and remove it afterwards."
  (let ((root (ensure-directories-exist
               (uiop:ensure-directory-pathname
                (merge-pathnames (format nil "konbini-embedded-~36R-~36R/"
                                         (get-universal-time)
                                         (random (expt 36 8) (make-random-state t)))
                                 (uiop:temporary-directory))))))
    (unwind-protect (funcall function root)
      (uiop:delete-directory-tree root :validate t :if-does-not-exist :ignore))))

(defun em-write (root name text)
  (let ((path (merge-pathnames name root)))
    (ensure-directories-exist path)
    (with-open-file (out path :direction :output :if-exists :supersede)
      (write-string text out))))

(define-test the-generated-path-is-under-build-with-the-type-json
  (is equal "build/openapi/apps/konbini/openapi/base.json"
      (generated-document-path "apps/konbini/openapi/base.yaml")))

(define-test a-source-name-that-is-not-a-plain-relative-yaml-path-is-a-type-error
  (dolist (source (list "/etc/x.yaml" "../x.yaml" "a/../x.yaml" "a//x.yaml" "x.json"
                        ".yaml" "a b.yaml" "x.yaml.bak" 3))
    (fail (generated-document-path source) type-error "~S" source)
    (fail (em-expand source) type-error "~S" source)))

(define-test an-expansion-with-no-file-or-no-repository-has-no-root
  (is equal '("a.yaml" :no-root) (em-refusal (lambda () (em-expand "a.yaml" :from nil))))
  (call-with-em-root
   (lambda (root)
     (is equal '("a.yaml" :no-root)
         (em-refusal (lambda ()
                       (em-expand "a.yaml" :from (merge-pathnames "x.lisp" root))))))))

(define-test an-expansion-of-a-source-that-is-not-there-has-no-source
  (is equal '("apps/konbini/openapi/nothing.yaml" :no-source)
      (em-refusal (lambda () (em-expand "apps/konbini/openapi/nothing.yaml")))))

(define-test a-source-whose-json-is-not-there-was-not-generated
  (call-with-em-root
   (lambda (root)
     (em-write root "a/b.yaml" "x: 1")
     (is equal '("a/b.yaml" :not-generated)
         (em-refusal (lambda () (konbini.lib.openapi::%embedded-octets "a/b.yaml" root)))))))

(define-test a-json-older-than-its-source-is-stale-and-a-newer-one-is-read
  (call-with-em-root
   (lambda (root)
     (em-write root "build/openapi/a/b.json" "{\"x\":1}")
     ;; file times are in whole seconds
     (sleep 1.1)
     (em-write root "a/b.yaml" "x: 2")
     (is equal '("a/b.yaml" :stale)
         (em-refusal (lambda () (konbini.lib.openapi::%embedded-octets "a/b.yaml" root))))
     (em-write root "build/openapi/a/b.json" "{\"x\":2}")
     (is equalp (sb-ext:string-to-octets "{\"x\":2}" :external-format :utf-8)
         (konbini.lib.openapi::%embedded-octets "a/b.yaml" root)))))

(define-test an-expansion-holds-the-octets-of-the-generated-json
  (let ((octets (eval (em-expand "apps/konbini/openapi/base.yaml"))))
    (is equalp (alexandria:read-file-into-byte-vector
                (asdf:system-relative-pathname
                 "konbini.lib.openapi" "../../build/openapi/apps/konbini/openapi/base.json"))
        octets)))
