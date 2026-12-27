;;; `make openapi-sources` loads this file through scripts/sbcl-sealed.sh. Each
;;; argument after --end-toplevel-options names one OpenAPI source document
;;; from the repository root (the Makefile's OPENAPI_SOURCES). `--root DIR`
;;; before them names them from DIR instead, and writes under DIR: the tests
;;; of this script use it.
;;;
;;; It reads each source with the strict reader (ADR 0008, "Source layout and
;;; fragment profile"), checks it as the base (apps/konbini/openapi/base.yaml)
;;; or as a fragment (every other), and writes its canonical JSON to the path
;;; KONBINI.LIB.OPENAPI:GENERATED-DOCUMENT-PATH gives. The systems compile
;;; that JSON in; the YAML reader is in no build profile.
;;;
;;; A source that is refused ends the run with status 1 and one line that
;;; names the source and the fault. Nothing of a refused source is written.
(asdf:load-system "konbini.lib.openapi")
(asdf:load-system "konbini.lib.openapi/source")

(defpackage #:konbini.openapi-sources
  (:use #:common-lisp))

(in-package #:konbini.openapi-sources)

(defparameter *root*
  (uiop:pathname-parent-directory-pathname
   (uiop:pathname-directory-pathname (or *load-truename* *default-pathname-defaults*)))
  "The repository root: the directory above the one that holds this file,
unless --root names another.")

(defparameter *base* "apps/konbini/openapi/base.yaml"
  "The one source that is the application's base document.")

(defun fail! (source control &rest arguments)
  "Say why SOURCE is refused and exit with status 1."
  (format *error-output* "~&openapi-sources: ~A: ~?~%" source control arguments)
  (uiop:quit 1))

(defun octets-of (path)
  "The octets of the file PATH."
  (with-open-file (in path :element-type '(unsigned-byte 8))
    (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
      (read-sequence octets in)
      octets)))

(defun write-document! (source)
  "Read, check and write the one source SOURCE."
  (let ((path (merge-pathnames source *root*))
        (target (merge-pathnames (konbini.lib.openapi:generated-document-path source) *root*)))
    (unless (uiop:file-exists-p path)
      (fail! source "no such file"))
    (let ((value (handler-case (konbini.lib.openapi.source:read-source (octets-of path))
                   (konbini.lib.openapi.source:source-refused (condition)
                     (fail! source "~A" condition)))))
      (handler-case (if (string= source *base*)
                        (konbini.lib.openapi:check-base value)
                        (konbini.lib.openapi:check-fragment value))
        (konbini.lib.openapi:document-invalid (condition)
          (fail! source "~A" condition)))
      ;; the text before the file: a value with no canonical form writes
      ;; nothing
      (let ((text (handler-case (konbini.lib.openapi:canonical-json value)
                    (konbini.lib.openapi:canonical-unwritable (condition)
                      (fail! source "~A" condition)))))
        (ensure-directories-exist target)
        (with-open-file (out target :direction :output :if-exists :supersede
                                    :external-format :utf-8)
          (write-string text out)))
      (format t "~&openapi-sources: ~A~%" source))))

(let ((arguments (uiop:command-line-arguments)))
  (when (equal "--root" (first arguments))
    (setf *root* (uiop:ensure-directory-pathname (second arguments))
          arguments (cddr arguments)))
  (mapc #'write-document! arguments))
