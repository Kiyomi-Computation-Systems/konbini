(in-package #:konbini.lib.openapi)

;;;; A source document compiled into the file that names it (ADR 0008,
;;;; "Validation, artifacts, and publication": the running application reads
;;;; no file to have its documents). The sources are YAML, and no build
;;;; profile holds the YAML reader, so `make openapi-sources` reads each
;;;; source and writes its JSON under build/openapi/ before anything is
;;;; compiled (scripts/openapi-sources.lisp). EMBEDDED-DOCUMENT reads that
;;;; JSON when the form is compiled. It is the one place of this library that
;;;; reads a file, and it does so only while compiling.

(defun %repository-root (from)
  "The directory at or above the file FROM that holds konbini.product.asd, or
NIL."
  (serapeum:nlet up ((directory (uiop:pathname-directory-pathname from)))
    (let ((parent (uiop:pathname-parent-directory-pathname directory)))
      (cond ((uiop:file-exists-p (merge-pathnames "konbini.product.asd" directory)) directory)
            ((equal parent directory) nil)
            (t (up parent))))))

(defun generated-document-path (source)
  "Where the JSON of the source document SOURCE is written, relative to the
repository root: \"build/openapi/\" and SOURCE with the type json in place of
yaml. SOURCE is a relative path of plain segments that ends in \".yaml\", as
\"apps/konbini/openapi/base.yaml\"; anything else is a TYPE-ERROR."
  (check-type source (satisfies %source-name?))
  (concatenate 'string "build/openapi/" (subseq source 0 (- (length source) 5)) ".json"))

(defun %source-name? (object)
  (and (stringp object)
       (> (length object) 5)
       (string= ".yaml" object :start2 (- (length object) 5))
       (every (lambda (character)
                (or (alphanumericp character) (find character "/-_.")))
              object)
       (char/= #\/ (char object 0))
       (not (search ".." object))
       (not (search "//" object))))

(defun %embedded-octets (source root)
  "The octets of the generated JSON of the source document SOURCE under the
directory ROOT, else EMBEDDED-DOCUMENT-UNAVAILABLE (see EMBEDDED-DOCUMENT)."
  (let ((yaml (merge-pathnames source root))
        (json (merge-pathnames (generated-document-path source) root)))
    (unless (uiop:file-exists-p yaml)
      (error 'embedded-document-unavailable :source source :reason :no-source))
    (unless (uiop:file-exists-p json)
      (error 'embedded-document-unavailable :source source :reason :not-generated))
    (when (< (file-write-date json) (file-write-date yaml))
      (error 'embedded-document-unavailable :source source :reason :stale))
    (with-open-file (in json :element-type '(unsigned-byte 8))
      (let ((octets (make-array (file-length in) :element-type '(unsigned-byte 8))))
        (read-sequence octets in)
        octets))))

(defmacro embedded-document (source)
  "The octets of the JSON that `make openapi-sources` made of the source
document SOURCE, a literal string naming it from the repository root, as
\"services/akaibu/openapi.yaml\". They are read when the form is compiled and
are part of what is compiled: the form reads no file when it runs. Give them
to KONBINI.LIB.JSON:PARSE-JSON.

The repository root is the directory at or above the file being compiled
that holds konbini.product.asd. Expanding signals
EMBEDDED-DOCUMENT-UNAVAILABLE with the source and a reason: :NO-ROOT (no file
is being compiled or loaded, or none of its directories holds
konbini.product.asd), :NO-SOURCE (the source is not there), :NOT-GENERATED (its
JSON is not there: the source is not in the Makefile's OPENAPI_SOURCES, or
`make openapi-sources` has not run) or :STALE (the JSON is older than the
source).

A system that uses this names the source as a static file its Lisp file
depends on, so that ASDF compiles the file again when the source changes."
  (check-type source (satisfies %source-name?))
  (let* ((file (or *compile-file-truename* *load-truename*))
         (root (and file (%repository-root file))))
    (unless root
      (error 'embedded-document-unavailable :source source :reason :no-root))
    `(coerce ,(%embedded-octets source root) '(simple-array (unsigned-byte 8) (*)))))
