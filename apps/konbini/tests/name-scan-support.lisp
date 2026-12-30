;;;; The scan for provider names (ADR 0003, "Enforcement and verification": "A
;;;; scan fails if initial public artifacts contain akaibu, shimbun, koseki, or
;;;; tenki outside an explicitly authorized administration detail"; AC 14).
;;;; No administrative operation shows such a detail, so none is authorized. Pure code.
;;;; Not seen: a name that is encoded (base64 in a cursor, a digest), and the
;;;; reason phrase of the status line, which HC-PARSE-RESPONSE drops.

(in-package #:konbini.app.tests)

(alexandria:define-constant +ns-provider-names+ '("akaibu" "shimbun" "koseki" "tenki")
  :test #'equal
  :documentation "The names of the four providers, which no public artifact holds.")

(defun ns-names (text)
  "Those of +NS-PROVIDER-NAMES+ that TEXT holds anywhere, in any case."
  (remove-if-not (lambda (name) (search name text :test #'char-equal))
                 +ns-provider-names+))

(defun ns-leaks (place texts)
  "(PLACE NAME) for each name each of TEXTS holds."
  (mappend (lambda (text)
             (mapcar (lambda (name) (list place name)) (ns-names text)))
           texts))

(defun ns-octets-text (octets)
  "OCTETS as text to scan: \"\" for NIL."
  (if octets
      (sb-ext:octets-to-string octets :external-format '(:utf-8 :replacement #\?))
      ""))

(defun ns-answer-leaks (headers body)
  "What of the names an answer holds: HEADERS, an alist of (name . value), and
BODY, octets or NIL. (PLACE NAME), PLACE one of :HEADER-NAME, :HEADER-VALUE and
:BODY."
  (append (ns-leaks :header-name (mapcar #'car headers))
          (ns-leaks :header-value (mapcar #'cdr headers))
          (ns-leaks :body (list (ns-octets-text body)))))

(defun ns-surface-leaks (templates operation-ids document)
  "What of the names the published surface holds: TEMPLATES and OPERATION-IDS,
strings, and DOCUMENT, the octets of the served document. (PLACE NAME), PLACE
one of :ROUTE-TEMPLATE, :OPERATION-ID and :DOCUMENT."
  (append (ns-leaks :route-template templates)
          (ns-leaks :operation-id operation-ids)
          (ns-leaks :document (list (ns-octets-text document)))))
