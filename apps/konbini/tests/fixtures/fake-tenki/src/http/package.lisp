(defpackage #:konbini.service.fake-tenki.http
  (:documentation "The HTTP facet of konbini.service.fake-tenki: the capability weather, a
fixed public answer for a place. Loading this system registers nothing: the
application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http #:make-operation-stages #:make-refusal
                #:make-validation-issue)
  (:import-from #:konbini.lib.json #:json-object-from-alist)
  (:export #:fake-tenki-manifest #:fake-tenki-fragment))
