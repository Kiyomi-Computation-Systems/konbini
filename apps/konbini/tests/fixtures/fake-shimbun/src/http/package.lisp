(defpackage #:konbini.service.fake-shimbun.http
  (:documentation "The HTTP facet of konbini.service.fake-shimbun: the capability reader, a
fixed public list of feeds. Loading this system registers nothing: the
application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http #:make-operation-stages #:collection-envelope)
  (:import-from #:konbini.lib.json #:json-object-from-alist)
  (:export #:fake-shimbun-manifest #:fake-shimbun-fragment))
