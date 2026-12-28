(defpackage #:konbini.service.fake-koseki.http
  (:documentation "The HTTP facet of konbini.service.fake-koseki: the capability accounts, a
public status and an authenticated session. Loading this system registers nothing: the
application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http #:make-operation-stages)
  (:import-from #:konbini.lib.json #:json-object-from-alist)
  (:import-from #:konbini.service.fake-koseki #:account-count)
  (:export #:fake-koseki-manifest #:fake-koseki-fragment))
