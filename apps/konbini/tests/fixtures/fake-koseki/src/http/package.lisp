(defpackage #:konbini.service.fake-koseki.http
  (:documentation "The HTTP facet of konbini.service.fake-koseki: the capability accounts, a
public status, an authenticated session, a sign-in and the state of a subject. Loading this system registers nothing: the
application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http #:make-operation-stages #:make-refusal
                #:make-validation-issue)
  (:import-from #:konbini.lib.json #:json-object-from-alist #:json-object? #:json-object-get
                #:json-object-members)
  (:import-from #:konbini.service.fake-koseki #:account-count #:reserve-attempt!
                #:refund-attempt!)
  (:export #:fake-koseki-manifest #:fake-koseki-fragment))
