(defpackage #:konbini.service.fake-koseki.http
  (:documentation "The HTTP facet of konbini.service.fake-koseki: the capability accounts, a
public status, an authenticated session, a sign-in, the state of a subject and its
role of administrator, and the authenticator of the profile. Loading this system registers nothing: the
application reads the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http #:make-operation-stages #:make-refusal
                #:make-validation-issue #:make-body-validator #:make-entity-tag #:no-content-response)
  (:import-from #:konbini.lib.identity.constructor #:make-request-context)
  (:import-from #:konbini.lib.json #:json-object-from-alist #:json-object? #:json-object-get)
  (:import-from #:konbini.service.fake-koseki #:fake-koseki #:account-count #:find-credential #:reserve-attempt!
                #:refund-attempt!)
  (:export #:*sole-administrator-id* #:fake-koseki-manifest #:fake-koseki-fragment
           #:fake-koseki-administration-manifest #:fake-koseki-administration-fragment
           #:fake-koseki-authenticator))
