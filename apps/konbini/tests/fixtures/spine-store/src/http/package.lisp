(defpackage #:konbini.service.spine-store.http
  (:documentation "The HTTP facet of konbini.service.spine-store. Its manifest
declares two unauthenticated operations, one of which holds a connection of
the request pool. Loading this system registers nothing: the application reads
the manifest.")
  (:use #:common-lisp)
  (:import-from #:konbini.lib.http #:make-operation-stages)
  (:export #:spine-store-manifest #:spine-store-fragment))
